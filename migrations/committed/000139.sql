--! Previous: sha1:2761974cf18012eef68555626d9bdd59f7b5b8a1
--! Hash: sha1:c92c773e726013761f4354e40c4c3684bd67429c

--! split: 1-current.sql
lock table tenant_membership, tenant_trainer, tenant_administrator, cohort_membership, event_registration, event_trainer
  in share row exclusive mode;

do $$ begin
  if to_regtype('app_private.tenant_role') is not null then
    alter type app_private.tenant_role set schema public;
    comment on type tenant_role is null;
  end if;
  if to_regtype('public.tenant_role') is null then
    create type tenant_role as enum ('member', 'trainer', 'administrator');
  end if;
end $$;

do $$ begin
  if exists (
    select from pg_attribute
    where attrelid = 'announcement_audience'::regclass and attname = 'audience_role'
      and atttypid <> 'public.tenant_role'::regtype
  ) then
    alter table announcement_audience alter column audience_role
      type tenant_role using audience_role::text::tenant_role;
  end if;
end $$;

do $$ begin
  if exists (
    select from pg_attribute
    where attrelid = (select typrelid from pg_type where oid = 'public.jwt_token'::regtype)
      and attname = 'guest_tenant_ids' and not attisdropped
  ) then
    alter type public.jwt_token drop attribute guest_tenant_ids;
  end if;
end $$;

create table if not exists app_private.tenant_relation (
  tenant_id bigint not null references tenant(id) on delete cascade,
  person_id bigint not null references person(id) on delete cascade,
  current_roles tenant_role[] not null default '{}',
  expired_roles tenant_role[] not null default '{}',
  pending_roles tenant_role[] not null default '{}',
  current_cohort_ids bigint[] not null default '{}',
  expired_cohort_ids bigint[] not null default '{}',
  has_event_participation boolean not null default false,
  has_roles boolean generated always as (current_roles <> '{}' or expired_roles <> '{}' or pending_roles <> '{}') stored,
  is_current boolean generated always as (current_roles <> '{}') stored,
  is_former boolean generated always as (current_roles = '{}' and expired_roles <> '{}') stored,
  primary key (tenant_id, person_id)
);

alter table app_private.tenant_relation
  add column if not exists has_event_participation boolean not null default false;

create index if not exists tenant_relation_person_idx
  on app_private.tenant_relation (person_id, tenant_id);
create index if not exists tenant_relation_current_idx
  on app_private.tenant_relation (tenant_id, person_id) include (current_roles)
  where is_current;

grant select on app_private.tenant_relation to anonymous;

drop trigger if exists _500_on_status on tenant_membership;
drop trigger if exists _600_tenant_relation_update on tenant_membership;
drop trigger if exists _500_on_status on tenant_trainer;
drop trigger if exists _600_tenant_relation_update on tenant_trainer;
drop trigger if exists _500_on_status on tenant_administrator;
drop trigger if exists _600_tenant_relation_update on tenant_administrator;
drop trigger if exists _500_on_status_update on cohort_membership;
drop trigger if exists _600_tenant_relation on cohort_membership;
drop trigger if exists _600_tenant_relation_update on cohort_membership;
drop function if exists app_private.tg_tenant_membership__on_status();

--! Included functions/tenant_relation.sql
create or replace function app_private.rebuild_tenant_relation(target_tenant_id bigint, target_person_id bigint)
  returns void
  language plpgsql volatile security definer
  set search_path = pg_catalog, public, pg_temp
as $$
begin
  -- Parent cascades can reach the source tables after deleting the parent.
  if not exists (select from person where id = target_person_id)
    or not exists (select from tenant where id = target_tenant_id) then
    return;
  end if;

  -- Create or lock the persistent pair before reading its source relationships.
  insert into app_private.tenant_relation (tenant_id, person_id)
  values (target_tenant_id, target_person_id)
  on conflict (tenant_id, person_id) do select for update
  returning person_id into target_person_id;

  update app_private.tenant_relation set (current_roles, expired_roles, pending_roles) = (
  select
    coalesce(array_agg(distinct role order by role) filter (where status = 'active'), '{}'),
    coalesce(array_agg(distinct role order by role) filter (where status = 'expired'), '{}'),
    coalesce(array_agg(distinct role order by role) filter (where status = 'pending'), '{}')
  from (
    select 'member'::tenant_role as role, status from tenant_membership
      where tenant_id = target_tenant_id and person_id = target_person_id
    union all
    select 'trainer'::tenant_role, status from tenant_trainer
      where tenant_id = target_tenant_id and person_id = target_person_id
    union all
    select 'administrator'::tenant_role, status from tenant_administrator
      where tenant_id = target_tenant_id and person_id = target_person_id
  ) relationships
  ), (current_cohort_ids, expired_cohort_ids) = (
    select
      coalesce(array_agg(distinct cohort_id order by cohort_id) filter (where status = 'active'), '{}'),
      coalesce(array_agg(distinct cohort_id order by cohort_id) filter (where status = 'expired'), '{}')
    from cohort_membership
    where tenant_id = target_tenant_id and person_id = target_person_id
  ), has_event_participation = exists (
    select from event_registration
    where tenant_id = target_tenant_id and person_id = target_person_id and registration_status = 'active'
    union all
    select from event_trainer
    where tenant_id = target_tenant_id and person_id = target_person_id
  ) where tenant_id = target_tenant_id and person_id = target_person_id;
end;
$$;

create or replace function app_private.tg_tenant_relation__refresh()
  returns trigger
  language plpgsql security definer
  set search_path = pg_catalog, public, pg_temp
as $$
begin
  if tg_op = 'UPDATE' then
    if (old.tenant_id, old.person_id, old.status) is not distinct from
       (new.tenant_id, new.person_id, new.status) then
      return null;
    end if;

    -- Expiry uses coverage at the end date, not the current-role summary.
    if new.status = 'expired' and old.status is distinct from new.status and not exists (
      select from tenant_membership where tenant_id = new.tenant_id and person_id = new.person_id and active_range @> new.until
      union all
      select from tenant_trainer where tenant_id = new.tenant_id and person_id = new.person_id and active_range @> new.until
      union all
      select from tenant_administrator where tenant_id = new.tenant_id and person_id = new.person_id and active_range @> new.until
    ) then
      update cohort_membership
      set status = 'expired', until = new.until
      where tenant_id = new.tenant_id and person_id = new.person_id
        and since < new.until and (until is null or until > new.until);
    end if;

    if (old.tenant_id, old.person_id) is distinct from (new.tenant_id, new.person_id) then
      -- Rebuild both ends in key order when a relationship moves.
      if (old.tenant_id, old.person_id) < (new.tenant_id, new.person_id) then
        perform app_private.rebuild_tenant_relation(old.tenant_id, old.person_id);
        perform app_private.rebuild_tenant_relation(new.tenant_id, new.person_id);
      else
        perform app_private.rebuild_tenant_relation(new.tenant_id, new.person_id);
        perform app_private.rebuild_tenant_relation(old.tenant_id, old.person_id);
      end if;
      return null;
    end if;
  end if;
  if tg_op = 'DELETE' then
    perform app_private.rebuild_tenant_relation(old.tenant_id, old.person_id);
  else
    perform app_private.rebuild_tenant_relation(new.tenant_id, new.person_id);
  end if;
  return null;
end;
$$;

create or replace trigger _600_tenant_relation
  after insert or update or delete on tenant_membership
  for each row execute function app_private.tg_tenant_relation__refresh();
create or replace trigger _600_tenant_relation
  after insert or update or delete on tenant_trainer
  for each row execute function app_private.tg_tenant_relation__refresh();
create or replace trigger _600_tenant_relation
  after insert or update or delete on tenant_administrator
  for each row execute function app_private.tg_tenant_relation__refresh();
--! EndIncluded functions/tenant_relation.sql
--! Included functions/tg_event_people__refresh.sql
create or replace function app_private.tg_event_people__refresh() returns trigger
language plpgsql security definer
set search_path = pg_catalog, pg_temp
as $$
-- @plpgsql_check_options: oldtable = deleted_rows, newtable = changed_rows
declare
  has_changes boolean;
  target_tenant_id bigint;
  target_person_id bigint;
begin
  if tg_op = 'INSERT' then
    has_changes := exists (select 1 from changed_rows);
  elsif tg_op = 'DELETE' then
    has_changes := exists (select 1 from deleted_rows);
  else
    -- The trigger argument supplies the view's input columns for each table.
    -- Compare sets: row order and duplicate inputs do not affect event_people.
    execute format(
      'select exists (
        (select %1$s from changed_rows except select %1$s from deleted_rows)
        union all
        (select %1$s from deleted_rows except select %1$s from changed_rows)
      )', tg_argv[0]
    ) into has_changes;
  end if;

  if has_changes then
    -- Refresh tenant visibility immediately; the viewer/person matview stays queued.
    if tg_table_name in ('event_registration', 'event_trainer') then
      for target_tenant_id, target_person_id in execute case tg_op
        when 'INSERT' then 'select distinct tenant_id, person_id from changed_rows where person_id is not null order by tenant_id, person_id'
        when 'DELETE' then 'select distinct tenant_id, person_id from deleted_rows where person_id is not null order by tenant_id, person_id'
        else format(
          'select distinct affected.tenant_id, affected.person_id
           from deleted_rows old_row full join changed_rows new_row using (id)
           cross join lateral (values (old_row.tenant_id, old_row.person_id),
                                      (new_row.tenant_id, new_row.person_id)) affected(tenant_id, person_id)
           where affected.person_id is not null and (
             (old_row.tenant_id, old_row.person_id) is distinct from (new_row.tenant_id, new_row.person_id)
             or %s)
           order by affected.tenant_id, affected.person_id',
          case when tg_table_name = 'event_registration'
            then 'old_row.registration_status is distinct from new_row.registration_status'
            else 'false' end
        )
      end loop
        perform app_private.rebuild_tenant_relation(target_tenant_id, target_person_id);
      end loop;
    end if;

    perform graphile_worker.add_job(
      'refresh_event_people',
      queue_name := 'refresh_event_people',
      job_key := 'refresh_event_people'
    );
  end if;
  return null;
end;
$$;

drop trigger if exists _900_refresh_event_people on event_registration;

create or replace trigger _900_refresh_event_people_ins
  after insert on event_registration
  referencing new table as changed_rows for each statement
  execute function app_private.tg_event_people__refresh();
create or replace trigger _900_refresh_event_people_del
  after delete on event_registration
  referencing old table as deleted_rows for each statement
  execute function app_private.tg_event_people__refresh();
create or replace trigger _900_refresh_event_people_upd
  after update on event_registration
  referencing old table as deleted_rows new table as changed_rows for each statement
  execute function app_private.tg_event_people__refresh('tenant_id, event_id, person_id, registration_status');

drop trigger if exists _900_refresh_event_people on event_trainer;

create or replace trigger _900_refresh_event_people_ins
  after insert on event_trainer
  referencing new table as changed_rows for each statement
  execute function app_private.tg_event_people__refresh();
create or replace trigger _900_refresh_event_people_del
  after delete on event_trainer
  referencing old table as deleted_rows for each statement
  execute function app_private.tg_event_people__refresh();
create or replace trigger _900_refresh_event_people_upd
  after update on event_trainer
  referencing old table as deleted_rows new table as changed_rows for each statement
  execute function app_private.tg_event_people__refresh('tenant_id, event_id, person_id');

drop trigger if exists _900_refresh_event_people on event;

create or replace trigger _900_refresh_event_people_ins
  after insert on event
  referencing new table as changed_rows for each statement
  execute function app_private.tg_event_people__refresh();
create or replace trigger _900_refresh_event_people_del
  after delete on event
  referencing old table as deleted_rows for each statement
  execute function app_private.tg_event_people__refresh();
create or replace trigger _900_refresh_event_people_upd
  after update on event
  referencing old table as deleted_rows new table as changed_rows for each statement
  execute function app_private.tg_event_people__refresh('tenant_id, id, parent_id');
--! EndIncluded functions/tg_event_people__refresh.sql
--! Included functions/cron_update_memberships.sql
create or replace function app_private.relationship_status_next(ts timestamptz, range tstzrange, current relationship_status)
  returns relationship_status
  language sql
  immutable
as $$
  select case
    when ts < lower(range) then 'pending'
    when not upper_inf(range) and ts >= upper(range) then 'expired'
    when range @> ts then 'active'
    else current
  end
$$;

create or replace function app_private.cron_update_memberships() returns void language plpgsql
as $$
declare
  announcement_tenant_id bigint;
  original_tenant_id bigint := current_tenant_id();
begin
  UPDATE user_proxy SET status = app_private.relationship_status_next(now(), active_range, status)
  WHERE status IS DISTINCT FROM app_private.relationship_status_next(now(), active_range, status);

  UPDATE couple SET status = app_private.relationship_status_next(now(), active_range, status)
  WHERE status IS DISTINCT FROM app_private.relationship_status_next(now(), active_range, status);

  UPDATE cohort_membership SET status = app_private.relationship_status_next(now(), active_range, status)
  WHERE status IS DISTINCT FROM app_private.relationship_status_next(now(), active_range, status);

  UPDATE tenant_membership SET status = app_private.relationship_status_next(now(), active_range, status)
  WHERE status IS DISTINCT FROM app_private.relationship_status_next(now(), active_range, status);

  UPDATE tenant_trainer SET status = app_private.relationship_status_next(now(), active_range, status)
  WHERE status IS DISTINCT FROM app_private.relationship_status_next(now(), active_range, status);

  UPDATE tenant_administrator SET status = app_private.relationship_status_next(now(), active_range, status)
  WHERE status IS DISTINCT FROM app_private.relationship_status_next(now(), active_range, status);

  UPDATE access_credential SET status = app_private.relationship_status_next(now(), valid_range, status)
  WHERE status IS DISTINCT FROM app_private.relationship_status_next(now(), valid_range, status);

  for announcement_tenant_id in
    select distinct tenant_id from announcement
    where status in ('scheduled', 'published')
      and status is distinct from app_private.announcement_status_next(now(), scheduled_since, scheduled_until, status)
    order by tenant_id
  loop
    perform set_config('jwt.claims.tenant_id', announcement_tenant_id::text, true);
    update announcement
    set status = app_private.announcement_status_next(now(), scheduled_since, scheduled_until, status)
    where tenant_id = announcement_tenant_id and status in ('scheduled', 'published')
      and status is distinct from app_private.announcement_status_next(now(), scheduled_since, scheduled_until, status);
  end loop;
  perform set_config('jwt.claims.tenant_id', original_tenant_id::text, true);
end;
$$;
--! EndIncluded functions/cron_update_memberships.sql
--! Included functions/tg_cohort_membership__refresh.sql
drop trigger if exists _500_on_status on cohort_membership;

create or replace function app_private.tg_cohort_membership__refresh()
  returns trigger language plpgsql
  security definer
  set search_path = pg_catalog, public, app_private, pg_temp
  as $$
declare
  event_ids bigint[];
  person_ids bigint[];
begin
  if tg_op = 'UPDATE' and (old.tenant_id, old.person_id, old.cohort_id, old.status) is not distinct from
                         (new.tenant_id, new.person_id, new.cohort_id, new.status) then
    return null;
  end if;

  select array_agg(distinct target.event_id)
  into event_ids
  from event_target_cohort target
  join event instance on instance.id = target.event_id
  where target.cohort_id = any (
    case when tg_op = 'INSERT' then array[new.cohort_id]
      when tg_op = 'DELETE' then array[old.cohort_id]
      else array[old.cohort_id, new.cohort_id]
    end
  ) and instance.since >= now();

  if event_ids is not null then
    person_ids := case when tg_op = 'INSERT' then array[new.person_id]
      when tg_op = 'DELETE' then array[old.person_id]
      else array[old.person_id, new.person_id]
    end;
    perform app_private.reconcile_event_cohort_registrations(event_ids, person_ids);
  end if;

  if tg_op = 'UPDATE' and (old.tenant_id, old.person_id) is distinct from (new.tenant_id, new.person_id) then
    if (old.tenant_id, old.person_id) < (new.tenant_id, new.person_id) then
      perform app_private.rebuild_tenant_relation(old.tenant_id, old.person_id);
      perform app_private.rebuild_tenant_relation(new.tenant_id, new.person_id);
    else
      perform app_private.rebuild_tenant_relation(new.tenant_id, new.person_id);
      perform app_private.rebuild_tenant_relation(old.tenant_id, old.person_id);
    end if;
  elsif tg_op = 'DELETE' then
    perform app_private.rebuild_tenant_relation(old.tenant_id, old.person_id);
  else
    perform app_private.rebuild_tenant_relation(new.tenant_id, new.person_id);
  end if;
  return null;
end;
$$;

grant all on function app_private.tg_cohort_membership__refresh to trainer;

create or replace trigger _500_refresh_relations
  after insert or update or delete on cohort_membership
  for each row execute function app_private.tg_cohort_membership__refresh();

drop function if exists app_private.tg_cohort_membership__on_status();
--! EndIncluded functions/tg_cohort_membership__refresh.sql
--! Included functions/security_events.sql
create or replace function app_private.tg_relationship__status()
  returns trigger
  language plpgsql
as $$
begin
  new.status := app_private.relationship_status_next(
    now(), tstzrange(new.since, new.until, '[)'), new.status
  );
  return new;
end;
$$;

create or replace function app_private.tg_security_event__range()
  returns trigger
  language plpgsql security definer
  set search_path to pg_catalog, public, pg_temp
as $$
begin
  if tg_op = 'DELETE' then
    if old.status = 'active' then
      insert into security_event (person_id, kind, method)
      values (old.person_id, tg_argv[1]::security_event_kind, 'manual');
    end if;
    return old;
  end if;

  if tg_op = 'INSERT' and new.status = 'active' then
    insert into security_event (person_id, kind, method, effective_at)
    values (new.person_id, tg_argv[0]::security_event_kind, 'manual', new.since);
  elsif tg_op = 'UPDATE'
     and new.status is distinct from old.status
     and (new.status in ('active', 'expired') or old.status = 'active') then
    insert into security_event (person_id, kind, method, effective_at)
    values (
      new.person_id,
      (case when new.status = 'active' then tg_argv[0] else tg_argv[1] end)::security_event_kind,
      (case when current_user_id() is null then 'scheduled' else 'manual' end)::security_event_method,
      case new.status when 'active' then new.since when 'expired' then new.until else now() end
    );
  end if;
  return new;
end;
$$;

create or replace function app_private.tg_security_event__credential()
  returns trigger
  language plpgsql security definer
  set search_path to pg_catalog, public, pg_temp
as $$
begin
  if tg_op = 'DELETE' then
    if old.status = 'active' then
      insert into security_event (person_id, kind, method)
      values (old.person_id, 'access_credential_ended', 'manual');
    end if;
    return old;
  end if;

  if tg_op = 'INSERT' and new.status = 'active' then
    insert into security_event (person_id, kind, method, effective_at)
    values (new.person_id, 'access_credential_issued', 'manual', new.since);
  elsif tg_op = 'UPDATE'
     and new.status is distinct from old.status
     and (new.status in ('active', 'expired') or old.status = 'active') then
    insert into security_event (person_id, kind, method, effective_at)
    values (
      new.person_id,
      (case when new.status = 'active' then 'access_credential_issued' else 'access_credential_ended' end)::security_event_kind,
      (case when current_user_id() is null then 'scheduled' else 'manual' end)::security_event_method,
      case new.status when 'active' then new.since when 'expired' then new.until else now() end
    );
  end if;
  return new;
end;
$$;

create or replace function app_private.tg_security_event__user_proxy()
  returns trigger
  language plpgsql security definer
  set search_path to pg_catalog, public, pg_temp
as $$
begin
  if tg_op = 'DELETE' then
    if old.status = 'active' then
      insert into security_event (user_id, person_id, kind, method)
      values (old.user_id, old.person_id, 'person_unlinked', 'manual');
    end if;
    return old;
  end if;

  if tg_op = 'INSERT' and new.status = 'active' then
    insert into security_event (user_id, person_id, kind, method, effective_at)
    values (new.user_id, new.person_id, 'person_linked', 'manual', new.since);
  elsif tg_op = 'UPDATE'
     and new.status is distinct from old.status
     and (new.status in ('active', 'expired') or old.status = 'active') then
    insert into security_event (user_id, person_id, kind, method, effective_at)
    values (
      new.user_id,
      new.person_id,
      (case when new.status = 'active' then 'person_linked' else 'person_unlinked' end)::security_event_kind,
      (case when current_user_id() is null then 'scheduled' else 'manual' end)::security_event_method,
      case new.status when 'active' then new.since when 'expired' then new.until else now() end
    );
  end if;
  return new;
end;
$$;

create or replace function app_private.tg_security_event__password()
  returns trigger
  language plpgsql security definer
  set search_path to pg_catalog, public, pg_temp
as $$
begin
  insert into security_event (user_id, kind, method)
  values (new.id, 'password_changed', 'manual');
  return new;
end;
$$;

create or replace trigger _050_relationship_status
  before insert or update of since, until on user_proxy
  for each row execute function app_private.tg_relationship__status();
create or replace trigger _050_relationship_status
  before insert or update of since, until on couple
  for each row execute function app_private.tg_relationship__status();
create or replace trigger _050_relationship_status
  before insert or update of since, until on cohort_membership
  for each row execute function app_private.tg_relationship__status();
create or replace trigger _050_relationship_status
  before insert or update of since, until on tenant_membership
  for each row execute function app_private.tg_relationship__status();
create or replace trigger _050_relationship_status
  before insert or update of since, until on tenant_trainer
  for each row execute function app_private.tg_relationship__status();
create or replace trigger _050_relationship_status
  before insert or update of since, until on tenant_administrator
  for each row execute function app_private.tg_relationship__status();
create or replace trigger _050_relationship_status
  before insert or update of since, until on access_credential
  for each row execute function app_private.tg_relationship__status();

create or replace trigger _900_security_event
  after insert or update or delete on tenant_membership
  for each row execute function app_private.tg_security_event__range(
    'membership_granted', 'membership_revoked'
  );
create or replace trigger _900_security_event
  after insert or update or delete on tenant_trainer
  for each row execute function app_private.tg_security_event__range(
    'trainer_granted', 'trainer_revoked'
  );
create or replace trigger _900_security_event
  after insert or update or delete on tenant_administrator
  for each row execute function app_private.tg_security_event__range(
    'administrator_granted', 'administrator_revoked'
  );
create or replace trigger _900_security_event
  after insert or update or delete on access_credential
  for each row execute function app_private.tg_security_event__credential();
create or replace trigger _900_security_event
  after insert or update or delete on user_proxy
  for each row execute function app_private.tg_security_event__user_proxy();
create or replace trigger _900_security_event
  after update of u_pass on users
  for each row
  when (old.u_pass is distinct from new.u_pass)
  execute function app_private.tg_security_event__password();
--! EndIncluded functions/security_events.sql

select app_private.rebuild_tenant_relation(tenant_id, person_id)
from (
  select tenant_id, person_id from tenant_membership
  union select tenant_id, person_id from tenant_trainer
  union select tenant_id, person_id from tenant_administrator
  union select tenant_id, person_id from cohort_membership
  union select tenant_id, person_id from event_registration where person_id is not null and registration_status = 'active'
  union select tenant_id, person_id from event_trainer
  union select tenant_id, person_id from app_private.tenant_relation
) pairs order by tenant_id, person_id;

--! Included functions/upsert_announcement.sql
drop function if exists upsert_announcement;
drop type if exists announcement_type_input;
drop type if exists announcement_audience_type_input;

create type announcement_type_input as (
  id bigint,
  title text,
  body text,
  is_sticky boolean,
  scheduled_since timestamptz,
  scheduled_until timestamptz,
  status announcement_status
);

create type announcement_audience_type_input as (
  id bigint,
  cohort_id bigint,
  audience_role public.tenant_role
);

create or replace function upsert_announcement(
  info announcement_type_input,
  audiences announcement_audience_type_input[] default null,
  attachments bigint[] default null
)
  returns announcement language plpgsql
as $$
declare
  result announcement;
begin
  if info.id is null then
    insert into announcement (
      title, body, status, is_sticky, scheduled_since, scheduled_until
    ) values (
      info.title,
      info.body,
      coalesce(info.status, 'draft'),
      coalesce(info.is_sticky, false),
      info.scheduled_since,
      info.scheduled_until
    ) returning * into result;
  else
    select * into result from announcement where id = info.id;
    if not found then
      raise exception 'Announcement with id % not found', info.id;
    end if;
  end if;

  if attachments is not null then
    select coalesce(array_agg(id), '{}'::bigint[])
    into attachments
    from file
    where id = any(attachments)
      and tenant_id = result.tenant_id
      and uploaded_at is not null;

    delete from announcement_attachment
    where announcement_id = result.id
      and not inline
      and file_id <> all(attachments);

    insert into announcement_attachment (tenant_id, announcement_id, file_id, inline)
    select result.tenant_id, result.id, file_id, false
    from unnest(attachments) input(file_id)
    on conflict (tenant_id, announcement_id, file_id)
    do update set inline = false;
  end if;

  if info.id is not null then
    -- Make sure the update trigger re-populates inline references
    update announcement set
      title = info.title,
      body = info.body,
      status = coalesce(info.status, status),
      is_sticky = coalesce(info.is_sticky, false),
      scheduled_since = info.scheduled_since,
      scheduled_until = info.scheduled_until
    where id = info.id
    returning * into result;
  end if;

  if audiences is not null then
    with input as (
      select distinct (item).id, (item).cohort_id, (item).audience_role
      from unnest(audiences) item
    )
    delete from announcement_audience audience
    using input
    where audience.announcement_id = result.id
      and audience.id = input.id
      and input.id is not null
      and input.cohort_id is null
      and input.audience_role is null;

    with input as (
      select distinct (item).id, (item).cohort_id, (item).audience_role
      from unnest(audiences) item
    )
    update announcement_audience audience
    set cohort_id = input.cohort_id,
        audience_role = input.audience_role
    from input
    where audience.announcement_id = result.id
      and audience.id = input.id
      and input.id is not null
      and ((input.cohort_id is not null) <> (input.audience_role is not null))
      and (audience.cohort_id, audience.audience_role)
        is distinct from (input.cohort_id, input.audience_role);

    with input as (
      select distinct (item).cohort_id
      from unnest(audiences) item
      where (item).id is null
        and (item).cohort_id is not null
        and (item).audience_role is null
    )
    insert into announcement_audience (announcement_id, cohort_id)
    select result.id, input.cohort_id
    from input
    on conflict (announcement_id, cohort_id) do nothing;

    with input as (
      select distinct (item).audience_role
      from unnest(audiences) item
      where (item).id is null
        and (item).cohort_id is null
        and (item).audience_role is not null
    )
    insert into announcement_audience (announcement_id, audience_role)
    select result.id, input.audience_role
    from input
    on conflict (announcement_id, audience_role) do nothing;
  end if;

  return result;
end;
$$;

grant all on function upsert_announcement to anonymous;
--! EndIncluded functions/upsert_announcement.sql
--! Included views/current_tenant_relation.sql
create or replace view app_private.current_tenant_relation as
select * from app_private.tenant_relation
where tenant_id = (select current_tenant_id()) and is_current;

grant select on app_private.current_tenant_relation to anonymous;
--! EndIncluded views/current_tenant_relation.sql
--! Included functions/person_facets.sql
drop function if exists app_private.person_membership_candidates;
drop function if exists person_facets;

create or replace function app_private.person_membership_candidates(membership_state text)
returns table(person_id bigint, in_state boolean, cohort_ids bigint[], is_trainer boolean, is_admin boolean)
language sql stable as $$
  select p.id,
    coalesce(case membership_state when 'current' then r.is_current when 'former' then r.is_former end, false),
    coalesce(case membership_state when 'current' then r.current_cohort_ids when 'former' then r.expired_cohort_ids end, '{}'),
    coalesce('trainer' = any(case membership_state when 'current' then r.current_roles when 'former' then r.expired_roles end), false),
    coalesce('administrator' = any(case membership_state when 'current' then r.current_roles when 'former' then r.expired_roles end), false)
  from person p
  left join app_private.tenant_relation r on r.person_id = p.id and r.tenant_id = current_tenant_id();
$$;
grant execute on function app_private.person_membership_candidates to anonymous;

create or replace function person_facets(
  membership_states text[] default array['current'],
  in_cohorts bigint[] default null,
  is_trainer boolean default null,
  is_admin boolean default null
) returns table(facet text, value text, count integer)
language sql stable as $$
  with candidates as (
    select s.state, m.*,
      in_cohorts is null or case when cardinality(in_cohorts) = 0
        then cardinality(m.cohort_ids) = 0 else m.cohort_ids && in_cohorts end as cohort_matches,
       $3 is null or m.is_trainer = $3 as trainer_matches,
       $4 is null or m.is_admin = $4 as admin_matches
    from (values ('current'), ('former')) s(state)
    cross join lateral app_private.person_membership_candidates(s.state) m
    where m.in_state
  )
  select option.facet, option.value, count(distinct c.person_id)::integer
  from candidates c
  cross join lateral (
    select 'cohort' as facet, unnest(case when cardinality(c.cohort_ids) = 0
      then array['none'] else c.cohort_ids::text[] end) as value
    where (coalesce(cardinality(membership_states), 0) = 0 or c.state = any(membership_states)) and c.trainer_matches and c.admin_matches
    union all
    select 'trainer', c.is_trainer::text
    where (coalesce(cardinality(membership_states), 0) = 0 or c.state = any(membership_states)) and c.cohort_matches and c.admin_matches
    union all
    select 'admin', c.is_admin::text
    where (coalesce(cardinality(membership_states), 0) = 0 or c.state = any(membership_states)) and c.cohort_matches and c.trainer_matches
    union all
    select 'state', c.state
    where c.cohort_matches and c.trainer_matches and c.admin_matches
  ) option
  group by option.facet, option.value
  order by option.facet, option.value;
$$;
comment on function person_facets is '@behavior +list -connection';
grant execute on function person_facets to anonymous;
--! EndIncluded functions/person_facets.sql
--! Included functions/create_jwt_token.sql
create or replace function app_private.create_jwt_token(u users) returns jwt_token
    language sql stable
as $$
with
  person_ids as (
    select distinct up.person_id from user_proxy up where up.user_id = u.id and up.status = 'active'
  ),
  tenant_claims as (
    select
      coalesce(array_agg(distinct tenant_id), '{}'::bigint[]) as tenant_ids,
      coalesce(array_agg(distinct tenant_id) filter (where 'member' = any(roles)), '{}'::bigint[]) as member_ids,
      coalesce(array_agg(distinct tenant_id) filter (where 'trainer' = any(roles)), '{}'::bigint[]) as trainer_ids,
      coalesce(array_agg(distinct tenant_id) filter (where 'administrator' = any(roles)), '{}'::bigint[]) as admin_ids
    from (
      select r.tenant_id, r.current_roles as roles
      from person_ids p join app_private.tenant_relation r on r.person_id = p.person_id
      where r.is_current
      union all
      select id, array['administrator']::public.tenant_role[]
      from tenant where app_private.is_system_admin(u.id)
    ) roles
  ),
  cohort_ids as (
    select distinct unnest(r.current_cohort_ids) as cohort_id
    from app_private.tenant_relation r join person_ids p on p.person_id = r.person_id
  ),
  couple_ids as (
    select distinct c.id from couple c join person_ids p on p.person_id = c.man_id where c.status = 'active'
    union all
    select distinct c.id from couple c join person_ids p on p.person_id = c.woman_id where c.status = 'active'
  )
  select
    extract(epoch from now() + interval '7 days')::integer as exp,
    u.id as user_id,
    (select current_tenant_id()) as tenant_id,
    u.u_email as email,

    coalesce((select array_agg(p.person_id) from person_ids p), '{}'::bigint[]) as my_person_ids,
    tc.tenant_ids as my_tenant_ids,
    coalesce((select array_agg(p.cohort_id) from cohort_ids p), '{}'::bigint[]) as my_cohort_ids,
    coalesce((select array_agg(p.id)        from couple_ids p), '{}'::bigint[]) as my_couple_ids,

    app_private.is_system_admin(u.id) as is_system_admin,

    tc.member_ids as member_tenant_ids,
    tc.trainer_ids as trainer_tenant_ids,
    tc.admin_ids as admin_tenant_ids
  from tenant_claims tc;
$$;
--! EndIncluded functions/create_jwt_token.sql
--! Included functions/set_login_claims.sql
create or replace function app_private.set_login_claims(jwt jwt_token)
  returns void
  language plpgsql
  set search_path to pg_catalog, public, pg_temp
as $$
begin
  perform set_config('jwt.claims.user_id', jwt.user_id::text, true);
  perform set_config('jwt.claims.my_person_ids', jwt.my_person_ids::text, true);
  perform set_config('jwt.claims.my_tenant_ids', jwt.my_tenant_ids::text, true);
  perform set_config('jwt.claims.my_cohort_ids', jwt.my_cohort_ids::text, true);
  perform set_config('jwt.claims.my_couple_ids', jwt.my_couple_ids::text, true);
end;
$$;
--! EndIncluded functions/set_login_claims.sql
--! Included functions/login.sql
create or replace function login(login text, passwd text) returns login_result
  language plpgsql security definer
  set search_path to pg_catalog, public, pg_temp
as $$
declare
  v_salt text;
  usr users;
  jwt jwt_token;
begin
  v_salt := encode(digest('######TK.-.OLYMP######', 'md5'), 'hex');

  select u.* into usr
  from users u
  where (lower(u.u_login) = lower(trim(login)) or lower(u.u_email) = lower(trim(login)))
    and u.u_pass = encode(digest(v_salt || passwd || v_salt, 'sha1'), 'hex');

  if usr is null then
    insert into security_event (user_id, kind, method)
    values ((select id from users
      where lower(u_login) = lower(trim(login)) or lower(u_email) = lower(trim(login))
      limit 1), 'login_failed', 'password');
    return null;
  end if;

  jwt := app_private.create_jwt_token(usr);
  perform app_private.set_login_claims(jwt);
  update users set last_login = now() where id = usr.id;
  insert into security_event (user_id, kind, method)
  values (usr.id, 'login_succeeded', 'password');
  return (usr, jwt);
end;
$$;

grant all on function login to anonymous;
--! EndIncluded functions/login.sql
--! Included functions/otp_login.sql
drop function if exists otp_login;

create or replace function otp_login(token uuid)
  returns login_result
  language plpgsql
  strict security definer
  set search_path to pg_catalog, public, pg_temp
  as $$
declare
  v_token otp_token;
  usr users;
  jwt jwt_token;
begin
  update otp_token t set used_at = now()
  where t.access_token = token and t.used_at is null and t.expires_at > now()
    and t.user_id is not null
    and (
      t.intent = 'password_reset'
      or (t.intent in ('event_handoff', 'tenant_handoff') and t.tenant_id = current_tenant_id())
    )
  returning t.* into v_token;
  if not found then
    insert into security_event (user_id, kind, method)
    values ((select user_id from otp_token where access_token = token), 'login_failed', 'otp');
    return null;
  end if;
  select * into usr from users where id = v_token.user_id;

  jwt := app_private.create_jwt_token(usr);
  perform app_private.set_login_claims(jwt);

  update users set last_login = now() where id = usr.id;
  insert into security_event (user_id, kind, method)
  values (usr.id, 'login_succeeded', 'otp');
  return (usr, jwt);
end;
$$;

grant all on function otp_login to anonymous;
--! EndIncluded functions/otp_login.sql
--! Included functions/register_using_invitation.sql
create or replace function register_using_invitation(email text, passwd text, token uuid, login text default null)
  returns login_result
  language plpgsql security definer
  set search_path to pg_catalog, public, pg_temp
  as $$
declare
  invitation person_invitation;
  v_user_id bigint := current_user_id();
  v_salt text;
  usr users;
  jwt jwt_token;
  v_registered boolean := false;
begin
  select * into invitation from person_invitation where access_token=token for update;

  if invitation is null then
    raise exception 'INVITATION_NOT_FOUND' using errcode = '28000';
  end if;
  if invitation.used_at is not null then
    raise exception 'INVITATION_ALREADY_USED' using errcode = '28P01';
  end if;

  if v_user_id is null then
    if email is null or email = '' then
      raise exception 'INVALID_EMAIL' using errcode = '28P01';
    end if;

    v_salt := encode(digest('######TK.-.OLYMP######', 'md5'), 'hex');
    insert into users (u_login, u_email, u_pass) values (trim(login), email, encode(digest(v_salt || passwd || v_salt, 'sha1'), 'hex')) returning * into usr;
    v_registered := true;
  else
    select * into usr from users where id=v_user_id;
    if usr is null then
      raise exception 'INVALID_CREDENTIALS' using errcode = '28P01';
    end if;
  end if;

  perform set_config('jwt.claims.user_id', usr.id::text, true);
  insert into user_proxy (user_id, person_id) values (usr.id, invitation.person_id) on conflict do nothing;
  update person_invitation set used_at=now() where access_token=token;
  jwt := app_private.create_jwt_token(usr);
  perform app_private.set_login_claims(jwt);
  if v_registered then
    insert into security_event (user_id, kind, method)
    values (usr.id, 'registration', 'manual');
  end if;
  insert into security_event (user_id, person_id, kind, method)
  values (usr.id, invitation.person_id, 'invitation_accepted', 'manual');
  return (usr, jwt);
end
$$;

grant all on function register_using_invitation to anonymous;
--! EndIncluded functions/register_using_invitation.sql
--! Included functions/register_without_invitation.sql
create or replace function register_without_invitation(email text, passwd text) returns login_result
    language plpgsql strict security definer
    set search_path to pg_catalog, public, pg_temp
    as $$
declare
  v_salt text;
  usr users;
  jwt jwt_token;
begin
  v_salt := encode(digest('######TK.-.OLYMP######', 'md5'), 'hex');
  insert into users (u_email, u_pass) values (email, encode(digest(v_salt || passwd || v_salt, 'sha1'), 'hex')) returning * into usr;
  jwt := app_private.create_jwt_token(usr);
  perform app_private.set_login_claims(jwt);
  insert into security_event (user_id, kind, method)
  values (usr.id, 'registration', 'manual');
  return (usr, jwt);
end
$$;

grant all on function register_without_invitation to anonymous;
--! EndIncluded functions/register_without_invitation.sql
--! Included functions/get_current_user.sql
create or replace function get_current_user(version_id text default null) returns users
language sql volatile security definer
set search_path = pg_catalog, public, pg_temp
as $$
  update users
  set
    last_active_at = now(),
    last_version = version_id
  where id = current_user_id()
  returning *;
$$;

grant all on function get_current_user to anonymous;
comment on function get_current_user is '@behavior -*';
--! EndIncluded functions/get_current_user.sql
--! Included functions/visible_person_ids.sql
create or replace function app_private.visible_person_ids(include_partners boolean default false)
returns setof bigint
language sql stable leakproof parallel safe security definer
set search_path = pg_catalog, public, pg_temp
as $$
  with visible(person_id) as materialized (
    select p.id from person p
    where p.id = any ((select current_person_ids())::bigint[])
      or exists (
        select from app_private.tenant_relation r
        where r.person_id = p.id and (
          (r.tenant_id = any ((select current_admin_tenant_ids())::bigint[])
            and (r.has_roles or r.has_event_participation))
          or (r.tenant_id = (select current_tenant_id()) and r.is_current and (
            (select current_tenant_id() = any(my_tenants_array()))
            or r.current_roles && array['trainer', 'administrator']::public.tenant_role[]
          ))
        )
      )
      or p.id in (
        select visible_person_id from app_private.event_people
        where tenant_id = (select current_tenant_id())
          and viewer_person_id = any ((select current_person_ids())::bigint[])
      )
  )
  select person_id from visible
  union all
  select unnest(array[c.man_id, c.woman_id]) from couple c
  where include_partners and c.status = 'active'
    and (c.man_id in (select person_id from visible)
      or c.woman_id in (select person_id from visible)
      or c.id in (
        select couple_id from event_registration
        where tenant_id = (select current_tenant_id())
          and registration_status = 'active' and parent_registration_id is null and couple_id is not null
          and event_id = any ((select app_private.current_shared_event_ids())::bigint[])
      ));
$$;

grant all on function app_private.visible_person_ids(boolean) to anonymous;
--! EndIncluded functions/visible_person_ids.sql
--! Included functions/can_edit_person.sql
create or replace function app_private.can_edit_person(p_person_id bigint)
  returns boolean
  language sql stable security definer leakproof parallel safe
  set search_path = pg_catalog, public, pg_temp
as $$
  select exists (
    select 1 from app_private.tenant_relation
    where person_id = p_person_id and has_roles
      and tenant_id = any ((select current_admin_tenant_ids())::bigint[])
  );
$$;

grant all on function app_private.can_edit_person to anonymous;
--! EndIncluded functions/can_edit_person.sql
--! Included functions/competition_suggestions.sql
drop function if exists competition_suggestions;
drop function if exists suggested_competition_matches;

create or replace function suggested_competition_matches(
  since date,
  until date default null,
  person_ids bigint[] default null,
  couple_id bigint default null,
  cohort_id bigint default null,
  event_ids bigint[] default null,
  registered_only boolean default false,
  cohort_ids bigint[] default null
) returns table (competition_id bigint, competitor_id text, local_person_id bigint, local_couple_id bigint, status text)
language sql stable as $$
  with scoped_people as materialized (
    select p.id
    from person p
    where (person_ids is not null or couple_id is not null or p.id in (
        select person_id from app_private.current_tenant_relation
      ))
      and (person_ids is null or p.id = any(person_ids))
      and (cohort_id is null or exists (
        select 1 from app_private.tenant_relation r
        where r.tenant_id = (select current_tenant_id()) and r.person_id = p.id
          and suggested_competition_matches.cohort_id = any(r.current_cohort_ids)
      ))
      and (cohort_ids is null or exists (
        select 1 from app_private.tenant_relation r
        where r.tenant_id = (select current_tenant_id()) and r.person_id = p.id
          and r.current_cohort_ids && suggested_competition_matches.cohort_ids
      ))
      and (couple_id is null or exists (
        select 1 from couple c
        where c.id = suggested_competition_matches.couple_id and p.id in (c.man_id, c.woman_id)
      ))
  ), scoped_couples as materialized (
    select c.id
    from couple c
    where c.status = 'active'
      and (couple_id is null or c.id = couple_id)
      and (c.man_id in (select id from scoped_people) or c.woman_id in (select id from scoped_people))
  ), scoped_competitors as materialized (
    select fc.id, fc.federation, fc.competitor_type, array(
      select distinct case
        when license.discipline::text like 'pd_%' then 'Professional'
        when license.discipline = 'hiphop' then 'HipHop'
        when license.discipline in ('breaking', 'caribbean', 'stage', 'smooth', 'disco')
          then initcap(license.discipline::text)
        else 'General'
      end
      from federated.person_license license
      where license.person_id = fp.id and license.federation = 'wdsf'
        and license.kind = 'athlete' and license.discipline <> 'unknown'
    ) as divisions, fp.age_group_code, link.person_id as local_person_id, null::bigint as local_couple_id
    from person_federation_link link
    join federated.person fp on (fp.federation, fp.external_id) = (link.federation, link.external_id)
    join federated.competitor_component member on member.person_id = fp.id
    join federated.competitor fc on fc.id = member.competitor_id
    where couple_id is null and fc.competitor_type = 'solo'
      and link.person_id = any(array(select id from scoped_people))
    union
    select fc.id, fc.federation, fc.competitor_type, fc.divisions, fc.age_group_code,
      null::bigint, link.couple_id
    from couple_federation_link link
    join federated.competitor fc on fc.id = link.competitor_id
    where link.couple_id = any(array(select id from scoped_couples))
  ), profiles as materialized (
    select sc.local_person_id, sc.local_couple_id, sc.id, sc.federation, sc.competitor_type, sc.divisions, sc.age_group_code,
      count(*) = count(coalesce(extract(year from p.birth_date)::int, extract(year from fp.dob)::int, fp.birth_year)) as known_birth_years,
      min(coalesce(extract(year from p.birth_date)::int, extract(year from fp.dob)::int, fp.birth_year)) as older_birth_year,
      max(coalesce(extract(year from p.birth_date)::int, extract(year from fp.dob)::int, fp.birth_year)) as younger_birth_year,
      bool_and(coalesce(fp.gender = 'female', false)) as all_female,
      bool_and(coalesce(fp.gender = 'male', false)) as all_male
    from scoped_competitors sc
    join federated.competitor_component cc on cc.competitor_id = sc.id
    join federated.person fp on fp.id = cc.person_id
    left join person_federation_link link on (link.federation, link.external_id) = (fp.federation, fp.external_id)
    left join person p on p.id = link.person_id
    group by sc.local_person_id, sc.local_couple_id, sc.id, sc.federation, sc.competitor_type, sc.divisions, sc.age_group_code
  ), upcoming as materialized (
    select array_agg(c.id) as competition_ids, c.federation, c.competition_type, extract(year from c.start_date)::int as year,
      cat.series, cat.discipline, cat.class, cat.gender_group, cat.competitor_type, cat.age_group_code
    from federated.competition c
    join federated.event e on e.id = c.event_id
    join federated.category cat on cat.id = c.category_id
    where c.federation in ('csts', 'wdsf') and c.start_date >= since and (until is null or c.start_date < until)
      and (event_ids is null or c.event_id = any(event_ids))
      and c.status <> 'cancelled' and e.status <> 'cancelled'
    group by c.federation, c.competition_type, extract(year from c.start_date)::int, cat.id
  ), participations as materialized (
    select p.competition_id, p.competitor_id, p.cancelled
    from federated.competition_participation p
    where p.competition_id = any(array(select unnest(competition_ids) from upcoming))
      and p.competitor_id = any(array(select id from scoped_competitors))
  ), source_profiles as materialized (
    select p.*, source.series, source.discipline, source.class, source.age_group_code as reported_age
    from profiles p
    join federated.competitor_category_progress progress on progress.competitor_id = p.id
    join federated.category source on source.id = progress.category_id
      and source.competitor_type = p.competitor_type
    where p.federation = 'csts'
    union all
    -- WDSF divisions are independent of ČSTS proficiency classes and progress.
    select p.*, division, null, null, p.age_group_code
    from profiles p cross join unnest(p.divisions) division
    where p.federation = 'wdsf'
  ), category_profiles as materialized (
    select p.*, y.year, age.code as age_group, age.allowed_to_dance_in
    from source_profiles p
    cross join (select distinct year from upcoming) y
    left join lateral (
      select r.age_group_code as code
      from federated.couple_age_rule r
      where p.competitor_type = 'couple' and p.known_birth_years
        and r.division = 'General' and r.age_group_code <> 'Under_21'
        and r.older_age @> (y.year - p.older_birth_year)
        and r.younger_age @> (y.year - p.younger_birth_year)
      order by lower(r.older_age) desc nulls last, upper(r.older_age)
      limit 1
    ) couple_age on true
    left join federated.age_group person_age on p.competitor_type = 'solo' and p.known_birth_years
      and person_age.person_age @> (y.year - p.older_birth_year)
    join federated.age_group age on age.code = case
      when p.known_birth_years then coalesce(couple_age.code, person_age.code)
      when y.year = extract(year from current_date)::int then p.reported_age
    end
  ), eligible as (
  select distinct competition_id, p.id, p.local_person_id, p.local_couple_id
  from upcoming target
  join category_profiles p on p.year = target.year and p.federation = target.federation
    and (p.series = target.series or (p.federation = 'wdsf' and target.series = 'Any'))
    and (p.federation = 'wdsf' or p.discipline = target.discipline)
    and p.competitor_type = target.competitor_type
  cross join lateral unnest(target.competition_ids) competition_id
  where (target.gender_group in ('', 'mixed', 'SOLO')
      or (target.gender_group in ('female', 'F', '1 F') and p.all_female)
      or (target.gender_group in ('male', 'M', '1 M') and p.all_male))
    -- ČSTS leagues require B or higher, even though their categories say Open.
    and (p.federation <> 'csts' or target.competition_type not in ('league', 'super_league')
      or p.class in ('B', 'A', 'M', 'S'))
    and (p.federation = 'wdsf' or
      target.class in ('', 'Open') or target.class = p.class
      or (federated.class_rank(p.class) > 0
        and federated.class_rank(p.class) = federated.class_rank(target.class))
      or (target.class like '%-%'
        and federated.class_rank(split_part(target.class, '-', 1)) > 0
        and federated.class_rank(split_part(target.class, '-', 2)) > 0
        -- A range cannot cross between medal and letter classes.
        and (federated.class_rank(split_part(target.class, '-', 1)) > 10)
          = (federated.class_rank(split_part(target.class, '-', 2)) > 10)
        and federated.class_rank(p.class) between
          federated.class_rank(split_part(target.class, '-', 1)) and
          federated.class_rank(split_part(target.class, '-', 2)))
    )
    and (target.age_group_code = p.age_group or target.age_group_code = any(p.allowed_to_dance_in))
    -- Adult's allowances include U21; that is only valid below its upper age limit.
    and (target.age_group_code <> 'Under_21' or
      (p.known_birth_years and target.year - p.older_birth_year < 21) or
      (not p.known_birth_years and p.age_group in ('Youth', 'Under_21')))
  )
  select eligible.*, case
    when participation.cancelled then 'cancelled'
    when participation.competition_id is not null then 'registered'
    else 'suggested'
  end
  from eligible
  left join participations participation
    on (participation.competition_id, participation.competitor_id) = (eligible.competition_id, eligible.id)
  where not registered_only
  union
  select participation.competition_id, sc.id, sc.local_person_id, sc.local_couple_id,
    case when participation.cancelled then 'cancelled' else 'registered' end
  from scoped_competitors sc
  join participations participation on participation.competitor_id = sc.id
  where not registered_only or not participation.cancelled;
$$;

comment on function suggested_competition_matches is '@behavior -*';
grant execute on function suggested_competition_matches to anonymous;

-- Return the local competitors as rows so callers can summarize or inspect them.
create or replace function competition_suggestions(
  event_ids bigint[],
  since date default current_date,
  until date default null,
  person_ids bigint[] default null,
  couple_id bigint default null,
  cohort_id bigint default null,
  registered_only boolean default false,
  cohort_ids bigint[] default null
) returns table (
  competition federated.competition,
  person public.person,
  couple public.couple,
  status text
)
language plpgsql stable as $$
begin
  if event_ids is null then
    raise exception 'event_ids is required' using errcode = '22004';
  end if;
  return query
  select c, p, partnership, m.status
  from (
    select competition_id, local_person_id, local_couple_id, case
      when bool_or(matches.status = 'registered') then 'registered'
      when bool_or(matches.status = 'cancelled') then 'cancelled'
      else 'suggested'
    end as status
    from suggested_competition_matches(since, until, person_ids, couple_id, cohort_id, event_ids, registered_only, cohort_ids)
      matches
    group by competition_id, local_person_id, local_couple_id
  ) m
  join federated.competition c on c.id = m.competition_id
  left join public.person p on p.id = m.local_person_id
  left join public.couple partnership on partnership.id = m.local_couple_id;
end;
$$;

comment on function competition_suggestions is '@behavior +list -connection';
grant execute on function competition_suggestions to anonymous;
--! EndIncluded functions/competition_suggestions.sql
--! Included policies/access_credential.sql
select app_private.drop_policies('public.access_credential');

create policy current_tenant on access_credential as restrictive
  using (tenant_id = (select current_tenant_id()));
create policy admin_view on access_credential for select to administrator using (true);
create policy admin_insert on access_credential for insert to administrator with check (
  exists (
    select 1 from app_private.tenant_relation r
    where r.tenant_id = access_credential.tenant_id
      and r.person_id = access_credential.person_id and r.has_roles
  )
);
create policy admin_update on access_credential for update to administrator using (true) with check (
  exists (
    select 1 from app_private.tenant_relation r
    where r.tenant_id = access_credential.tenant_id
      and r.person_id = access_credential.person_id and r.has_roles
  )
);

grant all on table access_credential to anonymous;
--! EndIncluded policies/access_credential.sql
--! Included functions/visible_announcement_ids.sql
create or replace function app_private.visible_announcement_ids()
  returns setof bigint
  language sql stable
  security definer
  set search_path = pg_catalog, public, pg_temp
as $$
  with eligible as (
    select announcement.id
    from announcement
    where pg_catalog.pg_has_role(pg_catalog.current_setting('role'), 'member', 'member')
      and announcement.tenant_id = (select current_tenant_id())
      and announcement.status in ('published', 'archived')
  )
  select eligible.id
  from eligible
  where not exists (
    select from announcement_audience where announcement_id = eligible.id
  )
  union all
  select announcement_id
  from announcement_audience join eligible on eligible.id = announcement_id
  where (
    cohort_id in (
      select unnest(current_cohort_ids) from app_private.tenant_relation
      where tenant_id = (select current_tenant_id())
        and person_id = any ((select current_person_ids())::bigint[])
    )
    or audience_role in (
      select unnest(current_roles) from app_private.current_tenant_relation
      where person_id = any ((select current_person_ids())::bigint[])
    )
  );
$$;

grant execute on function app_private.visible_announcement_ids() to anonymous;
--! EndIncluded functions/visible_announcement_ids.sql
--! Included functions/queue_announcement_notification.sql
create or replace function app_private.queue_announcement_notifications(in_announcement_id bigint)
  returns void
  language plpgsql
  security definer
  set search_path to pg_catalog, public, pg_temp
as $$
declare
  v_user_ids bigint[];
begin
  if not exists (
    select from announcement
    where id = in_announcement_id and status = 'published'
  ) then
    return;
  end if;

  with audience as (
    select array_agg(audience_role) filter (where audience_role is not null) as roles,
      array_agg(cohort_id) filter (where cohort_id is not null) as cohort_ids
    from announcement_audience
    where announcement_id = in_announcement_id
  )
  select array_agg(distinct up.user_id order by up.user_id)
  into v_user_ids
  from app_private.tenant_relation r
  join user_proxy up on up.person_id = r.person_id and up.status = 'active'
  cross join audience a
  where r.tenant_id = (select current_tenant_id())
    and (r.current_roles && a.roles or r.current_cohort_ids && a.cohort_ids);

  if v_user_ids is null then
    return;
  end if;

  perform graphile_worker.add_job(
    'notify_announcement',
    json_build_object(
      'announcement_id', in_announcement_id,
      'user_ids', v_user_ids
    )
  );
end;
$$;

grant all on function app_private.queue_announcement_notifications to anonymous;

create or replace function app_private.tg_announcement__after_write()
  returns trigger
  language plpgsql
  security definer
  set search_path to pg_catalog, public, pg_temp
as $$
-- @plpgsql_check_options: oldtable = oldtable, newtable = newtable
declare
  rec record;
begin
  for rec in
    select * from newtable
  loop
    if rec.status = 'published' then
      if TG_OP = 'INSERT' then
        perform app_private.queue_announcement_notifications(rec.id);
      elsif not exists (select from oldtable where id = rec.id and status = 'published') then
        perform app_private.queue_announcement_notifications(rec.id);
      end if;
    end if;
  end loop;

  return null;
end;
$$;

create or replace function app_private.tg_announcement_audience__after_write()
  returns trigger
  language plpgsql
  security definer
  set search_path to pg_catalog, public, pg_temp
as $$
-- @plpgsql_check_options: oldtable = oldtable, newtable = newtable
declare
  rec record;
begin
  if TG_OP = 'DELETE' then
    for rec in (select distinct announcement_id from oldtable) loop
      perform app_private.queue_announcement_notifications(rec.announcement_id);
    end loop;
  else
    for rec in (select distinct announcement_id from newtable) loop
      perform app_private.queue_announcement_notifications(rec.announcement_id);
    end loop;
  end if;
  return null;
end;
$$;

drop trigger if exists _600_notify_announcement_insert on announcement;
drop trigger if exists _600_notify_announcement_update on announcement;
create trigger _600_notify_announcement_insert
  after insert on announcement
  referencing new table as newtable
  for each statement execute function app_private.tg_announcement__after_write();
create trigger _600_notify_announcement_update
  after update on announcement
  referencing new table as newtable old table as oldtable
  for each statement execute function app_private.tg_announcement__after_write();

drop trigger if exists _600_notify_announcement_audience_insert on announcement_audience;
drop trigger if exists _600_notify_announcement_audience_update on announcement_audience;
create trigger _600_notify_announcement_audience_insert
  after insert on announcement_audience
  referencing new table as newtable
  for each statement execute function app_private.tg_announcement_audience__after_write();
create trigger _600_notify_announcement_audience_update
  after update on announcement_audience
  referencing new table as newtable old table as oldtable
  for each statement execute function app_private.tg_announcement_audience__after_write();

drop trigger if exists _600_notify_announcement_audience_delete on announcement_audience;
create trigger _600_notify_announcement_audience_delete
  after delete on announcement_audience
  referencing old table as oldtable
  for each statement execute function app_private.tg_announcement_audience__after_write();
--! EndIncluded functions/queue_announcement_notification.sql
--! Included views/person_last_activity.sql
-- Owner privileges allow summaries of private records without granting access to
-- account links, card codes, or invitations. Keep caller/tenant checks here.
create or replace view person_last_activity
with (security_barrier = false) as
select
  (select current_tenant_id()) as tenant_id,
  p.id as person_id,
  web.web_at,
  coalesce(card.card_entry_at, (
    select 'epoch'::timestamptz from access_credential c
    where c.person_id = p.id and c.tenant_id = (select current_tenant_id())
    limit 1
  )) as card_entry_at,
  training.training_at,
  competition.competition_on
from person p
left join lateral (
  select coalesce(max(u.last_active_at), 'epoch'::timestamptz) as web_at
  from user_proxy up
  join users u on u.id = up.user_id
  where up.person_id = p.id and up.status = 'active'
  having count(*) > 0
) web on true
left join lateral (
  select e.occurred_at as card_entry_at
  from access_event e
  where e.tenant_id = (select current_tenant_id())
    and e.person_id = p.id and e.allowed and e.occurred_at <= now()
  order by e.occurred_at desc
  limit 1
) card on true
left join lateral (
  select coalesce(max(e.since) filter (
    where (r.status = 'attended' or e.type = 'lesson')
      and not e.is_cancelled and e.since <= now()
  ), 'epoch'::timestamptz) as training_at
  from event_registration r
  join event e on e.id = r.event_id and e.tenant_id = r.tenant_id
  where r.person_id = p.id and r.tenant_id = (select current_tenant_id())
    and r.registration_status = 'active'
    and e.type in ('lesson', 'group', 'camp')
  having count(*) > 0
) training on true
left join lateral (
  select coalesce(max(case when c.latest_result_at > current_date then (
    select max(comp.start_date)
    from federated.competition_result r
    join federated.competition comp on comp.id = r.competition_id
    where r.competitor_id = c.id and comp.start_date <= current_date
  ) else c.latest_result_at end), 'epoch'::date) as competition_on
  from (values ('csts', p.csts_id::bigint), ('wdsf', p.wdsf_id::bigint)) l(federation, external_id)
  join federated.person fp on (fp.federation, fp.external_id) = (l.federation, l.external_id)
  left join federated.competitor_component cc on cc.person_id = fp.id
  left join federated.competitor c on c.id = cc.competitor_id
  where l.external_id <> 0
  having count(*) > 0
) competition on true
where (
    (select pg_has_role(current_user, 'trainer', 'member'))
    or p.id = any ((select current_person_ids())::bigint[])
  )
  and exists (
    select from app_private.tenant_relation r
    where r.tenant_id = (select current_tenant_id()) and r.person_id = p.id
      and (r.is_current or r.current_cohort_ids <> '{}')
  );

comment on view person_last_activity is '@primaryKey person_id
@unique tenant_id,person_id
@foreignKey (person_id) references public.person (id)|@foreignFieldName lastActivity
@behavior -query:resource:single -query:resource:list -query:resource:connection -insert -update -delete';
comment on column person_last_activity.tenant_id is '@notNull';
comment on column person_last_activity.person_id is '@notNull';

grant select on person_last_activity to anonymous;
--! EndIncluded views/person_last_activity.sql
--! Included functions/global_search.sql
drop function if exists global_search;

create or replace function global_search(search text, "limit" integer default 20, scope text[] default null)
  returns setof global_search_result
  language sql stable
as $$
  with input as materialized (
    select normalized.text, parsed.words, parsed.prefix
    from (select btrim(regexp_replace(app_private.normalize_name(coalesce(search, '')), '\s+', ' ', 'g')) as text) normalized
    cross join lateral (
      select string_agg(array_to_tsvector(array[token])::text, ' & ')::tsquery as words,
        string_agg(array_to_tsvector(array[token])::text || ':*', ' & ')::tsquery as prefix
      from unnest(tsvector_to_array(to_tsvector('pg_catalog.simple', normalized.text))) token
    ) parsed
    where char_length(normalized.text) >= 3 and parsed.prefix is not null
  ), person_recency as (
    -- Rank by the latest club relationship; pending relationships do not count.
    select person_id, max(coalesce(until, 'infinity'::timestamptz)) as until
    from (
      select person_id, until from tenant_membership where tenant_id = current_tenant_id() and status <> 'pending' and since <= now()
      union all
      select person_id, until from tenant_trainer where tenant_id = current_tenant_id() and status <> 'pending' and since <= now()
      union all
      select person_id, until from tenant_administrator where tenant_id = current_tenant_id() and status <> 'pending' and since <= now()
    ) relationships
    group by person_id
  ), peers as materialized (
    select person_id from app_private.tenant_relation
    where tenant_id = (select current_tenant_id())
      and current_cohort_ids && (select public.current_cohort_ids())::bigint[]
  ), event_matches as materialized (
    select e.*
    from event e
    where (scope is null or 'event' = any(scope)) and e.id = any (array(
      select ids.id from input q
      cross join lateral app_private.accessible_event_ids(q.prefix) ids(id)
    ))
  ), candidates as (
    select p as person, null::couple as couple, null::cohort as cohort,
      null::location as location, null::event as event,
      p.id, p.search_name as normalized_label, p.search_vector,
      (case when p.id = any((select current_person_ids())::bigint[]) then 20
        when p.id in (select person_id from peers) then 10 else 0 end
        + case when r.person_id is null then 0 else 10 / (1 + greatest(0, extract(epoch from now() - r.until)) / 86400 / 365) end)::real as boost
    from person p
    left join person_recency r on r.person_id = p.id
    cross join input q
    where (scope is null or 'person' = any(scope)) and p.search_vector @@ q.prefix
    union all
    select null, c, null, null, null, c.id, app_private.normalize_name(c.name), c.search_vector,
      case when c.id = any((select current_couple_ids())::bigint[]) then 20 else 0 end
        + 10 / (1 + greatest(0, extract(epoch from now() - coalesce(c.until, 'infinity'::timestamptz))) / 86400 / 365)
    from couple c
    cross join input q
    where (scope is null or 'couple' = any(scope)) and c.search_vector @@ q.prefix
    union all
    select null, null, c, null, null, c.id, app_private.normalize_name(c.name), c.search_vector,
      case when c.id = any((select current_cohort_ids())::bigint[]) then 20 else 0 end
        + case when not c.is_archived then 10 else 0 end
    from cohort c, input q
    where (scope is null or 'cohort' = any(scope)) and c.search_vector @@ q.prefix
    union all
    select null, null, null, l, null, l.id, app_private.normalize_name(l.name), l.search_vector, 0
    from location l, input q
    where (scope is null or 'location' = any(scope)) and l.search_vector @@ q.prefix
    union all
    select null, null, null, null, e::event, e.id,
      app_private.normalize_name(e.name), e.search_vector,
      case when e.manager_person_ids && (select current_person_ids())
        or (event_registration_info(e::event)).my then 20 else 0 end
      -- Upcoming/ongoing: up to 10; past: up to 5. Both decay over a 90-day scale.
      + (case when e.until >= now()
        then 10 / (1 + greatest(0, extract(epoch from e.since - now())) / 86400 / 90)
        else 5 / (1 + extract(epoch from now() - e.until) / 86400 / 90) end)::real
    from event_matches e
  ), scored as (
    select c.*,
      case when btrim(regexp_replace(c.normalized_label, '\s+', ' ', 'g')) = q.text then 0
        when c.search_vector @@ q.words then 1 else 2 end as match_tier,
      (c.boost + 5 * ts_rank(c.search_vector, q.prefix, 32)
        - case when (c.event).type = 'lesson' then 20 else 0 end)::real as score
    from candidates c, input q
  )
  select person, couple, cohort, location, event, score,
    row_number() over (order by match_tier, score desc, id)::integer
  from scored
  order by match_tier, score desc, id
  limit greatest(0, least(coalesce("limit", 20), 20));
$$;

comment on function global_search is '@behavior +list -connection
@notNull';
grant execute on function global_search to anonymous;
--! EndIncluded functions/global_search.sql
comment on column public.scoreboard_record.person_id is '@notNull';
comment on column public.scoreboard_record.lesson_total_score is '@notNull';
comment on column public.scoreboard_record.group_total_score is '@notNull';
comment on column public.scoreboard_record.event_total_score is '@notNull';
comment on column public.scoreboard_record.manual_total_score is '@notNull';
comment on column public.scoreboard_record.total_score is '@notNull';
comment on column public.scoreboard_record.ranking is '@notNull';
--! Included functions/scoreboard.sql
drop function if exists scoreboard_entries;

create or replace function scoreboard_entries(
  since date,
  until date,
  cohort_id bigint default null
)
returns setof scoreboard_record
language sql
stable
as $$
  with membership as (
    select person_id, current_cohort_ids
    from app_private.tenant_relation
    where tenant_id = (select current_tenant_id()) and current_cohort_ids <> '{}'
      and (scoreboard_entries.cohort_id is null or scoreboard_entries.cohort_id = any(current_cohort_ids))
  ),
  instances as (
    select
      i.id as event_id,
      i.since,
      i.until,
      i.type as event_type
    from event i
    where not i.is_cancelled
      and i.since >= scoreboard_entries.since::timestamptz
      and i.until  < scoreboard_entries.until::timestamptz
      and i.type <> 'reservation'
  ),
  attendance as materialized (
    select
      ea.person_id,
      case when inst.event_type = 'lesson' then 1 else 0 end as lesson_score,
      case when inst.event_type = 'group' then floor((extract(epoch from (inst.until - inst.since)) / 60)::numeric / 45::numeric) else 0 end as group_score,
      case when inst.event_type = 'camp'  then 3 + 2 * ((extract(epoch from (inst.until - inst.since)) > 86400)::int) else 0 end as event_score,
      date_trunc('day', inst.since)::date as day
    from instances inst
    cross join lateral (
      select registration.person_id
      from event_registration registration
      where registration.event_id = inst.event_id
        and registration.person_id is not null
        and registration.registration_status = 'active'
        and (registration.status = 'attended' or inst.event_type = 'lesson')
      -- Keep date-filtered events first, avoiding RLS checks on registration history.
      offset 0
    ) ea
    where ea.person_id = any (select person_id from membership)
  ),
  per_day as (
    select
      person_id,
      least(sum(lesson_score), 4) as lesson_score,
      sum(group_score) as group_score,
      sum(event_score) as event_score
    from attendance
    group by person_id, day
  ),
  aggregated as (
    select
      person_id,
      coalesce(sum(lesson_score), 0)::bigint as lesson_total_score,
      coalesce(sum(group_score), 0)::bigint as group_total_score,
      coalesce(sum(event_score), 0)::bigint as event_total_score
    from per_day
    group by person_id
  ),
  manual as (
    select
      sma.person_id,
      sum(sma.points)::bigint as manual_total_score
    from scoreboard_manual_adjustment sma
    where sma.tenant_id = current_tenant_id()
      and sma.awarded_at >= scoreboard_entries.since
      and sma.awarded_at < scoreboard_entries.until
      and (
        scoreboard_entries.cohort_id is null or
        sma.cohort_id is null or
        sma.cohort_id = scoreboard_entries.cohort_id
      )
      and exists (
        select 1
        from membership mem
        where mem.person_id = sma.person_id
          and (
            (scoreboard_entries.cohort_id is null and sma.cohort_id is null)
            or coalesce(sma.cohort_id, scoreboard_entries.cohort_id) = any(mem.current_cohort_ids)
          )
      )
    group by sma.person_id
  ),
  totals as (
    select
      person_id,
      coalesce(a.lesson_total_score, 0)::bigint as lesson_total_score,
      coalesce(a.group_total_score, 0)::bigint as group_total_score,
      coalesce(a.event_total_score, 0)::bigint as event_total_score,
      coalesce(m.manual_total_score, 0)::bigint as manual_total_score,
      (
        coalesce(a.lesson_total_score, 0)::bigint +
        coalesce(a.group_total_score, 0)::bigint +
        coalesce(a.event_total_score, 0)::bigint +
        coalesce(m.manual_total_score, 0)::bigint
      ) as total_score
    from aggregated a
    full join manual m using (person_id)
  )
  select
    person_id,
    scoreboard_entries.cohort_id as cohort_id,
    lesson_total_score,
    group_total_score,
    event_total_score,
    manual_total_score,
    total_score,
    rank() over (order by total_score desc, person_id) as ranking
  from totals
  order by total_score desc, person_id;
$$;

comment on function scoreboard_entries is '@behavior +list -connection';

grant all on function scoreboard_entries to anonymous;
--! EndIncluded functions/scoreboard.sql
--! Included functions/trainer_group_attendance_completion.sql
drop function if exists trainer_group_attendance_completion;
drop type if exists trainer_group_attendance_completion;

create type trainer_group_attendance_completion as (
  person_id bigint,
  total_events integer,
  filled_events integer,
  partially_filled_events integer,
  unfilled_events integer,
  filled_ratio double precision,
  total_attendances integer,
  pending_attendances integer
);

comment on type trainer_group_attendance_completion is '@foreignKey (person_id) references person (id)';
comment on column trainer_group_attendance_completion.person_id is '@notNull';
comment on column trainer_group_attendance_completion.total_events is '@notNull';
comment on column trainer_group_attendance_completion.filled_events is '@notNull';
comment on column trainer_group_attendance_completion.partially_filled_events is '@notNull';
comment on column trainer_group_attendance_completion.unfilled_events is '@notNull';
comment on column trainer_group_attendance_completion.filled_ratio is '@notNull';
comment on column trainer_group_attendance_completion.total_attendances is '@notNull';
comment on column trainer_group_attendance_completion.pending_attendances is '@notNull';

create or replace function trainer_group_attendance_completion(
  since timestamp with time zone default null,
  until timestamp with time zone default null
) returns setof trainer_group_attendance_completion
  language sql stable as $_$
  with attendance_stats as (
    select
      trainer.person_id,
      (instance.stats).total as attendance_count,
      (instance.stats).unknown as unknown_count
    from event instance
    join event_trainer trainer on trainer.event_id = instance.id
    where instance.tenant_id = current_tenant_id()
      and not instance.is_cancelled
      and instance.type = 'group'
      and instance.until < coalesce($2, now())
      and ($1 is null or instance.since >= $1)
  ),
  per_trainer as (
    select
      person_id,
      count(*) as total_events,
      count(*) filter (where attendance_count > 0 and unknown_count = 0) as filled_events,
      count(*) filter (
        where attendance_count > 0
          and unknown_count > 0
          and unknown_count < attendance_count
      ) as partially_filled_events,
      count(*) filter (where attendance_count = 0 or unknown_count = attendance_count) as unfilled_events,
      coalesce(sum(attendance_count), 0) as total_attendances,
      coalesce(sum(unknown_count), 0) as pending_attendances
    from attendance_stats
    group by person_id
  )
  select
    person_id,
    total_events,
    filled_events,
    partially_filled_events,
    unfilled_events,
    (filled_events + partially_filled_events)::double precision / total_events as filled_ratio,
    total_attendances,
    pending_attendances
  from per_trainer
  order by filled_ratio asc, person_id;
$_$;

comment on function trainer_group_attendance_completion is '@behavior +list -connection';
grant all on function trainer_group_attendance_completion to anonymous;
--! EndIncluded functions/trainer_group_attendance_completion.sql
--! Included functions/federation_event_facets.sql
drop function if exists federated.federation_event_facets;
drop type if exists federated.federation_event_facets;
drop type if exists federated.federation_event_year;

create type federated.federation_event_year as (
  year integer,
  event_count integer,
  mapped_event_count integer
);
create type federated.federation_event_facets as (
  years federated.federation_event_year[]
);

comment on column federated.federation_event_year.year is '@notNull';
comment on column federated.federation_event_year.event_count is '@notNull';
comment on column federated.federation_event_year.mapped_event_count is '@notNull';
comment on column federated.federation_event_facets.years is '@notNull';

create function federated.federation_event_facets(
  federation federated.federation, include_cancelled boolean default true
)
returns federated.federation_event_facets
language sql stable as $$
  select row(array(
    select row(
      extract(year from e.start_date)::integer,
      count(*) filter (where include_cancelled is distinct from false or e.status <> 'cancelled')::integer,
      count(*) filter (
        where (include_cancelled is distinct from false or e.status <> 'cancelled')
          and e.venue_lat is not null and e.venue_lng is not null
      )::integer
    )::federated.federation_event_year
    from federated.event e
    where e.federation = federation.code
    group by extract(year from e.start_date)
    order by extract(year from e.start_date) desc
  ))::federated.federation_event_facets;
$$;

grant execute on function federated.federation_event_facets to anonymous;

comment on type federated.federation_event_year is '@name federation_event_year';
comment on type federated.federation_event_facets is '@name federation_event_facets';
comment on function federated.federation_event_facets is '@name federation_event_facets
@notNull';
--! EndIncluded functions/federation_event_facets.sql
--! Included functions/event_facets.sql
drop function if exists event_facets;

create or replace function event_facets(
  start_range timestamptz,
  end_range timestamptz,
  condition event_search_condition default null
) returns table(facet text, value text, count integer)
language sql stable as $$
  with mine as (
    select event_id from event_registration
    where person_id = any((select current_person_ids())::bigint[])
      and registration_status = 'active'
    union all
    select event_id from event_trainer
    where person_id = any((select current_person_ids())::bigint[])
  ), cohort_people as (
    select person_id, current_cohort_ids from app_private.tenant_relation
    where tenant_id = (select current_tenant_id()) and current_cohort_ids <> '{}'
  ), candidates as materialized (
    select i.id, i.type, i.location_id
    from event i
    where i.tenant_id = current_tenant_id()
      and start_range is not null
      and app_private.tstzrange_overlaps(i.range, tstzrange(start_range, end_range, '[)'))
      and ((condition).can_register is null or (event_registration_info(i)).can_register = (condition).can_register)
      and ((condition).parent_id is null or i.parent_id = (condition).parent_id)
      and ((condition).couple_id is null or exists (
        select 1 from event_registration r where r.event_id = i.id
          and r.registration_status = 'active' and r.couple_id = (condition).couple_id
      ))
      and (not coalesce((condition).only_mine, false) or i.id in (select event_id from mine))
      and (not coalesce((condition).relevant_only, false) or i.parent_id is null
        or i.id in (select event_id from mine)
        or i.parent_id in (select event_id from mine))
  ), trainers as materialized (
    select event_id, array_agg(person_id) as ids
    from event_trainer
    where event_id = any(array(select id from candidates))
    group by event_id
  ), participants as materialized (
    select r.event_id, array_agg(r.person_id) as ids
    from event_registration r
    left join event_registration parent on parent.id = r.parent_registration_id
    where r.event_id = any(array(select id from candidates))
      and r.registration_status = 'active' and r.person_id is not null
      and ((condition).couple_id is null or parent.couple_id = (condition).couple_id)
    group by r.event_id
  ), event_people as (
    select c.*, coalesce(t.ids, '{}') as trainers,
      case when (condition).couple_id is null then coalesce(t.ids, '{}') || coalesce(p.ids, '{}')
        else coalesce(p.ids, '{}') end as selected_people
    from candidates c
    left join trainers t on t.event_id = c.id
    left join participants p on p.event_id = c.id
  ), matches as (
    select *,
      (condition).types is null or type = any((condition).types) as type_matches,
      (condition).trainer_ids is null or trainers && (condition).trainer_ids as trainer_matches,
      (condition).participant_ids is null or case when (condition).cohort_id is null
        then selected_people && (condition).participant_ids
        else selected_people && array(
          select person_id from cohort_people c
          where (condition).cohort_id = any(c.current_cohort_ids) and person_id = any((condition).participant_ids)
        ) end as participant_matches,
      (condition).cohort_id is null or selected_people && array(
        select person_id from cohort_people c where (condition).cohort_id = any(c.current_cohort_ids)
      ) as cohort_matches,
      (condition).location_ids is null or location_id = any((condition).location_ids) as location_matches
    from event_people
  ), facets as (
    select m.id, 'type' as facet, upper(m.type::text) as value
    from matches m
    where m.trainer_matches and m.participant_matches and m.location_matches and m.cohort_matches
    union all
    select m.id, 'trainer', unnest(m.trainers)::text
    from matches m
    where m.type_matches and m.participant_matches and m.location_matches and m.cohort_matches
    union all
    select m.id, 'participant', person_id::text
    from matches m
    cross join lateral unnest(m.selected_people) person(person_id)
    where m.type_matches and m.trainer_matches and m.location_matches and m.cohort_matches
      and ((condition).cohort_id is null or person_id in (
        select person_id from cohort_people c where (condition).cohort_id = any(c.current_cohort_ids)
      ))
    union all
    select m.id, 'location', m.location_id::text
    from matches m
    where m.type_matches and m.trainer_matches and m.participant_matches and m.cohort_matches
      and m.location_id is not null
    union all
    select m.id, 'cohort', unnest(c.current_cohort_ids)::text
    from matches m
    cross join lateral unnest(m.selected_people) person(person_id)
    join cohort_people c using (person_id)
    where m.type_matches and m.trainer_matches and m.location_matches
      and ((condition).participant_ids is null or c.person_id = any((condition).participant_ids))
  )
  select facet, value, count(*)::integer
  from (select distinct id, facet, value from facets) events
  group by facet, value;
$$;
comment on function event_facets is '@behavior +list -connection';
grant execute on function event_facets to anonymous;
--! EndIncluded functions/event_facets.sql
--! Included functions/event_registration_info.sql
drop function if exists event_registration_info;
drop type if exists event_registration_info;

create type event_registration_info as (
  registrations integer,
  people integer,
  remaining_capacity integer,
  my boolean,
  can_register boolean,
  registration_open boolean
);

comment on column event_registration_info.registrations is '@notNull';
comment on column event_registration_info.people is '@notNull';
comment on column event_registration_info.my is '@notNull';
comment on column event_registration_info.can_register is '@notNull';
comment on column event_registration_info.registration_open is '@notNull';

create or replace function event_registration_info(e event)
  returns event_registration_info
  language sql stable security definer
  set search_path = pg_catalog, public, pg_temp
as $$
  with counts as (
    select
      count(*) filter (where parent_registration_id is null)::integer as registrations,
      count(person_id)::integer as people,
      count(*) filter (where person_id = any(current_person_ids())) > 0 as my
    from event_registration
    where event_id = e.id and registration_status = 'active'
  ), capacity as (
    select counts.*, coalesce(e.registration_period @> now(), false) as registration_open, case
      when e.capacity is null or e.capacity <= 0 then null
      else e.capacity
        - case e.capacity_unit
            when 'people' then people
            when 'registrations' then registrations
          end
    end as remaining_capacity
    from counts
  )
  select row(
    registrations, people, remaining_capacity, my,
    coalesce(
          registration_open
      and not e.is_cancelled
      and e.until > now()
      and coalesce(remaining_capacity > 0, true),
      false
    ),
    registration_open
  )::event_registration_info
  from capacity;
$$;

grant all on function event_registration_info to anonymous;
comment on function event_registration_info is '@notNull';
--! EndIncluded functions/event_registration_info.sql
--! Included functions/event_conflicts.sql
create or replace function event_conflicts(
  start_range timestamptz,
  end_range timestamptz,
  condition event_search_condition default null
) returns setof event_conflict
language sql stable as $$
  with events as materialized (
    select * from event e
    where e.tenant_id = current_tenant_id() and not e.is_cancelled
      and start_range is not null
      and app_private.tstzrange_overlaps(e.range, tstzrange(start_range, end_range, '[)'))
  ), participation as materialized (
    select e.id as event_id, p.*
    from events e
    cross join lateral (
      select person_id, true as trainer, null::bigint as couple_id
      from event_trainer where event_id = e.id
      union all
      select r.person_id, false, case when (condition).couple_id is not null then (
        select parent.couple_id from event_registration parent where parent.id = r.parent_registration_id
      ) end
      from event_registration r
      where r.event_id = e.id and r.registration_status = 'active' and r.person_id is not null
    ) p
  ), mine as (
    select event_id from event_registration
    where person_id = any((select current_person_ids())::bigint[]) and registration_status = 'active'
    union all
    select event_id from event_trainer
    where person_id = any((select current_person_ids())::bigint[])
  ), selected as (
    select e.id from events e
    where ((condition).types is null or e.type = any((condition).types))
      and ((condition).location_ids is null or e.location_id = any((condition).location_ids))
      and ((condition).parent_id is null or e.parent_id = (condition).parent_id)
      and ((condition).can_register is null or (event_registration_info(e::event)).can_register = (condition).can_register)
      and (not coalesce((condition).only_mine, false) or e.id in (select event_id from mine))
      and (not coalesce((condition).relevant_only, false) or e.parent_id is null
        or e.id in (select event_id from mine) or e.parent_id in (select event_id from mine))
      and ((condition).trainer_ids is null or exists (
        select 1 from participation p where p.event_id = e.id and p.trainer
          and p.person_id = any((condition).trainer_ids)
      ))
      and ((condition).couple_id is null or exists (
        select 1 from event_registration r where r.event_id = e.id
          and r.registration_status = 'active' and r.couple_id = (condition).couple_id
      ))
      and (((condition).participant_ids is null and (condition).cohort_id is null) or exists (
        select 1 from participation p
        where p.event_id = e.id
          and ((condition).couple_id is null or p.couple_id = (condition).couple_id)
          and ((condition).participant_ids is null or p.person_id = any((condition).participant_ids))
          and ((condition).cohort_id is null or exists (
            select 1 from app_private.tenant_relation r
            where r.tenant_id = (select current_tenant_id()) and r.person_id = p.person_id
              and (condition).cohort_id = any(r.current_cohort_ids)
          ))
      ))
  ), pairs as materialized (
    select a.id as first_id, a.name as first_name, a.since as first_since, a.until as first_until,
      b.id as second_id, b.name as second_name, b.since as second_since, b.until as second_until
    from events a
    join event b on a.id < b.id
      and b.tenant_id = current_tenant_id() and not b.is_cancelled
      and app_private.tstzrange_overlaps(b.range, a.range)
      and a.parent_id is distinct from b.id and b.parent_id is distinct from a.id
      and greatest(a.since, b.since) < least(a.until, b.until)
    -- Keep the counterpart even when only one event matches the calendar selectors.
    where a.id in (select id from selected) or b.id in (select id from selected)
  )
  select distinct a.person_id, p.name,
    pair.first_id, pair.first_name, pair.first_since, pair.first_until,
    pair.second_id, pair.second_name, pair.second_since, pair.second_until,
    tstzrange(greatest(pair.first_since, pair.second_since), least(pair.first_until, pair.second_until), '[)')
  from pairs pair
  join participation a on a.event_id = pair.first_id
  join participation b on b.event_id = pair.second_id and b.person_id = a.person_id
  join person p on p.id = a.person_id
  order by pair.first_since, pair.first_id, pair.second_since, pair.second_id, a.person_id;
$$;
comment on function event_conflicts is '@behavior +list -connection';
grant execute on function event_conflicts to anonymous;
--! EndIncluded functions/event_conflicts.sql
--! Included views/crawler_frontier_summary.sql
create or replace view crawler.frontier_summary as
select
  federation,
  kind,
  count(*)::int as total,
  count(*) filter (where fetch_status = 'pending')::int as fetch_pending,
  count(*) filter (where fetch_status = 'transient')::int as fetch_transient,
  count(*) filter (where fetch_status = 'error')::int as fetch_error,
  count(*) filter (where process_status = 'ok')::int as done,
  count(*) filter (where process_status = 'error')::int as process_error,
  count(*) filter (where process_status = 'pending' and fetch_status = 'ok')::int as process_ready,
  max(last_fetched_at) as latest,
  count(*) filter (where next_fetch_at <= now() and fetch_status in ('pending', 'transient'))::int as fetch_due,
  count(*) filter (where next_fetch_at <= now() and fetch_status = 'ok' and process_status = 'ok')::int as refetch_due
from crawler.frontier
group by federation, kind;

comment on view crawler.frontier_summary is '@name crawler_target_summary
@behavior +list -connection -insert -update -delete';
comment on column crawler.frontier_summary.federation is '@notNull';
comment on column crawler.frontier_summary.kind is '@notNull';
comment on column crawler.frontier_summary.total is '@notNull';
comment on column crawler.frontier_summary.fetch_pending is '@notNull';
comment on column crawler.frontier_summary.fetch_transient is '@notNull';
comment on column crawler.frontier_summary.fetch_error is '@notNull';
comment on column crawler.frontier_summary.done is '@notNull';
comment on column crawler.frontier_summary.process_error is '@notNull';
comment on column crawler.frontier_summary.process_ready is '@notNull';
comment on column crawler.frontier_summary.fetch_due is '@notNull';
comment on column crawler.frontier_summary.refetch_due is '@notNull';
grant select on crawler.frontier_summary to system_admin;
--! EndIncluded views/crawler_frontier_summary.sql
--! Included views/crawler_frontier_failure_group.sql
create or replace view crawler.frontier_failure_group as
select
  federation,
  kind,
  failure,
  http_status,
  left(regexp_replace(coalesce(nullif(error_text, ''), '-'), '\s+', ' ', 'g'), 180) as error_fingerprint,
  count(*)::int as count,
  max(failed_at) as failed_at
from crawler.frontier_failure
group by federation, kind, failure, http_status, error_fingerprint;

comment on view crawler.frontier_failure_group is '@name crawler_target_failure_group
@behavior +list -connection -insert -update -delete';
comment on column crawler.frontier_failure_group.federation is '@notNull';
comment on column crawler.frontier_failure_group.kind is '@notNull';
comment on column crawler.frontier_failure_group.failure is '@notNull';
comment on column crawler.frontier_failure_group.error_fingerprint is '@notNull';
comment on column crawler.frontier_failure_group.count is '@notNull';
comment on column crawler.frontier_failure_group.failed_at is '@notNull';
grant select on crawler.frontier_failure_group to system_admin;
--! EndIncluded views/crawler_frontier_failure_group.sql
--! Included functions/visible_file_ids.sql
create or replace function app_private.visible_file_ids()
  returns setof bigint
  language sql stable
  security definer
  set search_path = pg_catalog, public, pg_temp
as $$
  -- Start with cover candidates rather than probing every accessible event.
  with event_covers as materialized (
    select id, cover_image_id from event
    where tenant_id = (select current_tenant_id())
      and cover_image_id is not null
  )
  select id
  from file
  where tenant_id = (select current_tenant_id())
    and (is_public or uploaded_by = (select current_user_id())
      or (select pg_has_role(current_setting('role'), 'administrator', 'member')))

  union all

  select f.file_id
  from announcement_attachment f
  join app_private.visible_announcement_ids() a(id) on a.id = f.announcement_id
  where f.tenant_id = (select current_tenant_id())

  union all

  select f.file_id
  from article_attachment f
  join aktuality a on id = f.aktuality_id and a.tenant_id = f.tenant_id
  where a.tenant_id = (select current_tenant_id())
    and a.is_visible

  union all

  select image.file_id
  from location_image image
  join location
    on location.tenant_id = image.tenant_id
    and location.id = image.location_id
  where image.tenant_id = (select current_tenant_id())

  union all

  select cover_image_id
  from location
  where tenant_id = (select current_tenant_id())
    and cover_image_id is not null

  union all

  select cover_image_id from event_covers
  where id = any (array(
    select * from app_private.accessible_event_ids(null, array(select id from event_covers))
  ));
$$;

grant execute on function app_private.visible_file_ids() to anonymous;
--! EndIncluded functions/visible_file_ids.sql
--! Included policies/file.sql
select app_private.drop_policies('public.file');
create policy admin_all on file to administrator
  using (tenant_id = (select current_tenant_id()));
create policy uploader_manage on file
  using (tenant_id = (select current_tenant_id())
    and uploaded_by = (select current_user_id()));
create policy visible on file for select
  using (
    id in (select * from app_private.visible_file_ids())
    -- These uncorrelated subqueries use entity RLS, including share and partner access.
    or id in (
      select image_id from person where image_id is not null
      union all
      select image_id from couple where image_id is not null
      union all
      select image_id from cohort where image_id is not null
    )
  );

select app_private.drop_policies('public.announcement_attachment');
create policy current_tenant on announcement_attachment as restrictive
  using (tenant_id = (select current_tenant_id()));
create policy admin_all on announcement_attachment to administrator
  using (true);
create policy trainer_manage on announcement_attachment to trainer
  using (exists (
    select 1 from announcement a
    where a.id = announcement_attachment.announcement_id
      and a.author_id = (select current_user_id())));
create policy member_view on announcement_attachment for select
  using (exists (select 1 from announcement a where a.id = announcement_attachment.announcement_id));

select app_private.drop_policies('public.article_attachment');
create policy current_tenant on article_attachment as restrictive
  using (tenant_id = (select current_tenant_id()));
create policy admin_all on article_attachment to administrator
  using (true);
create policy public_view on article_attachment for select
  using (exists (select 1 from aktuality a where a.id = article_attachment.aktuality_id));
--! EndIncluded policies/file.sql
--! Included policies/tenant.sql
select app_private.drop_policies('public.tenant');

create policy system_admin_all on tenant to system_admin
  using (true);
create policy admin_current on tenant to administrator
  using (id = (select current_tenant_id()));
create policy public_view on tenant for select
  using (true);
--! EndIncluded policies/tenant.sql
--! Included policies/tenant_membership.sql
select app_private.drop_policies('public.tenant_membership');

create policy system_admin_all on tenant_membership to system_admin
  using (true);
create policy admin_all on tenant_membership to anonymous
  using (tenant_id = any ((select current_admin_tenant_ids())::bigint[]))
  with check (tenant_id = any ((select current_admin_tenant_ids())::bigint[]) and app_private.can_edit_person(person_id));
create policy view_visible_person on tenant_membership for select
  using (true);
--! EndIncluded policies/tenant_membership.sql
--! Included policies/tenant_trainer.sql
select app_private.drop_policies('public.tenant_trainer');

create policy system_admin_all on tenant_trainer to system_admin
  using (true);
create policy admin_all on tenant_trainer to anonymous
  using (tenant_id = any ((select current_admin_tenant_ids())::bigint[]))
  with check (tenant_id = any ((select current_admin_tenant_ids())::bigint[]) and app_private.can_edit_person(person_id));
create policy public_view on tenant_trainer for select
  using (true);
--! EndIncluded policies/tenant_trainer.sql
--! Included policies/tenant_administrator.sql
select app_private.drop_policies('public.tenant_administrator');

create policy system_admin_all on tenant_administrator to system_admin
  using (true);
create policy admin_all on tenant_administrator to anonymous
  using (tenant_id = any ((select current_admin_tenant_ids())::bigint[]))
  with check (tenant_id = any ((select current_admin_tenant_ids())::bigint[]) and app_private.can_edit_person(person_id));
create policy public_view on tenant_administrator for select
  using (true);
--! EndIncluded policies/tenant_administrator.sql

drop type if exists announcement_audience_role;
drop view if exists current_tenant_membership;
drop view if exists current_tenant_trainer;
drop view if exists current_tenant_administrator;
drop view if exists current_cohort_membership;

alter table tenant
  add column if not exists accent_light text[],
  add column if not exists accent_dark text[];

alter table tenant drop constraint if exists tenant_accent_light_check;
alter table tenant add constraint tenant_accent_light_check check (
  cardinality(accent_light) = 12 and array_to_string(accent_light, '') !~ '[;{}<>\\]|/\*'
);
alter table tenant drop constraint if exists tenant_accent_dark_check;
alter table tenant add constraint tenant_accent_dark_check check (
  cardinality(accent_dark) = 12 and array_to_string(accent_dark, '') !~ '[;{}<>\\]|/\*'
);

grant update(accent_light) on table tenant to administrator;
grant update(accent_dark) on table tenant to administrator;

update tenant set accent_light = array[
    'hsl(0deg 100% 99%)',
    'hsl(7deg 100% 98%)',
    'hsl(5deg 100% 95%)',
    'hsl(6deg 100% 92%)',
    'hsl(5deg 100% 89%)',
    'hsl(4deg 100% 85%)',
    'hsl(3deg 98% 81%)',
    'hsl(3deg 88% 74%)',
    'hsl(352deg 86% 51%)',
    'hsl(350deg 100% 44%)',
    'hsl(350deg 100% 43%)',
    'hsl(352deg 89% 22%)'
] where id = 1 and accent_light is null;

update tenant set accent_light = array[
    'hsl(50deg 20% 99.1%)',
    'hsl(47deg 52.9% 96.7%)',
    'hsl(46deg 38.2% 93.7%)',
    'hsl(44deg 32.7% 90.1%)',
    'hsl(43deg 29.9% 85.7%)',
    'hsl(41deg 28.3% 79.8%)',
    'hsl(39deg 27.6% 71.9%)',
    'hsl(36deg 27.2% 61.8%)',
    'hsl(36deg 20% 49.5%)',
    'hsl(36deg 19.8% 45.7%)',
    'hsl(36deg 20% 39%)',
    'hsl(36deg 16% 20%)'
] where id in (2, 4) and accent_light is null;

update tenant set accent_light = array[
    'hsl(45deg 67% 99%)',
    'hsl(46deg 100% 96%)',
    'hsl(47deg 100% 88%)',
    'hsl(45deg 100% 83%)',
    'hsl(43deg 100% 77%)',
    'hsl(39deg 100% 73%)',
    'hsl(39deg 81% 68%)',
    'hsl(40deg 70% 56%)',
    'hsl(40deg 73% 58%)',
    'hsl(40deg 67% 53%)',
    'hsl(41deg 100% 31%)',
    'hsl(38deg 38% 20%)'
] where id = 3 and accent_light is null;

update tenant set accent_dark = array[
    'hsl(0deg 26% 7%)',
    'hsl(4deg 32% 10%)',
    'hsl(359deg 66% 15%)',
    'hsl(352deg 100% 17%)',
    'hsl(352deg 93% 21%)',
    'hsl(356deg 70% 28%)',
    'hsl(358deg 59% 37%)',
    'hsl(357deg 58% 48%)',
    'hsl(352deg 86% 51%)',
    'hsl(358deg 56% 51%)',
    'hsl(3deg 100% 77%)',
    'hsl(5deg 100% 90%)'
] where id = 1 and accent_dark is null;

update tenant set accent_dark = array[
    'hsl(44deg 9% 8.3%)',
    'hsl(43deg 14.3% 9.6%)',
    'hsl(42deg 15.5% 13%)',
    'hsl(41deg 16.4% 15.6%)',
    'hsl(41deg 16.9% 17.8%)',
    'hsl(40deg 17.6% 20.8%)',
    'hsl(38deg 18.5% 26.4%)',
    'hsl(36deg 19.6% 35.1%)',
    'hsl(36deg 20% 49.5%)',
    'hsl(36deg 22.3% 54.5%)',
    'hsl(35deg 30% 64%)',
    'hsl(49deg 52% 93.8%)'
] where id in (2, 4) and accent_dark is null;

update tenant set accent_dark = array[
    'hsl(43deg 23% 6%)',
    'hsl(38deg 24% 9%)',
    'hsl(39deg 48% 11%)',
    'hsl(41deg 87% 12%)',
    'hsl(41deg 94% 14%)',
    'hsl(41deg 77% 19%)',
    'hsl(40deg 69% 24%)',
    'hsl(41deg 75% 30%)',
    'hsl(40deg 73% 58%)',
    'hsl(40deg 67% 53%)',
    'hsl(39deg 78% 61%)',
    'hsl(38deg 78% 85%)'
] where id = 3 and accent_dark is null;

comment on column aktuality.at_kat is '@behavior -*';

--! Included functions/save_events.sql
drop function save_events;
drop type event_details_input;
drop type event_input;
drop type event_registration_input;

create type event_registration_input as (
  person_id bigint,
  couple_id bigint,
  target_cohort_id bigint,
  is_cancelled boolean
);

create type event_input as (
  id bigint,
  since timestamptz,
  until timestamptz,
  is_cancelled boolean,
  registrations event_registration_input[]
);

create type event_details_input as (
  parent_id bigint,
  name text,
  type event_type,
  location_id bigint,
  location_text text,
  capacity integer,
  capacity_unit event_capacity_unit,
  is_visible boolean,
  is_public boolean,
  has_public_details boolean,
  enable_notes boolean,
  registration_period tstzrange
);

create or replace function save_events(
  details event_details_input,
  events event_input[],
  trainers event_trainer_input[] default '{}'::event_trainer_input[],
  cohort_ids bigint[] default '{}'::bigint[],
  series event_series_input default null
) returns setof event
  language plpgsql
as $$
declare
  event_to_save event_input;
  v_saved_event event;
  v_saved_event_ids bigint[] := '{}'::bigint[];
  v_tenant_id bigint := current_tenant_id();
  v_series_id bigint;
  v_assign_series boolean := (series).id is not null or (series).name is not null;
  v_is_visible boolean := coalesce((details).is_visible, true);
  v_is_public boolean := coalesce((details).is_public, false);
  v_has_public_details boolean := v_is_public and coalesce((details).has_public_details, false);
  v_enable_notes boolean := coalesce((details).enable_notes, false);
  v_expected_existing_count bigint;
  v_locked_existing_count bigint;
begin
  if details is null then
    raise exception 'event details are required';
  end if;

  if (details).type is null
    or (details).capacity is null
    or (details).capacity < 0
    or (details).capacity_unit is null then
    raise exception 'event details are incomplete';
  end if;

  if cardinality(coalesce(events, '{}'::event_input[])) = 0 then
    raise exception 'at least one event is required';
  end if;

  if exists (
    select 1 from unnest(events) i
    where i is null or i.since is null or i.until is null or i.until <= i.since
  ) then
    raise exception 'every event requires a valid time range';
  end if;

  if exists (select i.id from unnest(events) i where i.id is not null group by i.id having count(*) > 1) then
    raise exception 'an event may only be submitted once';
  end if;

  if exists (
    select 1
    from unnest(events) i
    cross join lateral unnest(coalesce(i.registrations, '{}'::event_registration_input[])) registration
    where (registration.person_id is null) = (registration.couple_id is null)
  ) then
    raise exception 'an event registration requires exactly one person or couple';
  end if;

  if exists (
    select 1
    from unnest(coalesce(trainers, '{}'::event_trainer_input[])) trainer
    where trainer.person_id is null or trainer.lessons_offered < 0
  ) then
    raise exception 'an event trainer requires a person and a non-negative lesson limit';
  end if;

  if exists (
    select 1 from unnest(events) i
    cross join lateral unnest(i.registrations) registration
    where registration.target_cohort_id is not null and (
      registration.person_id is null or registration.is_cancelled
      or not registration.target_cohort_id = any(coalesce(cohort_ids, '{}'))
    )
  ) then
    raise exception 'a cohort registration requires an active person and a selected cohort' using errcode = '22023';
  end if;

  if exists (
    select 1
    from unnest(coalesce(cohort_ids, '{}'::bigint[])) i(cohort_id)
    left join cohort cohort on cohort.id = i.cohort_id and cohort.tenant_id = v_tenant_id
    where i.cohort_id is not null and cohort.id is null
  ) then
    raise exception 'event cohort not found';
  end if;

  if exists (
    select 1 from unnest(events) i where i.id is null
  ) and (details).parent_id is not null and not exists (
    select 1
    from event parent
    where parent.id = (details).parent_id and parent.tenant_id = v_tenant_id
  ) then
    raise exception 'event parent % not found or not editable', (details).parent_id;
  end if;

  if v_assign_series then
    if (series).id is null then
      insert into event_series (name)
      values (coalesce((series).name, (details).name))
      returning id into v_series_id;
    else
      select e.id into v_series_id
      from event_series e where e.id = (series).id and e.tenant_id = v_tenant_id
      for update;

      if not found then
        raise exception 'event series % not found or not editable', (series).id;
      end if;
    end if;
  end if;

  select count(*) into v_expected_existing_count from unnest(events) i where i.id is not null;

  perform e.id
  from event e
  join unnest(events) i on i.id = e.id
  where i.id is not null and e.tenant_id = v_tenant_id
  order by e.id
  for update of e;

  get diagnostics v_locked_existing_count = row_count;
  if v_locked_existing_count <> v_expected_existing_count then
    raise exception 'one or more events were not found or are not editable';
  end if;

  foreach event_to_save in array events loop
    if event_to_save.id is null then
      insert into event (
        parent_id,
        series_id,
        since,
        until,
        is_cancelled,
        name,
        type,
        location_id,
        location_text,
        capacity,
        capacity_unit,
        is_visible,
        is_public,
        has_public_details,
        registration_period,
        enable_notes,
        description,
        summary,
        files_legacy
      ) values (
        (details).parent_id,
        v_series_id,
        event_to_save.since,
        event_to_save.until,
        coalesce(event_to_save.is_cancelled, false),
        (details).name,
        (details).type,
        (details).location_id,
        coalesce((details).location_text, ''),
        (details).capacity,
        (details).capacity_unit,
        v_is_visible,
        v_is_public,
        v_has_public_details,
        (details).registration_period,
        v_enable_notes,
        '',
        '',
        ''
      )
      returning * into v_saved_event;
    else
      update event e
      set since = event_to_save.since,
          until = event_to_save.until,
          is_cancelled = coalesce(event_to_save.is_cancelled, false),
          name = (details).name,
          type = (details).type,
          location_id = (details).location_id,
          location_text = coalesce((details).location_text, ''),
          capacity = (details).capacity,
          capacity_unit = (details).capacity_unit,
          is_visible = v_is_visible,
          is_public = v_is_public,
          has_public_details = v_has_public_details,
          registration_period = (details).registration_period,
          enable_notes = v_enable_notes,
          series_id = case
            when v_assign_series then v_series_id
            else e.series_id
          end
      where e.id = event_to_save.id and e.tenant_id = v_tenant_id
      returning * into v_saved_event;

      if not found then
        raise exception 'event % not found or not editable', event_to_save.id;
      end if;
    end if;

    v_saved_event_ids := array_append(v_saved_event_ids, v_saved_event.id);

    perform registration.id
    from event_registration registration
    where registration.event_id = v_saved_event.id
    order by registration.id
    for update;

    -- Release person slots before replacing couples with individuals or vice versa.
    with removed as (
      select registration.id
      from event_registration registration
      where registration.event_id = v_saved_event.id
        and registration.parent_registration_id is null
        and not exists (
          select 1 from unnest(event_to_save.registrations) desired
          where desired.person_id is not distinct from registration.person_id
            and desired.couple_id is not distinct from registration.couple_id
            and not coalesce(desired.is_cancelled, false)
        )
    )
    update event_registration registration
    set registration_status = 'cancelled',
        source = case when registration.parent_registration_id is null and registration.source is distinct from 'cohort'
          then 'manager'::event_registration_source else registration.source end
    from removed
    where registration.registration_status = 'active'
      and (registration.id = removed.id or registration.parent_registration_id = removed.id);

    -- Detach person rows from cancelled registrations when submitted as individuals.
    update event_registration registration
    set parent_registration_id = null
    where registration.id in (
      select distinct on (r.person_id) r.id
      from event_registration r
      join event_registration parent on parent.id = r.parent_registration_id
      where r.event_id = v_saved_event.id and parent.registration_status = 'cancelled'
        and exists (select 1 from unnest(event_to_save.registrations) desired where desired.person_id = r.person_id)
        and not exists (select 1 from event_registration standalone
          where standalone.event_id = r.event_id and standalone.person_id = r.person_id
            and standalone.parent_registration_id is null)
      order by r.person_id, r.id desc
    );

    -- Save the displayed list and explicit removals; reuse rows to preserve attendance.
    insert into event_registration as registration (
      event_id, person_id, couple_id, target_cohort_id, source, registration_status, status
    )
    select v_saved_event.id, choice.person_id, choice.couple_id, choice.target_cohort_id,
      case when choice.target_cohort_id is null then 'manager'::event_registration_source else 'cohort'::event_registration_source end,
      case when choice.is_cancelled then 'cancelled'::event_registration_status else 'active'::event_registration_status end,
      case when choice.person_id is not null then 'unknown'::attendance_type end
    from (
      select distinct on (choice.person_id, choice.couple_id) choice.*
      from unnest(event_to_save.registrations) with ordinality
        choice(person_id, couple_id, target_cohort_id, is_cancelled, position)
      order by choice.person_id, choice.couple_id, choice.position
    ) choice
    on conflict (event_id, couple_id, person_id) where parent_registration_id is null
    do update set registration_status = excluded.registration_status,
      source = excluded.source,
      target_cohort_id = excluded.target_cohort_id
    where (registration.registration_status, registration.target_cohort_id)
      is distinct from (excluded.registration_status, excluded.target_cohort_id);

    -- Cancel children of cancelled registrations; reuse person rows for active couple registrations.
    update event_registration child
    set registration_status = parent.registration_status, source = parent.source
    from event_registration parent
    where parent.event_id = v_saved_event.id
      and child.parent_registration_id = parent.id
      and parent.registration_status = 'cancelled'
      and (child.registration_status, child.source) is distinct from (parent.registration_status, parent.source);

    perform app_private.ensure_couple_person_registrations(registration.id)
    from event_registration registration
    where registration.event_id = v_saved_event.id
      and registration.couple_id is not null
      and registration.registration_status = 'active';
    insert into event_target_cohort (tenant_id, event_id, cohort_id)
    select v_tenant_id, v_saved_event.id, id
    from unnest(cohort_ids) cohort(id)
    where id is not null
    on conflict (event_id, cohort_id) do nothing;

    delete from event_target_cohort target
    where target.event_id = v_saved_event.id
      and not exists (select 1 from unnest(cohort_ids) cohort(id) where id = target.cohort_id);

  end loop;

  -- Keep the caller's trainer assignment until all edits and replacements are saved.
  with desired as (
    select distinct on (trainer.person_id) trainer.person_id, trainer.lessons_offered
    from unnest(coalesce(trainers, '{}'::event_trainer_input[]))
      with ordinality trainer(person_id, lessons_offered, position)
    order by trainer.person_id, trainer.position
  )
  insert into event_trainer (tenant_id, event_id, person_id, lessons_offered)
  select stored_event.tenant_id, stored_event.id, desired.person_id, desired.lessons_offered
  from event stored_event
  join unnest(v_saved_event_ids) saved(id) on saved.id = stored_event.id
  cross join desired
  on conflict (event_id, person_id) do update
  set lessons_offered = excluded.lessons_offered;

  delete from event_trainer e
  where e.event_id = any(v_saved_event_ids)
    and not exists (
      select 1
      from unnest(coalesce(trainers, '{}'::event_trainer_input[])) trainer
      where trainer.person_id = e.person_id
    );

  return query
  select stored_event.*
  from unnest(v_saved_event_ids) with ordinality saved(event_id, position)
  join event stored_event on stored_event.id = saved.event_id
  order by saved.position;
end;
$$;

comment on function save_events is '@behavior +list -connection';
grant execute on function save_events to anonymous;
--! EndIncluded functions/save_events.sql

comment on column public.person.id is '@behavior filterType:eq filterType:eqIn';
comment on column public.posting.account_id is '@behavior filterType:eq filterType:eqIn';
comment on column public.transaction.source is '@behavior filterType:eq filterType:eqIn';
comment on column federated.competitor.competitor_type is '@behavior filterType:eq filterType:eqIn';

comment on column federated.person.age_group_code is '@name ageGroup
@behavior -insert -update filterType:eq filterType:eqIn';
comment on column federated.person.gender is '@behavior filterType:eq filterType:eqIn';
comment on column federated.person.nationality is '@behavior filterType:eq filterType:eqIn';
--! Included functions/federation_people_facets.sql
create or replace function federated.federation_people_facets(
  federation federated.federation,
  search text default null,
  age_groups text[] default null,
  genders text[] default null,
  nationalities text[] default null
) returns table(facet text, value text, count integer)
language sql stable as $$
  with candidates as (
    select
      p.age_group_code as age_group,
      p.gender::text as gender,
      p.nationality as nationality
    from federated.person p
    where p.federation = federation.code
      and (nullif(trim(search), '') is null or p.external_id::text = trim(search) or p.id = trim(search)
        or p.search_name like '%' || replace(replace(replace(
          app_private.normalize_name(trim(search)), '!', '!!'), '%', '!%'), '_', '!_') || '%' escape '!')
  ), matches as (
    select *,
      coalesce(cardinality(age_groups), 0) = 0 or age_group = any(age_groups) as age_matches,
      coalesce(cardinality(genders), 0) = 0 or gender = any(genders) as gender_matches,
      coalesce(cardinality(nationalities), 0) = 0 or nationality = any(nationalities) as nationality_matches
    from candidates
  )
  select option.facet, option.value, count(*)::integer
  from matches m
  cross join lateral (values
    ('ageGroup', m.age_group, m.gender_matches and m.nationality_matches),
    ('gender', m.gender, m.age_matches and m.nationality_matches),
    ('nationality', m.nationality, m.age_matches and m.gender_matches)
  ) option(facet, value, matches)
  where option.matches and option.value is not null
  group by option.facet, option.value
  order by option.facet, option.value;
$$;

comment on function federated.federation_people_facets is '@name federation_people_facets
@behavior +list -connection';
grant execute on function federated.federation_people_facets to anonymous;
--! EndIncluded functions/federation_people_facets.sql

comment on column public.event.type is '@behavior filterType:eq filterType:eqIn';
comment on column public.series_info.id is '@notNull';
comment on column public.series_info.position is '@notNull';
comment on column public.series_info.length is '@notNull';
comment on column public.series_info.since is '@notNull';
comment on column public.series_info.until is '@notNull';
comment on column public.event.location_id is '@behavior filterType:eq filterType:eqIn';
comment on column public.event_trainer.person_id is '@behavior filterType:eq filterType:eqIn';
comment on column public.payment_debtor.person_id is '@behavior filterType:eq filterType:eqIn';
comment on table public.event is '@behavior +list -connection -insert
@ref trainers via:public.event_trainer behavior:"filterable -list -connection -single"';
comment on table public.payment is '@behavior +list +connection -insert -query:resource:list +query:resource:connection
@ref debtors via:public.payment_debtor behavior:"filterable -list -connection -single"';
comment on table public.transaction is '@behavior -insert -update
@ref postings via:public.posting behavior:"filterable -list -connection -single"';

do $$
begin
  if to_regtype('public.tenant_feature') is null then
    create type public.tenant_feature as enum ('public_site', 'starlet_import');
  end if;
end;
$$;

alter table public.tenant
  add column if not exists features public.tenant_feature[],
  add column if not exists enable_registration boolean,
  add column if not exists lock_events_by_default boolean,
  add column if not exists use_trainer_initials boolean;

-- NULL marks rows that predate these columns; subsequent runs preserve edits.
update public.tenant set
  features = case id
    when 1 then array['public_site']::public.tenant_feature[]
    when 3 then array['starlet_import']::public.tenant_feature[]
    else '{}'::public.tenant_feature[]
  end,
  enable_registration = id <> 3,
  lock_events_by_default = id = 3,
  use_trainer_initials = id = 3
where features is null;

alter table public.tenant
  alter column features set default '{}', alter column features set not null,
  alter column enable_registration set default true, alter column enable_registration set not null,
  alter column lock_events_by_default set default false, alter column lock_events_by_default set not null,
  alter column use_trainer_initials set default false, alter column use_trainer_initials set not null;

grant update (enable_registration, lock_events_by_default, use_trainer_initials)
  on public.tenant to administrator;

update public.tenant t
set origins = array(
  select lower(rtrim(regexp_replace(trim(host), '^https?://', '', 'i'), '/.'))
  from unnest(t.origins) with ordinality as hosts(host, pos)
  order by pos
)
where exists (select from unnest(t.origins) host where host ~* '^\s*https?://');

update public.tenant
set origins = array_append(origins, 'olymp.rozpisovnik.cz')
where id = 1 and not ('olymp.rozpisovnik.cz' = any(origins));

--! Included functions/reset_password.sql
create or replace function reset_password(email character varying) returns void
    language plpgsql strict security definer
    set search_path to pg_catalog, public, pg_temp
    as $$
declare
  v_tenant tenant;
  v_user users;
  v_token otp_token;
  v_payload jsonb := jsonb_build_array();
begin
  for v_user in (select * from users where u_email = email) loop
    insert into otp_token (user_id)
    values (v_user.id) returning * into v_token;

    insert into security_event (user_id, kind, method)
    values (v_user.id, 'password_reset_requested', 'manual');

    v_payload := v_payload || jsonb_build_object(
      'login', v_user.u_login,
      'email', v_user.u_email,
      'token', v_token.access_token,
      'people', (
        select jsonb_agg(person.name)
        from user_proxy join person on person_id=person.id
        where status = 'active' and user_id = v_user.id
      )
    );
  end loop;

  select * into v_tenant from tenant where id = current_tenant_id();

  if v_payload is not null then
    perform graphile_worker.add_job('forgotten_password_generate', json_build_object(
      'origin', 'https://' || v_tenant.origins[1],
      'intent', '/zapomenute-heslo',
      'users', v_payload
    ));
  end if;
end;
$$;

grant all on function reset_password to anonymous;
--! EndIncluded functions/reset_password.sql
