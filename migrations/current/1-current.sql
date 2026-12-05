do $$
begin
  if not exists (
    select from pg_attribute
    where attrelid = 'scoreboard_record'::regclass and attname = 'competition_total_score' and not attisdropped
  ) then
    alter type scoreboard_record add attribute competition_total_score bigint;
  end if;
end;
$$;
comment on column scoreboard_record.competition_total_score is '@notNull';

--!include functions/scoreboard.sql
--!include functions/tg_tenant__tenant_settings.sql

insert into tenant_settings (tenant_id, settings)
select id, '{}'::jsonb from tenant
on conflict (tenant_id) do nothing;

comment on table tenant is '@behavior +list -connection +insert +delete -singularRelation:resource:single -query:resource:connection';

drop function if exists public.trainer_group_attendance_completion(timestamptz, timestamptz);

--!include functions/event_trainer_summary.sql
--!include functions/event_daily_summary.sql

do $$
begin
  if not exists (
    select 1 from pg_type t
    join pg_namespace n on n.oid = t.typnamespace
    where n.nspname = 'public' and t.typname = 'training_discipline'
  ) then
    create type training_discipline as enum ('standard', 'latin', 'conditioning');
  end if;
end
$$;

alter table tenant_trainer
  add column if not exists disciplines training_discipline[] not null
  default '{}'::training_discipline[];
alter table event
  add column if not exists disciplines training_discipline[] not null
  default '{}'::training_discipline[];

--!include functions/save_events.sql

update event set description = summary
where (description is null or description = '') and (summary is not null and summary <> '') and summary <> description;

comment on column event.summary is '@deprecated';
