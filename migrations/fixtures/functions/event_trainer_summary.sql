create or replace function event_trainer_summary(
  start_range timestamptz,
  end_range timestamptz,
  condition event_search_condition default null
) returns table(person_id bigint, group_count integer, lesson_count integer, attendance trainer_group_attendance_completion)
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
  )
  select trainer.person_id,
    count(*) filter (where e.type = 'group')::integer,
    count(*) filter (where e.type = 'lesson')::integer,
    row(
      trainer.person_id,
      count(*) filter (where e.type = 'group' and e.until <= now())::integer,
      count(*) filter (where e.type = 'group' and e.until <= now() and (e.stats).total > 0 and (e.stats).unknown = 0)::integer,
      count(*) filter (where e.type = 'group' and e.until <= now() and (e.stats).unknown > 0 and (e.stats).unknown < (e.stats).total)::integer,
      count(*) filter (where e.type = 'group' and e.until <= now() and ((e.stats).total = 0 or (e.stats).unknown = (e.stats).total))::integer,
      coalesce(count(*) filter (where e.type = 'group' and e.until <= now() and (e.stats).total > (e.stats).unknown)::double precision
        / nullif(count(*) filter (where e.type = 'group' and e.until <= now()), 0), 0),
      coalesce(sum((e.stats).total) filter (where e.type = 'group' and e.until <= now()), 0)::integer,
      coalesce(sum((e.stats).unknown) filter (where e.type = 'group' and e.until <= now()), 0)::integer
    )::trainer_group_attendance_completion
  from events e
  join event_trainer trainer on trainer.event_id = e.id
  where e.id in (select id from selected) and e.type in ('group', 'lesson')
  group by trainer.person_id;
$$;

comment on function event_trainer_summary is '@behavior +list -connection';
grant execute on function event_trainer_summary to anonymous;
