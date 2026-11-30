do $$
begin
  if to_regtype('public.event_daily_count') is null then
    create type event_daily_count as (day date, event_type text, count integer);
  end if;
  if to_regtype('public.event_calendar_span') is null then
    create type event_calendar_span as (id text, name text, event_type text, start_date date, end_date date);
  end if;
  if to_regtype('public.event_daily_summary_result') is null then
    create type event_daily_summary_result as (days event_daily_count[], spans event_calendar_span[]);
  end if;
end;
$$;

comment on column event_calendar_span.id is '@notNull';
comment on column event_calendar_span.event_type is '@notNull';
comment on column event_calendar_span.start_date is '@notNull';
comment on column event_calendar_span.end_date is '@notNull';
comment on column event_daily_count.day is '@notNull';
comment on column event_daily_count.event_type is '@notNull';
comment on column event_daily_count.count is '@notNull';
comment on column event_daily_summary_result.days is '@notNull';
comment on column event_daily_summary_result.spans is '@notNull';

create or replace function event_daily_summary(
  start_range timestamptz,
  end_range timestamptz,
  condition event_search_condition default null,
  summary_timezone text default 'Europe/Prague'
) returns event_daily_summary_result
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

  ), competition_people as materialized (
    select link.person_id, fp.id as federation_person_id
    from person_federation_link link
    join federated.person fp on (fp.federation, fp.external_id) = (link.federation, link.external_id)
    where coalesce((condition).with_competitions, true)
      and not coalesce((condition).can_register, false)
      and (not coalesce((condition).only_mine, false)
        or (condition).participant_ids is not null or (condition).cohort_id is not null or (condition).couple_id is not null
        or link.person_id = any((select current_person_ids())::bigint[]))
      and ((condition).participant_ids is null or link.person_id = any((condition).participant_ids))
      and ((condition).cohort_id is null or exists (
        select 1 from app_private.tenant_relation r
        where r.tenant_id = current_tenant_id() and r.person_id = link.person_id
          and (condition).cohort_id = any(r.current_cohort_ids)
      ))
      and ((condition).participant_ids is not null or (condition).cohort_id is not null
        or (condition).couple_id is not null or coalesce((condition).only_mine, false)
        or link.person_id in (select person_id from app_private.current_tenant_relation))
  ), competitors as materialized (
    select distinct cc.competitor_id
    from federated.competitor_component cc
    where cc.person_id in (select federation_person_id from competition_people)
      and ((condition).couple_id is null or cc.competitor_id in (
        select competitor_id from couple_federation_link where couple_id = (condition).couple_id
      ))
    union
    select competitor_id from couple_federation_link
    where couple_id = (condition).couple_id
      and coalesce((condition).with_competitions, true)
      and not coalesce((condition).can_register, false)
      and (condition).participant_ids is null and (condition).cohort_id is null
  ), overlapping_competitions as materialized (
    select id from federated.event
    where start_range is not null and status <> 'cancelled'
      and range && daterange(
        (start_range at time zone summary_timezone)::date,
        ((end_range - interval '1 microsecond') at time zone summary_timezone)::date + 1,
        '[)'
      )
  ), competition_events as (
    select p.event_id
    from federated.competition_participation p
    join federated.competition c on c.id = p.competition_id
    where p.competitor_id = any(array(select competitor_id from competitors))
      and c.status <> 'cancelled'
      and p.event_id = any(array(select id from overlapping_competitions))
    union
    select o.event_id
    from federated.official_assignment o
    where o.person_id in (
      select federation_person_id from competition_people p
      where (condition).couple_id is null or p.person_id in (
        select man_id from couple where id = (condition).couple_id
        union all select woman_id from couple where id = (condition).couple_id
      )
    )
      and o.event_id = any(array(select id from overlapping_competitions))
  ), my_federation_people as materialized (
    select fp.id
    from person_federation_link link
    join federated.person fp on (fp.federation, fp.external_id) = (link.federation, link.external_id)
    where coalesce((condition).only_mine, false)
      and link.person_id = any((select current_person_ids())::bigint[])
  ), my_competition_events as (
    select p.event_id
    from federated.competition_participation p
    join federated.competition c on c.id = p.competition_id
    where c.status <> 'cancelled'
      and p.event_id = any(array(select id from overlapping_competitions))
      and p.competitor_id = any(array(
        select competitor_id from federated.competitor_component
        where person_id in (select id from my_federation_people)
      ))
    union
    select event_id from federated.official_assignment
    where person_id in (select id from my_federation_people)
      and event_id = any(array(select id from overlapping_competitions))
  ), calendar_events as (
    select 'event:' || e.id as id, e.name, upper(e.type::text) as event_type,
      (e.since at time zone summary_timezone)::date as start_date,
      ((e.until - interval '1 microsecond') at time zone summary_timezone)::date as end_date
    from events e
    where e.id in (select id from selected) and e.until > e.since
    union all
    select 'competition:' || e.id, e.name, 'COMPETITION', e.start_date, coalesce(e.end_date, e.start_date)
    from federated.event e
    where e.id in (select event_id from competition_events) and e.status <> 'cancelled'
      and (not coalesce((condition).only_mine, false) or e.id in (select event_id from my_competition_events))
  )
  select row(
    array(
      select row(start_date, event_type, count(*)::integer)::event_daily_count
      from calendar_events where start_date = end_date
      group by start_date, event_type order by start_date, event_type
    ),
    array(
      select row(id, name, event_type, start_date, end_date)::event_calendar_span
      from calendar_events where start_date < end_date
      order by start_date, end_date desc, id
    )
  )::event_daily_summary_result;
$$;
grant execute on function event_daily_summary to anonymous;
