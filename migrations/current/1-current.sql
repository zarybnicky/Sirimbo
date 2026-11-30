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
--!include functions/event_trainer_summary.sql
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

--!include functions/event_daily_summary.sql

insert into tenant_settings (tenant_id, settings)
select id, '{}'::jsonb from tenant
on conflict (tenant_id) do nothing;

comment on table tenant is '@behavior +list -connection +insert +delete -singularRelation:resource:single -query:resource:connection';

drop function if exists public.trainer_group_attendance_completion(timestamptz, timestamptz);
