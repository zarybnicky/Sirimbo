CREATE FUNCTION app_private.queue_announcement_notifications(in_announcement_id bigint) RETURNS void
    LANGUAGE plpgsql SECURITY DEFINER
    SET search_path TO 'pg_catalog', 'public', 'pg_temp'
    AS $$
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

COMMENT ON FUNCTION app_private.queue_announcement_notifications(in_announcement_id bigint) IS '@omit';

GRANT ALL ON FUNCTION app_private.queue_announcement_notifications(in_announcement_id bigint) TO anonymous;
