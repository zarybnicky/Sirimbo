CREATE FUNCTION app_private.rebuild_tenant_relation(target_tenant_id bigint, target_person_id bigint) RETURNS void
    LANGUAGE plpgsql SECURITY DEFINER
    SET search_path TO 'pg_catalog', 'public', 'pg_temp'
    AS $$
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
