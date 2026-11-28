CREATE FUNCTION app_private.person_membership_candidates(membership_state text) RETURNS TABLE(person_id bigint, in_state boolean, cohort_ids bigint[], is_trainer boolean, is_admin boolean)
    LANGUAGE sql STABLE
    AS $$
  select p.id,
    coalesce(case membership_state when 'current' then r.is_current when 'former' then r.is_former end, false),
    coalesce(case membership_state when 'current' then r.current_cohort_ids when 'former' then r.expired_cohort_ids end, '{}'),
    coalesce('trainer' = any(case membership_state when 'current' then r.current_roles when 'former' then r.expired_roles end), false),
    coalesce('administrator' = any(case membership_state when 'current' then r.current_roles when 'former' then r.expired_roles end), false)
  from person p
  left join app_private.tenant_relation r on r.person_id = p.id and r.tenant_id = current_tenant_id();
$$;

GRANT ALL ON FUNCTION app_private.person_membership_candidates(membership_state text) TO anonymous;
