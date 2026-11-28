CREATE VIEW app_private.current_tenant_relation AS
 SELECT tenant_id,
    person_id,
    current_roles,
    expired_roles,
    pending_roles,
    current_cohort_ids,
    expired_cohort_ids,
    has_event_participation,
    has_roles,
    is_current,
    is_former
   FROM app_private.tenant_relation
  WHERE ((tenant_id = ( SELECT public.current_tenant_id() AS current_tenant_id)) AND is_current);

GRANT SELECT ON TABLE app_private.current_tenant_relation TO anonymous;
