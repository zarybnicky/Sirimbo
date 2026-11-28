CREATE FUNCTION app_private.tg_tenant_relation__refresh() RETURNS trigger
    LANGUAGE plpgsql SECURITY DEFINER
    SET search_path TO 'pg_catalog', 'public', 'pg_temp'
    AS $$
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
