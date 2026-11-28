CREATE FUNCTION app_private.tg_security_event__range() RETURNS trigger
    LANGUAGE plpgsql SECURITY DEFINER
    SET search_path TO 'pg_catalog', 'public', 'pg_temp'
    AS $$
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
