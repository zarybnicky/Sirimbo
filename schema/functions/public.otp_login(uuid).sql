CREATE FUNCTION public.otp_login(token uuid) RETURNS public.login_result
    LANGUAGE plpgsql STRICT SECURITY DEFINER
    SET search_path TO 'pg_catalog', 'public', 'pg_temp'
    AS $$
declare
  v_token otp_token;
  usr users;
  jwt jwt_token;
begin
  update otp_token t set used_at = now()
  where t.access_token = token and t.used_at is null and t.expires_at > now()
    and t.user_id is not null
    and (
      t.intent = 'password_reset'
      or (t.intent in ('event_handoff', 'tenant_handoff') and t.tenant_id = current_tenant_id())
    )
  returning t.* into v_token;
  if not found then
    insert into security_event (user_id, kind, method)
    values ((select user_id from otp_token where access_token = token), 'login_failed', 'otp');
    return null;
  end if;
  select * into usr from users where id = v_token.user_id;

  jwt := app_private.create_jwt_token(usr);
  perform app_private.set_login_claims(jwt);

  update users set last_login = now() where id = usr.id;
  insert into security_event (user_id, kind, method)
  values (usr.id, 'login_succeeded', 'otp');
  return (usr, jwt);
end;
$$;

GRANT ALL ON FUNCTION public.otp_login(token uuid) TO anonymous;
