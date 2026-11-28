CREATE FUNCTION public.register_without_invitation(email text, passwd text) RETURNS public.login_result
    LANGUAGE plpgsql STRICT SECURITY DEFINER
    SET search_path TO 'pg_catalog', 'public', 'pg_temp'
    AS $$
declare
  v_salt text;
  usr users;
  jwt jwt_token;
begin
  v_salt := encode(digest('######TK.-.OLYMP######', 'md5'), 'hex');
  insert into users (u_email, u_pass) values (email, encode(digest(v_salt || passwd || v_salt, 'sha1'), 'hex')) returning * into usr;
  jwt := app_private.create_jwt_token(usr);
  perform app_private.set_login_claims(jwt);
  insert into security_event (user_id, kind, method)
  values (usr.id, 'registration', 'manual');
  return (usr, jwt);
end
$$;

GRANT ALL ON FUNCTION public.register_without_invitation(email text, passwd text) TO anonymous;
