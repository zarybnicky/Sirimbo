CREATE FUNCTION public.get_current_user(version_id text DEFAULT NULL::text) RETURNS public.users
    LANGUAGE sql SECURITY DEFINER
    SET search_path TO 'pg_catalog', 'public', 'pg_temp'
    AS $$
  update users
  set
    last_active_at = now(),
    last_version = version_id
  where id = current_user_id()
  returning *;
$$;

COMMENT ON FUNCTION public.get_current_user(version_id text) IS '@behavior -*';

GRANT ALL ON FUNCTION public.get_current_user(version_id text) TO anonymous;
