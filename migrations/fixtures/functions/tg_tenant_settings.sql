create or replace function app_private.tg_tenant_settings() returns trigger
  language plpgsql
  as $$
begin
  insert into public.tenant_settings (tenant_id, settings)
  values (new.id, '{}'::jsonb);
  return new;
end;
$$;
