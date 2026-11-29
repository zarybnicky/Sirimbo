create or replace function app_private.tg_tenant__tenant_settings() returns trigger
  language plpgsql
  as $$
begin
  insert into tenant_settings (tenant_id, settings)
  values (new.id, '{}'::jsonb);
  return new;
end;
$$;

create or replace trigger _100_tenant_settings
  after insert on tenant
  for each row execute function app_private.tg_tenant__tenant_settings();
