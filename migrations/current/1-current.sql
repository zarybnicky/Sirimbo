
--!include functions/tg_tenant_settings.sql

create or replace trigger _100_tenant_settings
  after insert on public.tenant
  for each row execute function app_private.tg_tenant_settings();

insert into public.tenant_settings (tenant_id, settings)
select id, '{}'::jsonb from public.tenant
on conflict (tenant_id) do nothing;

comment on table public.tenant is '@behavior +list -connection +insert +delete -singularRelation:resource:single -query:resource:connection';
