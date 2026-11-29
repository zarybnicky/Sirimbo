--!include functions/scoreboard.sql
--!include functions/tg_tenant__tenant_settings.sql

insert into tenant_settings (tenant_id, settings)
select id, '{}'::jsonb from tenant
on conflict (tenant_id) do nothing;

comment on table tenant is '@behavior +list -connection +insert +delete -singularRelation:resource:single -query:resource:connection';
