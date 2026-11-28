CREATE TABLE app_private.tenant_relation (
    tenant_id bigint NOT NULL,
    person_id bigint NOT NULL,
    current_roles public.tenant_role[] DEFAULT '{}'::public.tenant_role[] NOT NULL,
    expired_roles public.tenant_role[] DEFAULT '{}'::public.tenant_role[] NOT NULL,
    pending_roles public.tenant_role[] DEFAULT '{}'::public.tenant_role[] NOT NULL,
    current_cohort_ids bigint[] DEFAULT '{}'::bigint[] NOT NULL,
    expired_cohort_ids bigint[] DEFAULT '{}'::bigint[] NOT NULL,
    has_event_participation boolean DEFAULT false NOT NULL,
    has_roles boolean GENERATED ALWAYS AS (((current_roles <> '{}'::public.tenant_role[]) OR (expired_roles <> '{}'::public.tenant_role[]) OR (pending_roles <> '{}'::public.tenant_role[]))) STORED,
    is_current boolean GENERATED ALWAYS AS ((current_roles <> '{}'::public.tenant_role[])) STORED,
    is_former boolean GENERATED ALWAYS AS (((current_roles = '{}'::public.tenant_role[]) AND (expired_roles <> '{}'::public.tenant_role[]))) STORED
);

GRANT SELECT ON TABLE app_private.tenant_relation TO anonymous;

ALTER TABLE ONLY app_private.tenant_relation
    ADD CONSTRAINT tenant_relation_pkey PRIMARY KEY (tenant_id, person_id);
ALTER TABLE ONLY app_private.tenant_relation
    ADD CONSTRAINT tenant_relation_person_id_fkey FOREIGN KEY (person_id) REFERENCES public.person(id) ON DELETE CASCADE;
ALTER TABLE ONLY app_private.tenant_relation
    ADD CONSTRAINT tenant_relation_tenant_id_fkey FOREIGN KEY (tenant_id) REFERENCES public.tenant(id) ON DELETE CASCADE;

CREATE INDEX tenant_relation_current_idx ON app_private.tenant_relation USING btree (tenant_id, person_id) INCLUDE (current_roles) WHERE is_current;
CREATE INDEX tenant_relation_person_idx ON app_private.tenant_relation USING btree (person_id, tenant_id);
