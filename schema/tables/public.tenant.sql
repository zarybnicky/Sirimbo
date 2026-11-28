CREATE TABLE public.tenant (
    id bigint NOT NULL,
    name text NOT NULL,
    origins text[] DEFAULT ARRAY[]::text[] NOT NULL,
    cz_ico text DEFAULT ''::text NOT NULL,
    cz_dic text DEFAULT ''::text NOT NULL,
    address public.address_domain,
    description text DEFAULT ''::text NOT NULL,
    bank_account text DEFAULT ''::text NOT NULL,
    csts_id integer,
    created_at timestamp with time zone DEFAULT now(),
    accent_light text[],
    accent_dark text[],
    features public.tenant_feature[] DEFAULT '{}'::public.tenant_feature[] NOT NULL,
    enable_registration boolean DEFAULT true NOT NULL,
    lock_events_by_default boolean DEFAULT false NOT NULL,
    use_trainer_initials boolean DEFAULT false NOT NULL,
    CONSTRAINT tenant_accent_dark_check CHECK (((cardinality(accent_dark) = 12) AND (array_to_string(accent_dark, ''::text) !~ '[;{}<>\\]|/\*'::text))),
    CONSTRAINT tenant_accent_light_check CHECK (((cardinality(accent_light) = 12) AND (array_to_string(accent_light, ''::text) !~ '[;{}<>\\]|/\*'::text)))
);

COMMENT ON TABLE public.tenant IS '@behavior +list -connection -insert -delete -singularRelation:resource:single -query:resource:connection';
COMMENT ON COLUMN public.tenant.created_at IS '@behavior -attribute:insert -attribute:update';

GRANT SELECT ON TABLE public.tenant TO anonymous;
GRANT ALL ON TABLE public.tenant TO system_admin;
GRANT UPDATE(name) ON TABLE public.tenant TO administrator;
GRANT UPDATE(cz_ico) ON TABLE public.tenant TO administrator;
GRANT UPDATE(cz_dic) ON TABLE public.tenant TO administrator;
GRANT UPDATE(address) ON TABLE public.tenant TO administrator;
GRANT UPDATE(description) ON TABLE public.tenant TO administrator;
GRANT UPDATE(bank_account) ON TABLE public.tenant TO administrator;
GRANT UPDATE(csts_id) ON TABLE public.tenant TO administrator;
GRANT UPDATE(accent_light) ON TABLE public.tenant TO administrator;
GRANT UPDATE(accent_dark) ON TABLE public.tenant TO administrator;
GRANT UPDATE(enable_registration) ON TABLE public.tenant TO administrator;
GRANT UPDATE(lock_events_by_default) ON TABLE public.tenant TO administrator;
GRANT UPDATE(use_trainer_initials) ON TABLE public.tenant TO administrator;
ALTER TABLE public.tenant ENABLE ROW LEVEL SECURITY;

ALTER TABLE ONLY public.tenant
    ADD CONSTRAINT tenant_pkey PRIMARY KEY (id);

CREATE POLICY admin_current ON public.tenant TO administrator USING ((id = ( SELECT public.current_tenant_id() AS current_tenant_id)));
CREATE POLICY public_view ON public.tenant FOR SELECT USING (true);
CREATE POLICY system_admin_all ON public.tenant TO system_admin USING (true);
