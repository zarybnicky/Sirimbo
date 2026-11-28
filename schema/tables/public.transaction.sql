CREATE TABLE public.transaction (
    id bigint NOT NULL,
    tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL,
    accounting_period_id bigint NOT NULL,
    payment_id bigint,
    source public.transaction_source NOT NULL,
    created_at timestamp with time zone DEFAULT now() NOT NULL,
    updated_at timestamp with time zone DEFAULT now() NOT NULL,
    description text,
    effective_date timestamp with time zone NOT NULL
);

COMMENT ON TABLE public.transaction IS '@behavior -insert -update
@ref postings via:public.posting behavior:"filterable -list -connection -single"';
COMMENT ON COLUMN public.transaction.source IS '@behavior filterType:eq filterType:eqIn';

GRANT ALL ON TABLE public.transaction TO anonymous;
ALTER TABLE public.transaction ENABLE ROW LEVEL SECURITY;

ALTER TABLE ONLY public.transaction
    ADD CONSTRAINT transaction_pkey PRIMARY KEY (id);
ALTER TABLE ONLY public.transaction
    ADD CONSTRAINT transaction_tenant_id_id_key UNIQUE (tenant_id, id);
ALTER TABLE ONLY public.transaction
    ADD CONSTRAINT transaction_accounting_period_fkey FOREIGN KEY (tenant_id, accounting_period_id) REFERENCES public.accounting_period(tenant_id, id) ON UPDATE CASCADE ON DELETE RESTRICT;
ALTER TABLE ONLY public.transaction
    ADD CONSTRAINT transaction_payment_fkey FOREIGN KEY (tenant_id, payment_id) REFERENCES public.payment(tenant_id, id) ON UPDATE CASCADE ON DELETE CASCADE;
ALTER TABLE ONLY public.transaction
    ADD CONSTRAINT transaction_tenant_id_fkey FOREIGN KEY (tenant_id) REFERENCES public.tenant(id) ON UPDATE CASCADE ON DELETE CASCADE;
COMMENT ON CONSTRAINT transaction_tenant_id_id_key ON public.transaction IS '@behavior -query:resource:single -constraint:resource:update -constraint:resource:delete';
COMMENT ON CONSTRAINT transaction_accounting_period_fkey ON public.transaction IS '@fieldName accountingPeriod
@foreignFieldName transactions';
COMMENT ON CONSTRAINT transaction_payment_fkey ON public.transaction IS '@fieldName payment
@foreignFieldName transactions';

CREATE POLICY admin_manage ON public.transaction TO administrator USING (true);
CREATE POLICY current_tenant ON public.transaction AS RESTRICTIVE USING ((tenant_id = ( SELECT public.current_tenant_id() AS current_tenant_id)));
CREATE POLICY member_view ON public.transaction FOR SELECT TO member USING (((id = ANY (ARRAY( SELECT posting.transaction_id
   FROM public.posting))) OR (payment_id = ANY (ARRAY( SELECT app_private.visible_payment_ids() AS visible_payment_ids)))));

CREATE TRIGGER _100_timestamps BEFORE INSERT OR UPDATE ON public.transaction FOR EACH ROW EXECUTE FUNCTION app_private.tg__timestamps();
CREATE TRIGGER _200_fill_accounting_period BEFORE INSERT ON public.transaction FOR EACH ROW EXECUTE FUNCTION app_private.tg_payment__fill_accounting_period();
CREATE TRIGGER _300_effective_date BEFORE INSERT OR UPDATE ON public.transaction FOR EACH ROW EXECUTE FUNCTION app_private.tg_transaction__effective_date();

CREATE INDEX transaction_accounting_period_id_idx ON public.transaction USING btree (accounting_period_id);
CREATE INDEX transaction_payment_id_idx ON public.transaction USING btree (payment_id);
CREATE INDEX transaction_tenant_id_idx ON public.transaction USING btree (tenant_id);
