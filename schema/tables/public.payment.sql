CREATE TABLE public.payment (
    id bigint NOT NULL,
    tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL,
    accounting_period_id bigint NOT NULL,
    cohort_subscription_id bigint,
    event_id bigint,
    status public.payment_status NOT NULL,
    variable_symbol text,
    specific_symbol text,
    is_auto_credit_allowed boolean DEFAULT true NOT NULL,
    due_at timestamp with time zone,
    paid_at timestamp with time zone,
    created_at timestamp with time zone DEFAULT now() NOT NULL,
    updated_at timestamp with time zone DEFAULT now() NOT NULL,
    kind public.payment_kind GENERATED ALWAYS AS (
CASE
    WHEN (event_id IS NOT NULL) THEN 'event'::public.payment_kind
    WHEN (cohort_subscription_id IS NOT NULL) THEN 'cohort-subscription'::public.payment_kind
    ELSE 'other'::public.payment_kind
END) STORED
);

COMMENT ON TABLE public.payment IS '@behavior +list +connection -insert -query:resource:list +query:resource:connection
@ref debtors via:public.payment_debtor behavior:"filterable -list -connection -single"';

GRANT ALL ON TABLE public.payment TO anonymous;
ALTER TABLE public.payment ENABLE ROW LEVEL SECURITY;

ALTER TABLE ONLY public.payment
    ADD CONSTRAINT payment_pkey PRIMARY KEY (id);
ALTER TABLE ONLY public.payment
    ADD CONSTRAINT payment_tenant_id_id_key UNIQUE (tenant_id, id);
ALTER TABLE ONLY public.payment
    ADD CONSTRAINT payment_accounting_period_id_fkey FOREIGN KEY (accounting_period_id) REFERENCES public.accounting_period(id);
ALTER TABLE ONLY public.payment
    ADD CONSTRAINT payment_cohort_subscription_id_fkey FOREIGN KEY (cohort_subscription_id) REFERENCES public.cohort_subscription(id) ON UPDATE CASCADE ON DELETE SET NULL;
ALTER TABLE ONLY public.payment
    ADD CONSTRAINT payment_event_id_fkey FOREIGN KEY (event_id) REFERENCES public.event(id) ON UPDATE CASCADE ON DELETE CASCADE;
ALTER TABLE ONLY public.payment
    ADD CONSTRAINT payment_tenant_id_accounting_period_fkey FOREIGN KEY (tenant_id, accounting_period_id) REFERENCES public.accounting_period(tenant_id, id) ON UPDATE CASCADE ON DELETE RESTRICT;
ALTER TABLE ONLY public.payment
    ADD CONSTRAINT payment_tenant_id_fkey FOREIGN KEY (tenant_id) REFERENCES public.tenant(id) ON UPDATE CASCADE ON DELETE CASCADE;
COMMENT ON CONSTRAINT payment_tenant_id_id_key ON public.payment IS '@behavior -query:resource:single -constraint:resource:update -constraint:resource:delete';
COMMENT ON CONSTRAINT payment_event_id_fkey ON public.payment IS '@fieldName event
@foreignFieldName payments';

CREATE POLICY admin_manage ON public.payment TO administrator USING (true);
CREATE POLICY current_tenant ON public.payment AS RESTRICTIVE USING ((tenant_id = ( SELECT public.current_tenant_id() AS current_tenant_id)));
CREATE POLICY member_view ON public.payment FOR SELECT TO member USING ((id = ANY (ARRAY( SELECT app_private.visible_payment_ids() AS visible_payment_ids))));

CREATE TRIGGER _100_timestamps BEFORE INSERT OR UPDATE ON public.payment FOR EACH ROW EXECUTE FUNCTION app_private.tg__timestamps();
CREATE TRIGGER _200_fill_accounting_period BEFORE INSERT ON public.payment FOR EACH ROW EXECUTE FUNCTION app_private.tg_payment__fill_accounting_period();

CREATE INDEX payment_accounting_period_id_idx ON public.payment USING btree (accounting_period_id);
CREATE INDEX payment_cohort_subscription_id_idx ON public.payment USING btree (cohort_subscription_id);
CREATE UNIQUE INDEX payment_event_instance_id_idx ON public.payment USING btree (event_id) WHERE (event_id IS NOT NULL);
CREATE INDEX payment_tenant_id_idx ON public.payment USING btree (tenant_id);
