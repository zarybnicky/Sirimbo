CREATE TABLE public.posting (
    id bigint NOT NULL,
    tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL,
    transaction_id bigint NOT NULL,
    account_id bigint NOT NULL,
    original_account_id bigint,
    amount numeric(19,4) NOT NULL,
    created_at timestamp with time zone DEFAULT now() NOT NULL,
    updated_at timestamp with time zone DEFAULT now() NOT NULL
);

COMMENT ON TABLE public.posting IS '@behavior +list +connection -insert -update -delete -query:resource:list -query:resource:connection -query:resource:single';
COMMENT ON COLUMN public.posting.account_id IS '@behavior filterType:eq filterType:eqIn';

GRANT ALL ON TABLE public.posting TO anonymous;
ALTER TABLE public.posting ENABLE ROW LEVEL SECURITY;

ALTER TABLE ONLY public.posting
    ADD CONSTRAINT posting_pkey PRIMARY KEY (id);
ALTER TABLE ONLY public.posting
    ADD CONSTRAINT posting_account_fkey FOREIGN KEY (tenant_id, account_id) REFERENCES public.account(tenant_id, id) ON UPDATE CASCADE ON DELETE RESTRICT;
ALTER TABLE ONLY public.posting
    ADD CONSTRAINT posting_original_account_id_fkey FOREIGN KEY (original_account_id) REFERENCES public.account(id);
ALTER TABLE ONLY public.posting
    ADD CONSTRAINT posting_tenant_id_fkey FOREIGN KEY (tenant_id) REFERENCES public.tenant(id) ON UPDATE CASCADE ON DELETE CASCADE;
ALTER TABLE ONLY public.posting
    ADD CONSTRAINT posting_transaction_fkey FOREIGN KEY (tenant_id, transaction_id) REFERENCES public.transaction(tenant_id, id) ON UPDATE CASCADE ON DELETE CASCADE;
COMMENT ON CONSTRAINT posting_account_fkey ON public.posting IS '@fieldName account
@foreignFieldName postings';
COMMENT ON CONSTRAINT posting_transaction_fkey ON public.posting IS '@fieldName transaction
@foreignFieldName postings';

CREATE POLICY admin_manage ON public.posting TO administrator USING (true);
CREATE POLICY current_tenant ON public.posting AS RESTRICTIVE USING ((tenant_id = ( SELECT public.current_tenant_id() AS current_tenant_id)));
CREATE POLICY member_view ON public.posting FOR SELECT TO member USING ((account_id = ANY (ARRAY( SELECT public.current_account_ids() AS current_account_ids))));

CREATE TRIGGER _100_timestamps BEFORE INSERT OR UPDATE ON public.posting FOR EACH ROW EXECUTE FUNCTION app_private.tg__timestamps();
CREATE TRIGGER _900_fix_balance_entries AFTER INSERT OR DELETE OR UPDATE OF amount OR TRUNCATE ON public.posting FOR EACH STATEMENT EXECUTE FUNCTION app_private.tg_account_balances__update();

CREATE INDEX posting_account_id_idx ON public.posting USING btree (account_id);
CREATE INDEX posting_original_account_id_idx ON public.posting USING btree (original_account_id);
CREATE INDEX posting_tenant_id_idx ON public.posting USING btree (tenant_id);
CREATE INDEX posting_transaction_id_idx ON public.posting USING btree (transaction_id);
