CREATE TABLE federated.person (
    id text GENERATED ALWAYS AS (((federation || ':'::text) || (external_id)::text)) STORED NOT NULL,
    federation text NOT NULL,
    external_id bigint NOT NULL,
    canonical_name text,
    first_name text,
    last_name text,
    gender federated.gender,
    dob date,
    nationality text,
    age_group text,
    medical_checkup_expiration date,
    medical_checkup_type text,
    created_at timestamp with time zone DEFAULT now() NOT NULL,
    search_name text GENERATED ALWAYS AS (app_private.normalize_name(COALESCE(canonical_name, public.immutable_concat_ws(' '::text, VARIADIC ARRAY[first_name, last_name])))) STORED,
    age_group_code text,
    birth_year integer,
    national_reference text,
    club_id bigint
);

COMMENT ON TABLE federated.person IS '@name federation_person
@behavior -insert -update -delete -list
@ref people via:public.person_federation_link;public.person behavior:"+list -connection"
@ref competitionResults via:federated.competitor_component;federated.competitor;federated.competition_result behavior:"+list -connection"';
COMMENT ON COLUMN federated.person.gender IS '@behavior filterType:eq filterType:eqIn';
COMMENT ON COLUMN federated.person.nationality IS '@behavior filterType:eq filterType:eqIn';
COMMENT ON COLUMN federated.person.age_group IS '@behavior -*';
COMMENT ON COLUMN federated.person.age_group_code IS '@name ageGroup
@behavior -insert -update filterType:eq filterType:eqIn';
COMMENT ON COLUMN federated.person.national_reference IS '@behavior -*';

GRANT SELECT ON TABLE federated.person TO anonymous;

ALTER TABLE ONLY federated.person
    ADD CONSTRAINT person_federation_external_id_key UNIQUE (federation, external_id);
ALTER TABLE ONLY federated.person
    ADD CONSTRAINT person_pkey PRIMARY KEY (id);
ALTER TABLE ONLY federated.person
    ADD CONSTRAINT person_age_group_code_fkey FOREIGN KEY (age_group_code) REFERENCES federated.age_group(code);
ALTER TABLE ONLY federated.person
    ADD CONSTRAINT person_club_id_fkey FOREIGN KEY (club_id) REFERENCES federated.federation_club(id);
ALTER TABLE ONLY federated.person
    ADD CONSTRAINT person_federation_fkey FOREIGN KEY (federation) REFERENCES federated.federation(code);
COMMENT ON CONSTRAINT person_age_group_code_fkey ON federated.person IS '@fieldName ageGroupDetails
@backwardBehavior -single -list -connection';
COMMENT ON CONSTRAINT person_club_id_fkey ON federated.person IS '@fieldName club
@behavior -manyRelation:resource:connection -manyRelation:resource:list';
COMMENT ON CONSTRAINT person_federation_fkey ON federated.person IS '@foreignFieldName people';

CREATE TRIGGER _resolve_age_group BEFORE INSERT OR UPDATE OF age_group ON federated.person FOR EACH ROW EXECUTE FUNCTION app_private.tg_resolve_age_group();

CREATE INDEX federated_person_csts_search_name_trgm_idx ON federated.person USING gin (search_name public.gin_trgm_ops) WHERE (federation = 'csts'::text);
CREATE INDEX federated_person_wdsf_national_reference_idx ON federated.person USING btree (national_reference) WHERE (federation = 'wdsf'::text);
CREATE INDEX idx_person_search_name_trgm ON federated.person USING gin (search_name public.gin_trgm_ops);
CREATE INDEX person_age_group_code_idx ON federated.person USING btree (age_group_code);
CREATE INDEX person_club_id_idx ON federated.person USING btree (club_id);
CREATE INDEX person_external_id_text_idx ON federated.person USING btree (((external_id)::text));
