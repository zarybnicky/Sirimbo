CREATE TABLE federated.age_group (
  code text NOT NULL PRIMARY KEY,
  name text NOT NULL,
  aliases text[] DEFAULT CAST('{}' AS text[]) NOT NULL,
  allowed_to_dance_in text[] DEFAULT CAST('{}' AS text[]) NOT NULL,
  age int4range,
  person_age int4range,
  is_person boolean DEFAULT false NOT NULL,
  is_couple boolean DEFAULT false NOT NULL,
  is_team boolean DEFAULT false NOT NULL,
  is_competition boolean DEFAULT false NOT NULL,
  divisions text[] DEFAULT CAST('{}' AS text[]) NOT NULL,
  CHECK (NOT (isempty(age))),
  CHECK (NOT (isempty(person_age)))
);

CREATE TABLE federated.couple_age_rule (
  age_group_code text NOT NULL REFERENCES federated.age_group (code),
  division text DEFAULT 'General'::text NOT NULL,
  older_age int4range NOT NULL,
  younger_age int4range NOT NULL,
  CHECK (NOT (isempty(older_age))),
  CHECK (NOT (isempty(younger_age))),
  PRIMARY KEY (age_group_code, division)
);

CREATE TABLE federated.dance (
  code text NOT NULL PRIMARY KEY,
  name text NOT NULL,
  discipline text NOT NULL
);

CREATE TABLE federated.dance_program (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  code text UNIQUE,
  name text NOT NULL,
  discipline text,
  is_default boolean DEFAULT false NOT NULL,
  created_at timestamp with time zone DEFAULT now() NOT NULL
);

CREATE TYPE federated.competitor_type AS ENUM ('couple', 'solo', 'duo', 'trio', 'formation', 'group', 'team');

CREATE TABLE federated.category (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  name text NOT NULL,
  series text NOT NULL,
  discipline text NOT NULL,
  age_group text NOT NULL,
  gender_group text DEFAULT 'mixed'::text NOT NULL,
  class text NOT NULL,
  competitor_type federated.competitor_type DEFAULT CAST('couple' AS federated.competitor_type) NOT NULL,
  base_dance_program_id bigint REFERENCES federated.dance_program (id),
  age_group_code text REFERENCES federated.age_group (code),
  UNIQUE (series, discipline, age_group, gender_group, class, competitor_type)
);

CREATE TABLE federated.dance_program_dance (
  program_id bigint NOT NULL REFERENCES federated.dance_program (id)
    ON DELETE CASCADE,
  dance_code text NOT NULL REFERENCES federated.dance (code),
  dance_order int NOT NULL,
  PRIMARY KEY (program_id, dance_code),
  UNIQUE (program_id, dance_order)
);

CREATE TABLE federated.federation (
  code text NOT NULL PRIMARY KEY,
  name text NOT NULL
);

CREATE TABLE federated.competitor (
  id text GENERATED ALWAYS AS ((federation || ':'::text) || external_id) STORED NOT NULL PRIMARY KEY,
  federation text NOT NULL REFERENCES federated.federation (code),
  competitor_type federated.competitor_type NOT NULL,
  age_group text,
  name text,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  age_group_code text REFERENCES federated.age_group (code),
  search_name text GENERATED ALWAYS AS (app_private.normalize_name(name)) STORED,
  external_id text CONSTRAINT competitor_external_id_text_not_null NOT NULL,
  latest_result_at date,
  latest_entry_at date,
  divisions text[] DEFAULT CAST('{}' AS text[]) NOT NULL,
  active boolean,
  since timestamp with time zone,
  until timestamp with time zone,
  UNIQUE (federation, external_id)
);

CREATE TABLE federated.competitor_category_progress (
  competitor_id text NOT NULL REFERENCES federated.competitor (id),
  category_id bigint NOT NULL REFERENCES federated.category (id),
  points numeric(10, 3) DEFAULT 0 NOT NULL,
  domestic_finals int DEFAULT 0 NOT NULL,
  foreign_finals int DEFAULT 0 NOT NULL,
  PRIMARY KEY (competitor_id, category_id)
);

CREATE TABLE federated.federation_club (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  federation text NOT NULL REFERENCES federated.federation (code),
  external_id text NOT NULL,
  name text NOT NULL,
  city text,
  country text,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  UNIQUE (federation, external_id),
  UNIQUE (federation, id)
);

CREATE TABLE federated.competitor_club_affiliation (
  competitor_id text NOT NULL REFERENCES federated.competitor (id),
  club_id bigint NOT NULL REFERENCES federated.federation_club (id),
  valid_from date NOT NULL,
  valid_to date,
  CHECK (
    valid_to IS NULL
      OR valid_to >= valid_from
  ),
  EXCLUDE USING gist (competitor_id WITH =, club_id WITH =, (daterange(valid_from, COALESCE(valid_to, 'infinity'::date), '[)'::text)) WITH &&),
  PRIMARY KEY (competitor_id, club_id, valid_from)
);

CREATE TYPE federated.event_status AS ENUM ('unknown', 'planned', 'in_progress', 'completed', 'postponed', 'cancelled');

CREATE TABLE federated.event (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  federation text NOT NULL REFERENCES federated.federation (code),
  external_id text NOT NULL,
  name text,
  start_date date NOT NULL,
  end_date date,
  location text,
  city text,
  country text,
  street_address text,
  postal_code text,
  address_note text,
  geo_reference text,
  floor_size text,
  contact_name text,
  contact_phone text,
  contact_email text,
  website_url text,
  organizing_club_id bigint REFERENCES federated.federation_club (id),
  range daterange GENERATED ALWAYS AS (daterange(start_date, (COALESCE(end_date, start_date)) + 1, '[)'::text)) STORED,
  venue_lat double precision,
  venue_lng double precision,
  venue_location_source text,
  venue_location_ref text,
  status federated.event_status DEFAULT CAST('unknown' AS federated.event_status) NOT NULL,
  extra_id text,
  CHECK (
    end_date IS NULL
      OR end_date >= start_date
  ),
  UNIQUE (federation, external_id),
  UNIQUE (federation, id),
  FOREIGN KEY(federation, organizing_club_id)
    REFERENCES federated.federation_club (federation, id)
);

CREATE TYPE federated.competition_type AS ENUM ('cup', 'ranking', 'league', 'championship', 'top_level', 'super_league', 'g_cup', 'unknown');

CREATE TABLE federated.competition (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  federation text NOT NULL REFERENCES federated.federation (code),
  external_id text NOT NULL,
  event_id bigint NOT NULL REFERENCES federated.event (id),
  category_id bigint NOT NULL REFERENCES federated.category (id),
  start_date date NOT NULL,
  end_date date,
  check_in_end time,
  registration_fee numeric(10, 3),
  participants_total int,
  excused_total int,
  completed_at timestamp with time zone,
  competition_type federated.competition_type,
  status federated.event_status DEFAULT CAST('unknown' AS federated.event_status) NOT NULL,
  CHECK (
    end_date IS NULL
      OR end_date >= start_date
  ),
  UNIQUE (federation, external_id),
  UNIQUE (federation, id),
  UNIQUE (id, category_id),
  UNIQUE (id, event_id),
  FOREIGN KEY(federation, event_id)
    REFERENCES federated.event (federation, id)
);

CREATE TABLE federated.competition_entry (
  competition_id bigint NOT NULL REFERENCES federated.competition (id),
  competitor_id text NOT NULL REFERENCES federated.competitor (id),
  cancelled boolean DEFAULT false NOT NULL,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  club_id bigint REFERENCES federated.federation_club (id),
  represents text,
  country text,
  PRIMARY KEY (competition_id, competitor_id)
);

CREATE TABLE federated.competition_result (
  competition_id bigint NOT NULL REFERENCES federated.competition (id),
  competitor_id text NOT NULL REFERENCES federated.competitor (id),
  start_number text,
  ranking int NOT NULL,
  ranking_to int,
  point_gain numeric(10, 3),
  final_gain numeric(10, 3),
  is_final boolean,
  completion_status text,
  last_round text,
  last_dance text,
  club_id bigint REFERENCES federated.federation_club (id),
  represents text,
  country text,
  CHECK (
    ranking_to IS NULL
      OR ranking_to >= ranking
  ),
  PRIMARY KEY (competition_id, competitor_id)
);

CREATE TYPE federated.scoring_method AS ENUM ('skating_marks', 'skating_places', 'ajs-3.0');

CREATE TABLE federated.competition_round (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  competition_id bigint NOT NULL REFERENCES federated.competition (id),
  round_label text,
  round_key text NOT NULL,
  round_index int,
  dance_program_id bigint NOT NULL REFERENCES federated.dance_program (id),
  scoring_method federated.scoring_method NOT NULL,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  UNIQUE (competition_id, round_key),
  UNIQUE (id, competition_id),
  UNIQUE (id, dance_program_id)
);

CREATE TABLE federated.competition_round_result (
  round_id bigint NOT NULL REFERENCES federated.competition_round (id)
    ON DELETE CASCADE,
  competitor_id text NOT NULL REFERENCES federated.competitor (id),
  overall_ranking int,
  overall_ranking_to int,
  qualified_next boolean,
  overall_score numeric(10, 3),
  dance_results real[],
  CHECK (
    overall_ranking IS NULL
      OR overall_ranking_to IS NULL
      OR overall_ranking_to >= overall_ranking
  ),
  PRIMARY KEY (round_id, competitor_id)
);

CREATE TYPE federated.gender AS ENUM ('male', 'female', 'other', 'unknown');

CREATE TABLE federated.person (
  id text GENERATED ALWAYS AS ((federation || ':'::text) || external_id::text) STORED NOT NULL PRIMARY KEY,
  federation text NOT NULL REFERENCES federated.federation (code),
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
  age_group_code text REFERENCES federated.age_group (code),
  birth_year int,
  national_reference text,
  club_id bigint REFERENCES federated.federation_club (id),
  UNIQUE (federation, external_id)
);

CREATE TYPE federated.official_role AS ENUM ('adjudicator', 'chairperson', 'invigilator', 'scrutineer', 'lead_scrutineer');

CREATE TABLE federated.competition_official (
  competition_id bigint NOT NULL REFERENCES federated.competition (id)
    ON DELETE CASCADE,
  person_id text NOT NULL REFERENCES federated.person (id),
  role federated.official_role NOT NULL,
  external_id text,
  judge_label text,
  PRIMARY KEY (competition_id, person_id, role)
);

CREATE TABLE federated.competition_round_judge (
  round_id bigint NOT NULL REFERENCES federated.competition_round (id)
    ON DELETE CASCADE,
  person_judge_id text NOT NULL REFERENCES federated.person (id),
  judge_index int NOT NULL,
  judge_label text,
  PRIMARY KEY (round_id, person_judge_id),
  UNIQUE (round_id, judge_index)
);

CREATE TYPE federated.competitor_role AS ENUM ('lead', 'follow', 'member', 'substitute');

CREATE TABLE federated.competitor_component (
  competitor_id text NOT NULL REFERENCES federated.competitor (id)
    ON DELETE CASCADE,
  person_id text NOT NULL REFERENCES federated.person (id),
  role federated.competitor_role NOT NULL,
  PRIMARY KEY (competitor_id, person_id)
);

CREATE TABLE federated.event_official (
  event_id bigint NOT NULL REFERENCES federated.event (id)
    ON DELETE CASCADE,
  person_id text NOT NULL REFERENCES federated.person (id),
  role federated.official_role NOT NULL,
  discipline text DEFAULT ''::text NOT NULL,
  grade text,
  PRIMARY KEY (event_id, person_id, role, discipline)
);

CREATE TABLE federated.person_club_membership (
  person_id text NOT NULL REFERENCES federated.person (id),
  club_id bigint NOT NULL REFERENCES federated.federation_club (id),
  valid_from date NOT NULL,
  valid_to date,
  CHECK (
    valid_to IS NULL
      OR valid_to >= valid_from
  ),
  EXCLUDE USING gist (person_id WITH =, club_id WITH =, (daterange(valid_from, COALESCE(valid_to, 'infinity'::date), '[)'::text)) WITH &&),
  PRIMARY KEY (person_id, club_id, valid_from)
);

CREATE TYPE federated.person_license_kind AS ENUM ('athlete', 'trainer', 'adjudicator', 'chairperson', 'invigilator', 'scrutineer', 'lead_scrutineer', 'examiner', 'dj', 'head_judge', 'official');

CREATE TYPE federated.person_license_discipline AS ENUM ('general', 'standard', 'latin', 'breaking', 'hiphop', 'caribbean', 'stage', 'smooth', 'disco', 'solo_syncro_choreo', 'ten_dance', 'show_dance_standard', 'show_dance_latin', 'formation_standard', 'formation_latin', 'pd_standard', 'pd_latin', 'pd_ten_dance', 'pd_show_dance_standard', 'pd_show_dance_latin', 'unknown', 'esports');

CREATE TYPE federated.person_license_status AS ENUM ('active', 'expired', 'revoked', 'resting', 'retired', 'aspiring', 'suspended', 'unknown', 'temporary');

CREATE TABLE federated.person_license (
  person_id text NOT NULL REFERENCES federated.person (id)
    ON DELETE CASCADE,
  federation text NOT NULL REFERENCES federated.federation (code),
  kind federated.person_license_kind NOT NULL,
  discipline federated.person_license_discipline DEFAULT CAST('general' AS federated.person_license_discipline) NOT NULL,
  grade text,
  valid_until date,
  status federated.person_license_status DEFAULT CAST('unknown' AS federated.person_license_status) NOT NULL,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  PRIMARY KEY (person_id, kind, discipline)
);

CREATE TABLE federated.ranklist (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  federation text NOT NULL REFERENCES federated.federation (code),
  category_id bigint NOT NULL REFERENCES federated.category (id),
  name text NOT NULL,
  UNIQUE (federation, category_id)
);

CREATE TABLE federated.ranklist_snapshot (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  ranklist_id bigint NOT NULL REFERENCES federated.ranklist (id),
  kind text DEFAULT 'default'::text NOT NULL,
  as_of_date date NOT NULL,
  UNIQUE (ranklist_id, as_of_date, kind)
);

CREATE TABLE federated.ranklist_entry (
  snapshot_id bigint NOT NULL REFERENCES federated.ranklist_snapshot (id),
  competitor_id text NOT NULL REFERENCES federated.competitor (id),
  ranking int NOT NULL,
  ranking_to int,
  points numeric(10, 3),
  CHECK (
    ranking_to IS NULL
      OR ranking_to >= ranking
  ),
  PRIMARY KEY (snapshot_id, competitor_id)
);

CREATE TABLE federated.round_dance (
  round_id bigint NOT NULL,
  dance_program_id bigint NOT NULL,
  dance_code text NOT NULL,
  dance_order int NOT NULL,
  PRIMARY KEY (round_id, dance_order),
  UNIQUE (round_id, dance_order, dance_code),
  FOREIGN KEY(dance_program_id, dance_code)
    REFERENCES federated.dance_program_dance (program_id, dance_code),
  FOREIGN KEY(round_id, dance_program_id)
    REFERENCES federated.competition_round (id, dance_program_id)
    ON UPDATE CASCADE
    ON DELETE CASCADE
);

CREATE TYPE federated.score_component AS ENUM ('mark', 'places', 'ajs_tq', 'ajs_mm', 'ajs_ps', 'ajs_cp', 'ajs_reduction');

CREATE TABLE federated.judge_score (
  round_id bigint NOT NULL REFERENCES federated.competition_round (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  dance_order int NOT NULL,
  dance_code text NOT NULL,
  judge_person_id bigint NOT NULL,
  competitor_id text NOT NULL,
  component federated.score_component NOT NULL,
  score numeric(10, 3) NOT NULL,
  raw_score text,
  PRIMARY KEY (round_id, dance_order, judge_person_id, competitor_id, component),
  FOREIGN KEY(round_id, dance_order, dance_code)
    REFERENCES federated.round_dance (round_id, dance_order, dance_code)
    ON DELETE CASCADE
    DEFERRABLE
);

CREATE TYPE public.address_type AS (street text, conscription_number text, orientation_number text, district text, city text, region text, postal_code text);

CREATE DOMAIN public.address_domain AS public.address_type CONSTRAINT address_domain_check
  CHECK (
  value IS NULL
    OR ((value).street IS NOT NULL
    AND (value).conscription_number IS NOT NULL
    AND (value).orientation_number IS NOT NULL
    AND (value).city IS NOT NULL
    AND (value).region IS NOT NULL
    AND (value).postal_code IS NOT NULL)
);

CREATE TYPE public.tenant_feature AS ENUM ('public_site', 'starlet_import');

CREATE TABLE public.tenant (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  name text NOT NULL,
  origins text[] DEFAULT CAST(ARRAY[] AS text[]) NOT NULL,
  cz_ico text DEFAULT ''::text NOT NULL,
  cz_dic text DEFAULT ''::text NOT NULL,
  address public.address_domain,
  description text DEFAULT ''::text NOT NULL,
  bank_account text DEFAULT ''::text NOT NULL,
  csts_id int,
  created_at timestamp with time zone DEFAULT now(),
  accent_light text[],
  accent_dark text[],
  features public.tenant_feature[] DEFAULT CAST('{}' AS public.tenant_feature[]) NOT NULL,
  enable_registration boolean DEFAULT true NOT NULL,
  lock_events_by_default boolean DEFAULT false NOT NULL,
  use_trainer_initials boolean DEFAULT false NOT NULL,
  CHECK (
    cardinality(accent_dark) = 12
      AND array_to_string(accent_dark, ''::text) !~ E'[;{}<>\\\\]|/\\*'::text
  ),
  CHECK (
    cardinality(accent_light) = 12
      AND array_to_string(accent_light, ''::text) !~ E'[;{}<>\\\\]|/\\*'::text
  )
);

CREATE TABLE public.accounting_period (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  name text DEFAULT ''::text NOT NULL,
  since timestamp with time zone NOT NULL,
  until timestamp with time zone NOT NULL,
  range tstzrange GENERATED ALWAYS AS (tstzrange(since, until, '[)'::text)) STORED NOT NULL,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  EXCLUDE USING gist (tenant_id WITH =, range WITH &&),
  UNIQUE (tenant_id, since),
  EXCLUDE USING gist (tenant_id WITH =, range WITH &&),
  UNIQUE (tenant_id, id)
);

CREATE TABLE public.cohort_group (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  name text NOT NULL,
  description text DEFAULT ''::text NOT NULL,
  ordering int DEFAULT 1 NOT NULL,
  is_public boolean DEFAULT true NOT NULL,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  UNIQUE (tenant_id, id)
);

CREATE TABLE public.event_series (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  name text,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  UNIQUE (tenant_id, id)
);

CREATE TABLE public.form_responses (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  type text NOT NULL,
  data jsonb NOT NULL,
  url text NOT NULL,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE
);

CREATE TABLE public.tenant_settings (
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL PRIMARY KEY REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  settings jsonb NOT NULL
);

CREATE TABLE public.users (
  id bigint CONSTRAINT users_u_id_not_null NOT NULL PRIMARY KEY,
  u_login public.citext,
  u_pass char(40) NOT NULL,
  u_jmeno text,
  u_prijmeni text,
  u_email public.citext NOT NULL,
  updated_at timestamp with time zone DEFAULT now() CONSTRAINT users_u_timestamp_not_null NOT NULL,
  created_at timestamp with time zone DEFAULT CURRENT_TIMESTAMP CONSTRAINT users_u_created_at_not_null NOT NULL,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  last_login timestamp with time zone,
  last_active_at timestamp with time zone,
  last_version text
);

CREATE TABLE public.aktuality (
  id bigint CONSTRAINT aktuality_at_id_not_null NOT NULL PRIMARY KEY,
  at_kdo bigint REFERENCES public.users (id)
    ON UPDATE RESTRICT
    ON DELETE RESTRICT,
  at_kat text DEFAULT '1'::text NOT NULL,
  at_jmeno text NOT NULL,
  at_text text NOT NULL,
  at_preview text NOT NULL,
  at_foto bigint,
  updated_at timestamp with time zone,
  created_at timestamp with time zone DEFAULT now(),
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  title_photo_url text,
  is_visible boolean DEFAULT true NOT NULL,
  published_at timestamp with time zone DEFAULT now(),
  CHECK (
    NOT (is_visible)
      OR published_at IS NOT NULL
  )
);

CREATE TYPE public.announcement_status AS ENUM ('draft', 'scheduled', 'published', 'archived');

CREATE TABLE public.announcement (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  author_id bigint REFERENCES public.users (id)
    ON UPDATE RESTRICT
    ON DELETE RESTRICT,
  title text NOT NULL,
  body text NOT NULL,
  is_sticky boolean DEFAULT false NOT NULL,
  created_at timestamp with time zone DEFAULT CURRENT_TIMESTAMP NOT NULL,
  updated_at timestamp with time zone,
  scheduled_since timestamp with time zone,
  scheduled_until timestamp with time zone,
  status public.announcement_status DEFAULT CAST('draft' AS public.announcement_status) NOT NULL,
  CHECK (
    scheduled_since IS NULL
      OR scheduled_until IS NULL
      OR scheduled_since < scheduled_until
  )
);

CREATE TABLE public.dokumenty (
  id bigint CONSTRAINT dokumenty_d_id_not_null NOT NULL PRIMARY KEY,
  d_path text NOT NULL,
  d_name text NOT NULL,
  d_filename text NOT NULL,
  d_kategorie smallint NOT NULL,
  d_kdo bigint NOT NULL REFERENCES public.users (id)
    ON UPDATE RESTRICT
    ON DELETE RESTRICT,
  updated_at timestamp with time zone DEFAULT CURRENT_TIMESTAMP,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  created_at timestamp with time zone DEFAULT CURRENT_TIMESTAMP,
  d_timestamp timestamp with time zone GENERATED ALWAYS AS (updated_at) STORED
);

CREATE TYPE public.event_type AS ENUM ('camp', 'lesson', 'reservation', 'holiday', 'group');

CREATE TYPE public.event_search_condition AS (types public.event_type[], trainer_ids bigint[], location_ids bigint[], parent_id bigint, participant_ids bigint[], cohort_id bigint, couple_id bigint, only_mine boolean, relevant_only boolean, can_register boolean, with_competitions boolean, with_birthdays boolean);

CREATE TABLE public.event_saved_search (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  user_id bigint DEFAULT public.current_user_id() NOT NULL REFERENCES public.users (id)
    ON DELETE CASCADE,
  name text NOT NULL,
  condition public.event_search_condition NOT NULL,
  feed_key uuid DEFAULT gen_random_uuid() UNIQUE,
  cross_tenant boolean DEFAULT false NOT NULL
);

CREATE TABLE public.file (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  object_key text NOT NULL UNIQUE,
  name text NOT NULL,
  content_type text,
  byte_size bigint,
  uploaded_by bigint DEFAULT public.current_user_id() REFERENCES public.users (id)
    ON DELETE SET NULL,
  uploaded_at timestamp with time zone,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  display_name text,
  is_public boolean DEFAULT false NOT NULL,
  url text GENERATED ALWAYS AS ((('/f/'::text || id) || '/'::text) || name) STORED NOT NULL,
  UNIQUE (tenant_id, id)
);

CREATE TABLE public.announcement_attachment (
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL,
  announcement_id bigint NOT NULL,
  file_id bigint NOT NULL,
  inline boolean DEFAULT false NOT NULL,
  PRIMARY KEY (tenant_id, announcement_id, file_id),
  FOREIGN KEY(tenant_id, announcement_id)
    REFERENCES public.announcement (tenant_id, id)
    ON DELETE CASCADE,
  FOREIGN KEY(tenant_id, file_id)
    REFERENCES public.file (tenant_id, id)
    ON DELETE CASCADE
);

CREATE TABLE public.article_attachment (
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL,
  aktuality_id bigint NOT NULL,
  file_id bigint NOT NULL,
  inline boolean DEFAULT false NOT NULL,
  PRIMARY KEY (tenant_id, aktuality_id, file_id),
  FOREIGN KEY(tenant_id, aktuality_id)
    REFERENCES public.aktuality (tenant_id, id)
    ON DELETE CASCADE,
  FOREIGN KEY(tenant_id, file_id)
    REFERENCES public.file (tenant_id, id)
    ON DELETE CASCADE
);

CREATE TABLE public.cohort (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  cohort_group_id bigint,
  name text NOT NULL,
  description text DEFAULT ''::text NOT NULL,
  color_rgb text NOT NULL,
  location text DEFAULT ''::text NOT NULL,
  is_visible boolean DEFAULT true NOT NULL,
  ordering int DEFAULT 1 NOT NULL,
  external_ids text[],
  is_archived boolean DEFAULT false NOT NULL,
  image_id bigint,
  search_vector tsvector GENERATED ALWAYS AS (to_tsvector(CAST('simple' AS regconfig), app_private.normalize_name(name))) STORED,
  UNIQUE (tenant_id, id),
  FOREIGN KEY(tenant_id, cohort_group_id)
    REFERENCES public.cohort_group (tenant_id, id)
    ON UPDATE CASCADE
    ON DELETE SET NULL,
  FOREIGN KEY(tenant_id, image_id)
    REFERENCES public.file (tenant_id, id)
    ON DELETE SET NULL (image_id)
);

CREATE TYPE public.tenant_role AS ENUM ('member', 'trainer', 'administrator');

CREATE TABLE public.announcement_audience (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  announcement_id bigint NOT NULL REFERENCES public.announcement (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  cohort_id bigint REFERENCES public.cohort (id),
  audience_role public.tenant_role,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  CHECK ((cohort_id IS NULL) <> (audience_role IS NULL))
);

CREATE TABLE public.location (
  id bigint CONSTRAINT tenant_location_id_not_null NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  name text CONSTRAINT tenant_location_name_not_null NOT NULL,
  description text DEFAULT ''::text CONSTRAINT tenant_location_description_not_null NOT NULL,
  address public.address_domain,
  show_in_lists boolean DEFAULT false CONSTRAINT tenant_location_is_public_not_null NOT NULL,
  tenant_id bigint DEFAULT public.current_tenant_id() CONSTRAINT tenant_location_tenant_id_not_null NOT NULL REFERENCES public.tenant (id),
  created_at timestamp with time zone DEFAULT now() CONSTRAINT tenant_location_created_at_not_null NOT NULL,
  updated_at timestamp with time zone DEFAULT now() CONSTRAINT tenant_location_updated_at_not_null NOT NULL,
  cover_image_id bigint,
  is_public boolean GENERATED ALWAYS AS (show_in_lists) STORED,
  long_name text,
  latitude double precision,
  longitude double precision,
  ordering int DEFAULT 1 CONSTRAINT tenant_location_ordering_not_null NOT NULL,
  search_vector tsvector GENERATED ALWAYS AS (to_tsvector(CAST('simple' AS regconfig), app_private.normalize_name(public.immutable_concat_ws(' '::text, VARIADIC ARRAY[name, long_name])))) STORED,
  UNIQUE (tenant_id, id),
  FOREIGN KEY(tenant_id, cover_image_id)
    REFERENCES public.file (tenant_id, id)
    ON DELETE SET NULL (cover_image_id)
);

CREATE TYPE public.event_stats AS (total int, unknown int, attended int, not_excused int);

CREATE TYPE public.event_capacity_unit AS ENUM ('people', 'registrations');

CREATE TYPE public.series_info AS (id bigint, name text, "position" int, length int, since timestamp with time zone, until timestamp with time zone);

CREATE TABLE public.event (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  since timestamp with time zone NOT NULL,
  until timestamp with time zone NOT NULL,
  is_cancelled boolean DEFAULT false NOT NULL,
  range tstzrange GENERATED ALWAYS AS (tstzrange(since, until, '[)'::text)) STORED NOT NULL,
  name text,
  type public.event_type,
  location_text text,
  location_id bigint,
  is_visible boolean,
  is_public boolean,
  manager_person_ids bigint[] DEFAULT CAST('{}' AS bigint[]) NOT NULL,
  stats public.event_stats DEFAULT CAST(ROW(0, 0, 0, 0) AS public.event_stats) NOT NULL,
  parent_id bigint,
  capacity int,
  capacity_unit public.event_capacity_unit DEFAULT CAST('people' AS public.event_capacity_unit) NOT NULL,
  description text,
  summary text,
  is_locked boolean,
  enable_notes boolean,
  files_legacy text,
  series_id bigint,
  has_public_details boolean DEFAULT false NOT NULL,
  share_token text,
  cover_image_id bigint,
  series_info public.series_info,
  registration_period tstzrange DEFAULT CAST('(,)' AS tstzrange),
  search_vector tsvector GENERATED ALWAYS AS (to_tsvector(CAST('simple' AS regconfig), app_private.normalize_name(COALESCE(name, ''::text)))) STORED,
  CHECK (
    NOT (has_public_details)
      OR is_public IS TRUE
  ),
  CHECK (until > since),
  UNIQUE (tenant_id, id),
  FOREIGN KEY(tenant_id, cover_image_id)
    REFERENCES public.file (tenant_id, id)
    ON DELETE SET NULL (cover_image_id),
  FOREIGN KEY(tenant_id, location_id)
    REFERENCES public.location (tenant_id, id)
    ON UPDATE CASCADE
    ON DELETE SET NULL,
  FOREIGN KEY(tenant_id, parent_id)
    REFERENCES public.event (tenant_id, id)
    ON UPDATE CASCADE,
  FOREIGN KEY(tenant_id, series_id)
    REFERENCES public.event_series (tenant_id, id)
    ON UPDATE CASCADE
    ON DELETE SET NULL (series_id)
);

CREATE TABLE public.event_target_cohort (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  event_id bigint NOT NULL REFERENCES public.event (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  cohort_id bigint NOT NULL REFERENCES public.cohort (id)
    ON UPDATE CASCADE
    ON DELETE RESTRICT,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  UNIQUE (event_id, cohort_id)
);

CREATE TABLE public.location_image (
  tenant_id bigint DEFAULT public.current_tenant_id() CONSTRAINT tenant_location_image_tenant_id_not_null NOT NULL,
  location_id bigint CONSTRAINT tenant_location_image_location_id_not_null NOT NULL,
  file_id bigint CONSTRAINT tenant_location_image_file_id_not_null NOT NULL,
  PRIMARY KEY (tenant_id, location_id, file_id),
  FOREIGN KEY(tenant_id, file_id)
    REFERENCES public.file (tenant_id, id)
    ON DELETE CASCADE,
  FOREIGN KEY(tenant_id, location_id)
    REFERENCES public.location (tenant_id, id)
    ON DELETE CASCADE
);

CREATE TYPE public.gender_type AS ENUM ('man', 'woman', 'unspecified');

CREATE TYPE public.application_form_status AS ENUM ('new', 'sent', 'approved', 'rejected');

CREATE TABLE public.membership_application (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  first_name text NOT NULL,
  middle_name text,
  last_name text NOT NULL,
  gender public.gender_type NOT NULL,
  birth_date date,
  nationality text NOT NULL,
  tax_identification_number text,
  national_id_number text,
  csts_id int,
  wdsf_id int,
  prefix_title text DEFAULT ''::text NOT NULL,
  suffix_title text DEFAULT ''::text NOT NULL,
  bio text DEFAULT ''::text NOT NULL,
  email public.citext,
  phone text,
  created_by bigint NOT NULL REFERENCES public.users (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  status public.application_form_status DEFAULT CAST('sent' AS public.application_form_status) NOT NULL,
  note text DEFAULT ''::text NOT NULL,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL
);

CREATE TABLE public.otp_token (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  access_token uuid DEFAULT gen_random_uuid() NOT NULL UNIQUE,
  user_id bigint REFERENCES public.users (id)
    ON DELETE CASCADE,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  expires_at timestamp with time zone DEFAULT now() + '24:00:00'::interval NOT NULL,
  used_at timestamp with time zone,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  intent text DEFAULT 'password_reset'::text NOT NULL,
  event_id bigint REFERENCES public.event (id)
    ON DELETE CASCADE,
  CHECK (
    (intent = ANY (ARRAY['password_reset'::text, 'tenant_handoff'::text])
      AND event_id IS NULL)
      OR (intent = 'event_handoff'::text
      AND event_id IS NOT NULL)
  )
);

CREATE TABLE public.person (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  first_name text NOT NULL,
  last_name text NOT NULL,
  gender public.gender_type NOT NULL,
  birth_date date,
  nationality text NOT NULL,
  tax_identification_number text,
  national_id_number text,
  csts_id int,
  wdsf_id int,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  legacy_user_id bigint,
  prefix_title text DEFAULT ''::text NOT NULL,
  suffix_title text DEFAULT ''::text NOT NULL,
  bio text DEFAULT ''::text NOT NULL,
  email public.citext,
  phone text,
  name text GENERATED ALWAYS AS (public.immutable_concat_ws(' '::text, VARIADIC ARRAY[NULLIF (btrim(prefix_title), ''::text), NULLIF (btrim(first_name), ''::text), NULLIF (btrim(last_name), ''::text), CASE
    WHEN btrim(suffix_title) = ''::text THEN NULL::text
    ELSE ', '::text || btrim(suffix_title)
  END])) STORED NOT NULL,
  address public.address_domain,
  external_ids text[],
  note text DEFAULT ''::text NOT NULL,
  search_name text GENERATED ALWAYS AS (app_private.normalize_name(public.immutable_concat_ws(' '::text, VARIADIC ARRAY[first_name, last_name]))) STORED,
  instagram_username text,
  tiktok_username text,
  facebook_url text,
  website_url text,
  image_id bigint REFERENCES public.file (id)
    ON DELETE SET NULL,
  search_vector tsvector GENERATED ALWAYS AS (to_tsvector(CAST('simple' AS regconfig), app_private.normalize_name(public.immutable_concat_ws(' '::text, VARIADIC ARRAY[first_name, last_name])))) STORED
);

CREATE TYPE public.access_credential_kind AS ENUM ('MIFARE');

CREATE TYPE public.relationship_status AS ENUM ('pending', 'active', 'expired');

CREATE TABLE public.access_credential (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id),
  person_id bigint NOT NULL REFERENCES public.person (id),
  kind public.access_credential_kind DEFAULT CAST('MIFARE' AS public.access_credential_kind) NOT NULL,
  label text NOT NULL,
  code text NOT NULL,
  since timestamp with time zone DEFAULT now() NOT NULL,
  until timestamp with time zone,
  valid_range tstzrange GENERATED ALWAYS AS (tstzrange(since, until, '[)'::text)) STORED,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  created_by bigint DEFAULT public.current_user_id() REFERENCES public.users (id)
    ON DELETE SET NULL,
  status public.relationship_status DEFAULT CAST('active' AS public.relationship_status) NOT NULL,
  CHECK (
    code <> ''::text
      AND code = btrim(code)
  ),
  CHECK (
    label <> ''::text
      AND label = btrim(label)
  ),
  CHECK (until > since),
  EXCLUDE USING gist (tenant_id WITH =, kind WITH =, code WITH =, valid_range WITH &&)
);

CREATE TABLE public.access_event (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id),
  external_id text NOT NULL,
  device text NOT NULL,
  kind public.access_credential_kind NOT NULL,
  code text NOT NULL,
  person_id bigint REFERENCES public.person (id),
  occurred_at timestamp with time zone NOT NULL,
  received_at timestamp with time zone DEFAULT now() NOT NULL,
  allowed boolean NOT NULL,
  reason text DEFAULT ''::text NOT NULL,
  location_id bigint,
  CHECK (
    code <> ''::text
      AND code = btrim(code)
  ),
  CHECK (
    device <> ''::text
      AND device = btrim(device)
  ),
  CHECK (
    external_id <> ''::text
      AND external_id = btrim(external_id)
  ),
  UNIQUE (tenant_id, external_id),
  FOREIGN KEY(tenant_id, location_id)
    REFERENCES public.location (tenant_id, id)
);

CREATE TABLE public.account (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  person_id bigint REFERENCES public.person (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  opening_balance numeric(19, 4) DEFAULT 0.0 NOT NULL,
  currency public.citext DEFAULT CAST('CZK' AS public.citext) NOT NULL,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  UNIQUE (tenant_id, id),
  UNIQUE NULLS NOT DISTINCT (tenant_id, person_id, currency)
);

CREATE TABLE public.cohort_membership (
  cohort_id bigint NOT NULL,
  person_id bigint NOT NULL REFERENCES public.person (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  since timestamp with time zone DEFAULT now() NOT NULL,
  until timestamp with time zone,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  active_range tstzrange GENERATED ALWAYS AS (tstzrange(since, until, '[)'::text)) STORED NOT NULL,
  status public.relationship_status DEFAULT CAST('active' AS public.relationship_status) NOT NULL,
  CHECK (until > since),
  EXCLUDE USING gist (cohort_id WITH =, person_id WITH =, active_range WITH &&),
  FOREIGN KEY(tenant_id, cohort_id)
    REFERENCES public.cohort (tenant_id, id)
    ON UPDATE CASCADE
    ON DELETE CASCADE
);

CREATE TYPE public.price_type AS (amount numeric(19, 4), currency text);

CREATE DOMAIN public.price AS public.price_type CONSTRAINT price_check
  CHECK (
  value IS NULL
    OR ((value).currency IS NOT NULL
    AND (value).amount IS NOT NULL
    AND length((value).currency) = 3
    AND (value).currency = upper((value).currency))
);

CREATE TABLE public.cohort_subscription (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  cohort_id bigint NOT NULL,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  account_id bigint NOT NULL,
  price public.price NOT NULL,
  active boolean DEFAULT true NOT NULL,
  renews_on timestamp with time zone,
  "interval" interval DEFAULT '1 mon'::interval NOT NULL,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  amount numeric(19, 4) GENERATED ALWAYS AS ((price).amount) STORED,
  currency text GENERATED ALWAYS AS ((price).currency) STORED,
  FOREIGN KEY(tenant_id, account_id)
    REFERENCES public.account (tenant_id, id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  FOREIGN KEY(tenant_id, cohort_id)
    REFERENCES public.cohort (tenant_id, id)
    ON UPDATE CASCADE
    ON DELETE CASCADE
);

CREATE TABLE public.couple (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  man_id bigint NOT NULL REFERENCES public.person (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  woman_id bigint NOT NULL REFERENCES public.person (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  since timestamp with time zone DEFAULT now() NOT NULL,
  until timestamp with time zone,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  legacy_pary_id bigint,
  active_range tstzrange GENERATED ALWAYS AS (tstzrange(since, until, '[)'::text)) STORED NOT NULL,
  status public.relationship_status DEFAULT CAST('active' AS public.relationship_status) NOT NULL,
  image_id bigint REFERENCES public.file (id)
    ON DELETE SET NULL,
  name text NOT NULL,
  short_name text NOT NULL,
  search_vector tsvector GENERATED ALWAYS AS (to_tsvector(CAST('simple' AS regconfig), app_private.normalize_name(name))) STORED,
  CHECK (until > since),
  EXCLUDE USING gist (man_id WITH =, woman_id WITH =, active_range WITH &&)
);

CREATE TYPE public.attendance_type AS ENUM ('unknown', 'attended', 'not-excused');

CREATE TYPE public.event_registration_status AS ENUM ('active', 'cancelled');

CREATE TYPE public.event_registration_source AS ENUM ('self', 'manager', 'cohort');

CREATE TABLE public.event_registration (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  event_id bigint NOT NULL REFERENCES public.event (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  parent_registration_id bigint REFERENCES public.event_registration (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  couple_id bigint REFERENCES public.couple (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  person_id bigint REFERENCES public.person (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  target_cohort_id bigint REFERENCES public.cohort (id)
    ON UPDATE CASCADE
    ON DELETE RESTRICT,
  status public.attendance_type,
  note text,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  attendance_created_at timestamp with time zone,
  attendance_updated_at timestamp with time zone,
  attendance_note text,
  registration_status public.event_registration_status DEFAULT CAST('active' AS public.event_registration_status) NOT NULL,
  source public.event_registration_source,
  created_by bigint DEFAULT public.current_user_id() REFERENCES public.users (id)
    ON DELETE SET NULL,
  CHECK (
    person_id IS NULL
      OR (status IS NOT NULL
      AND attendance_created_at IS NOT NULL
      AND attendance_updated_at IS NOT NULL)
  ),
  CHECK (
    CASE
      WHEN parent_registration_id IS NULL THEN (couple_id IS NOT NULL
        AND person_id IS NULL)
        OR (couple_id IS NULL
        AND person_id IS NOT NULL)
      ELSE person_id IS NOT NULL
        AND couple_id IS NULL
    END
  )
);

CREATE TABLE public.event_trainer (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  event_id bigint NOT NULL,
  person_id bigint NOT NULL REFERENCES public.person (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  lessons_offered int DEFAULT 0,
  UNIQUE (event_id, person_id),
  FOREIGN KEY(tenant_id, event_id)
    REFERENCES public.event (tenant_id, id)
    ON UPDATE CASCADE
    ON DELETE CASCADE
);

CREATE TABLE public.event_lesson_request (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  trainer_id bigint NOT NULL REFERENCES public.event_trainer (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  registration_id bigint NOT NULL REFERENCES public.event_registration (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  lesson_count int NOT NULL,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  CHECK (lesson_count > 0),
  UNIQUE (registration_id, trainer_id)
);

CREATE TYPE public.payment_status AS ENUM ('tentative', 'unpaid', 'paid');

CREATE TYPE public.payment_kind AS ENUM ('event', 'cohort-subscription', 'other');

CREATE TABLE public.payment (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  accounting_period_id bigint NOT NULL REFERENCES public.accounting_period (id),
  cohort_subscription_id bigint REFERENCES public.cohort_subscription (id)
    ON UPDATE CASCADE
    ON DELETE SET NULL,
  event_id bigint REFERENCES public.event (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  status public.payment_status NOT NULL,
  variable_symbol text,
  specific_symbol text,
  is_auto_credit_allowed boolean DEFAULT true NOT NULL,
  due_at timestamp with time zone,
  paid_at timestamp with time zone,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  kind public.payment_kind GENERATED ALWAYS AS (CASE
    WHEN event_id IS NOT NULL THEN CAST('event' AS public.payment_kind)
    WHEN cohort_subscription_id IS NOT NULL THEN CAST('cohort-subscription' AS public.payment_kind)
    ELSE CAST('other' AS public.payment_kind)
  END) STORED,
  UNIQUE (tenant_id, id),
  FOREIGN KEY(tenant_id, accounting_period_id)
    REFERENCES public.accounting_period (tenant_id, id)
    ON UPDATE CASCADE
    ON DELETE RESTRICT
);

CREATE TABLE public.payment_debtor (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  payment_id bigint NOT NULL REFERENCES public.payment (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  person_id bigint NOT NULL REFERENCES public.person (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE
);

CREATE TABLE public.payment_recipient (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  payment_id bigint NOT NULL REFERENCES public.payment (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  account_id bigint NOT NULL REFERENCES public.account (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  amount numeric(19, 4) NOT NULL
);

CREATE TABLE public.person_invitation (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  access_token uuid DEFAULT gen_random_uuid() NOT NULL UNIQUE,
  person_id bigint REFERENCES public.person (id)
    ON DELETE CASCADE,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  used_at timestamp with time zone,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  email public.citext NOT NULL,
  event_id bigint REFERENCES public.event (id)
    ON DELETE SET NULL,
  last_sent_at timestamp with time zone
);

CREATE TABLE public.scoreboard_manual_adjustment (
  id bigint NOT NULL PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id),
  person_id bigint NOT NULL REFERENCES public.person (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  cohort_id bigint REFERENCES public.cohort (id),
  points int NOT NULL,
  reason text,
  awarded_at date DEFAULT CURRENT_DATE NOT NULL,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL
);

CREATE TYPE public.security_event_kind AS ENUM ('login_succeeded', 'login_failed', 'registration', 'impersonation', 'password_reset_requested', 'password_changed', 'invitation_accepted', 'person_linked', 'person_unlinked', 'membership_granted', 'membership_revoked', 'trainer_granted', 'trainer_revoked', 'administrator_granted', 'administrator_revoked', 'access_credential_issued', 'access_credential_ended');

CREATE TYPE public.security_event_method AS ENUM ('password', 'otp', 'manual', 'scheduled');

CREATE TABLE public.security_event (
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  user_id bigint REFERENCES public.users (id)
    ON DELETE SET NULL,
  person_id bigint REFERENCES public.person (id)
    ON DELETE SET NULL,
  actor_user_id bigint DEFAULT public.current_user_id() REFERENCES public.users (id)
    ON DELETE SET NULL,
  kind public.security_event_kind NOT NULL,
  method public.security_event_method NOT NULL,
  occurred_at timestamp with time zone DEFAULT now() NOT NULL,
  effective_at timestamp with time zone DEFAULT now() NOT NULL
);

CREATE TABLE public.tenant_administrator (
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  person_id bigint NOT NULL REFERENCES public.person (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  since timestamp with time zone DEFAULT now() NOT NULL,
  until timestamp with time zone,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  is_visible boolean DEFAULT true NOT NULL,
  description text DEFAULT ''::text NOT NULL,
  active_range tstzrange GENERATED ALWAYS AS (tstzrange(since, until, '[)'::text)) STORED NOT NULL,
  status public.relationship_status DEFAULT CAST('active' AS public.relationship_status) NOT NULL,
  CHECK (until > since),
  EXCLUDE USING gist (tenant_id WITH =, person_id WITH =, active_range WITH &&)
);

CREATE TABLE public.tenant_membership (
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  person_id bigint NOT NULL REFERENCES public.person (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  since timestamp with time zone DEFAULT now() NOT NULL,
  until timestamp with time zone,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  active_range tstzrange GENERATED ALWAYS AS (tstzrange(since, until, '[)'::text)) STORED NOT NULL,
  status public.relationship_status DEFAULT CAST('active' AS public.relationship_status) NOT NULL,
  CHECK (until > since),
  EXCLUDE USING gist (tenant_id WITH =, person_id WITH =, active_range WITH &&)
);

CREATE TABLE public.tenant_trainer (
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  person_id bigint NOT NULL REFERENCES public.person (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  since timestamp with time zone DEFAULT now() NOT NULL,
  until timestamp with time zone,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  is_visible boolean DEFAULT true NOT NULL,
  description text DEFAULT ''::text NOT NULL,
  active_range tstzrange GENERATED ALWAYS AS (tstzrange(since, until, '[)'::text)) STORED NOT NULL,
  member_price_45min public.price DEFAULT CAST(NULL AS public.price_type),
  member_payout_45min public.price DEFAULT CAST(NULL AS public.price_type),
  guest_price_45min public.price DEFAULT CAST(NULL AS public.price_type),
  guest_payout_45min public.price DEFAULT CAST(NULL AS public.price_type),
  create_payout_payments boolean DEFAULT true NOT NULL,
  status public.relationship_status DEFAULT CAST('active' AS public.relationship_status) NOT NULL,
  member_price_45min_amount numeric(19, 4) GENERATED ALWAYS AS ((member_price_45min).amount) STORED,
  member_payout_45min_amount numeric(19, 4) GENERATED ALWAYS AS ((member_payout_45min).amount) STORED,
  guest_price_45min_amount numeric(19, 4) GENERATED ALWAYS AS ((guest_price_45min).amount) STORED,
  guest_payout_45min_amount numeric(19, 4) GENERATED ALWAYS AS ((guest_payout_45min).amount) STORED,
  currency text GENERATED ALWAYS AS ((member_price_45min).currency) STORED,
  is_external boolean DEFAULT false NOT NULL,
  CHECK (until > since),
  EXCLUDE USING gist (tenant_id WITH =, person_id WITH =, active_range WITH &&)
);

CREATE TYPE public.transaction_source AS ENUM ('auto-bank', 'auto-credit', 'manual-bank', 'manual-credit', 'manual-cash');

CREATE TABLE public.transaction (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  accounting_period_id bigint NOT NULL,
  payment_id bigint,
  source public.transaction_source NOT NULL,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  description text,
  effective_date timestamp with time zone NOT NULL,
  UNIQUE (tenant_id, id),
  FOREIGN KEY(tenant_id, accounting_period_id)
    REFERENCES public.accounting_period (tenant_id, id)
    ON UPDATE CASCADE
    ON DELETE RESTRICT,
  FOREIGN KEY(tenant_id, payment_id)
    REFERENCES public.payment (tenant_id, id)
    ON UPDATE CASCADE
    ON DELETE CASCADE
);

CREATE TABLE public.posting (
  id bigint NOT NULL GENERATED BY DEFAULT AS IDENTITY PRIMARY KEY,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  transaction_id bigint NOT NULL,
  account_id bigint NOT NULL,
  original_account_id bigint REFERENCES public.account (id),
  amount numeric(19, 4) NOT NULL,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  FOREIGN KEY(tenant_id, account_id)
    REFERENCES public.account (tenant_id, id)
    ON UPDATE CASCADE
    ON DELETE RESTRICT,
  FOREIGN KEY(tenant_id, transaction_id)
    REFERENCES public.transaction (tenant_id, id)
    ON UPDATE CASCADE
    ON DELETE CASCADE
);

CREATE TABLE public.user_proxy (
  user_id bigint NOT NULL REFERENCES public.users (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  person_id bigint NOT NULL REFERENCES public.person (id)
    ON UPDATE CASCADE
    ON DELETE CASCADE,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  updated_at timestamp with time zone DEFAULT now() NOT NULL,
  id bigint NOT NULL GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  since timestamp with time zone DEFAULT now(),
  until timestamp with time zone,
  active_range tstzrange GENERATED ALWAYS AS (tstzrange(since, until, '[)'::text)) STORED NOT NULL,
  status public.relationship_status DEFAULT CAST('active' AS public.relationship_status) NOT NULL,
  CHECK (until > since),
  EXCLUDE USING gist (user_id WITH =, person_id WITH =, active_range WITH &&)
);

CREATE TABLE app_private.platby_category (
  pc_id bigint NOT NULL PRIMARY KEY,
  pc_name text NOT NULL,
  pc_symbol bigint NOT NULL,
  pc_amount numeric(10, 2) NOT NULL,
  pc_date_due date NOT NULL,
  pc_valid_from date NOT NULL,
  pc_valid_to date NOT NULL,
  pc_use_base boolean DEFAULT false NOT NULL,
  pc_use_prefix boolean DEFAULT false NOT NULL,
  pc_archive boolean DEFAULT false NOT NULL,
  pc_visible boolean DEFAULT true NOT NULL,
  id bigint GENERATED ALWAYS AS (pc_id) STORED NOT NULL UNIQUE,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE
);

CREATE TABLE app_private.platby_group (
  pg_id bigint NOT NULL PRIMARY KEY,
  pg_type numeric DEFAULT '1'::numeric NOT NULL,
  pg_name text NOT NULL,
  pg_description text NOT NULL,
  pg_base bigint DEFAULT CAST('0' AS bigint) NOT NULL,
  id bigint GENERATED ALWAYS AS (pg_id) STORED NOT NULL UNIQUE,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE
);

CREATE TABLE app_private.platby_category_group (
  pcg_id bigint NOT NULL PRIMARY KEY,
  pcg_id_group bigint NOT NULL REFERENCES app_private.platby_group (pg_id)
    ON UPDATE RESTRICT
    ON DELETE RESTRICT,
  pcg_id_category bigint NOT NULL REFERENCES app_private.platby_category (pc_id)
    ON UPDATE RESTRICT
    ON DELETE RESTRICT,
  id bigint GENERATED ALWAYS AS (pcg_id) STORED NOT NULL UNIQUE,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE
);

CREATE TABLE app_private.platby_group_skupina (
  pgs_id bigint NOT NULL PRIMARY KEY,
  pgs_id_skupina bigint NOT NULL REFERENCES public.cohort (id),
  pgs_id_group bigint NOT NULL REFERENCES app_private.platby_group (pg_id)
    ON UPDATE RESTRICT
    ON DELETE RESTRICT,
  id bigint GENERATED ALWAYS AS (pgs_id) STORED NOT NULL UNIQUE,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE
);

CREATE TABLE app_private.platby_raw (
  pr_id bigint NOT NULL PRIMARY KEY,
  pr_raw bytea NOT NULL,
  pr_hash text NOT NULL,
  pr_sorted boolean DEFAULT true NOT NULL,
  pr_discarded boolean DEFAULT true NOT NULL,
  id bigint GENERATED ALWAYS AS (pr_id) STORED NOT NULL UNIQUE,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE
);

CREATE TABLE app_private.platby_item (
  pi_id bigint NOT NULL PRIMARY KEY,
  pi_id_user bigint REFERENCES public.users (id)
    ON UPDATE RESTRICT
    ON DELETE RESTRICT,
  pi_id_category bigint NOT NULL REFERENCES app_private.platby_category (pc_id)
    ON UPDATE RESTRICT
    ON DELETE RESTRICT,
  pi_id_raw bigint REFERENCES app_private.platby_raw (pr_id)
    ON UPDATE RESTRICT
    ON DELETE RESTRICT,
  pi_amount numeric(10, 2) NOT NULL,
  pi_date date NOT NULL,
  pi_prefix int DEFAULT 2000 NOT NULL,
  id bigint GENERATED ALWAYS AS (pi_id) STORED NOT NULL UNIQUE,
  tenant_id bigint DEFAULT public.current_tenant_id() NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  status public.payment_status DEFAULT CAST('paid' AS public.payment_status) NOT NULL
);

CREATE TABLE app_private.system_admin_user (
  user_id bigint NOT NULL PRIMARY KEY REFERENCES public.users (id)
    ON DELETE CASCADE,
  created_at timestamp with time zone DEFAULT now() NOT NULL,
  created_by bigint DEFAULT public.current_user_id() NOT NULL
);

CREATE TABLE app_private.tenant_relation (
  tenant_id bigint NOT NULL REFERENCES public.tenant (id)
    ON DELETE CASCADE,
  person_id bigint NOT NULL REFERENCES public.person (id)
    ON DELETE CASCADE,
  current_roles public.tenant_role[] DEFAULT CAST('{}' AS public.tenant_role[]) NOT NULL,
  expired_roles public.tenant_role[] DEFAULT CAST('{}' AS public.tenant_role[]) NOT NULL,
  pending_roles public.tenant_role[] DEFAULT CAST('{}' AS public.tenant_role[]) NOT NULL,
  current_cohort_ids bigint[] DEFAULT CAST('{}' AS bigint[]) NOT NULL,
  expired_cohort_ids bigint[] DEFAULT CAST('{}' AS bigint[]) NOT NULL,
  has_event_participation boolean DEFAULT false NOT NULL,
  has_roles boolean GENERATED ALWAYS AS (current_roles <> CAST('{}' AS public.tenant_role[])
    OR expired_roles <> CAST('{}' AS public.tenant_role[])
    OR pending_roles <> CAST('{}' AS public.tenant_role[])) STORED,
  is_current boolean GENERATED ALWAYS AS (current_roles <> CAST('{}' AS public.tenant_role[])) STORED,
  is_former boolean GENERATED ALWAYS AS (current_roles = CAST('{}' AS public.tenant_role[])
    AND expired_roles <> CAST('{}' AS public.tenant_role[])) STORED,
  PRIMARY KEY (tenant_id, person_id)
);

CREATE TABLE crawler.incremental_ranges (
  federation text NOT NULL,
  kind text NOT NULL,
  last_known int DEFAULT 0 NOT NULL,
  last_checked int DEFAULT 0 NOT NULL,
  PRIMARY KEY (federation, kind)
);

CREATE TABLE crawler.json_response_cache (
  content_hash text GENERATED ALWAYS AS (encode(public.digest(content::text, 'sha256'::text), 'hex'::text)) STORED NOT NULL PRIMARY KEY,
  content jsonb NOT NULL
);

CREATE TABLE crawler.rate_limit_rule (
  host text NOT NULL PRIMARY KEY,
  max_requests int NOT NULL,
  per_interval interval NOT NULL,
  spacing interval GENERATED ALWAYS AS ((per_interval / CAST(max_requests AS double precision)) + '00:00:00.02'::interval) STORED NOT NULL,
  next_available_at timestamp with time zone DEFAULT CAST('1970-01-01 00:00:00+00' AS timestamp with time zone) NOT NULL,
  CHECK (max_requests > 0),
  CHECK (per_interval > '00:00:00'::interval)
);

CREATE TABLE crawler.refetch_policy (
  federation text NOT NULL,
  kind text NOT NULL,
  reference_offset interval,
  fetch_interval interval NOT NULL,
  CHECK (fetch_interval > '00:00:00'::interval),
  UNIQUE NULLS NOT DISTINCT (federation, kind, reference_offset)
);

CREATE TYPE crawler.fetch_status AS ENUM ('pending', 'ok', 'gone', 'error', 'transient');

CREATE TYPE crawler.process_status AS ENUM ('pending', 'ok', 'error');

CREATE TABLE crawler.frontier (
  id bigint NOT NULL PRIMARY KEY,
  federation text NOT NULL,
  kind text NOT NULL,
  key text NOT NULL,
  discovered_at timestamp with time zone DEFAULT now() NOT NULL,
  last_fetched_at timestamp with time zone,
  fetch_status crawler.fetch_status DEFAULT CAST('pending' AS crawler.fetch_status) NOT NULL,
  process_status crawler.process_status DEFAULT CAST('pending' AS crawler.process_status) NOT NULL,
  error_count int DEFAULT 0 NOT NULL,
  next_fetch_at timestamp with time zone DEFAULT now() NOT NULL,
  meta jsonb DEFAULT '{}'::jsonb NOT NULL,
  last_process_error text,
  last_process_error_at timestamp with time zone,
  last_response_id bigint REFERENCES crawler.json_response (id)
    ON DELETE SET NULL,
  last_successful_response_id bigint REFERENCES crawler.json_response (id)
    ON DELETE SET NULL,
  reference_date date,
  UNIQUE (federation, kind, key)
);

CREATE TABLE crawler.json_response (
  id bigint NOT NULL PRIMARY KEY,
  frontier_id bigint NOT NULL REFERENCES crawler.frontier (id)
    ON DELETE CASCADE,
  url text NOT NULL,
  fetched_at timestamp with time zone DEFAULT now() NOT NULL,
  http_status int,
  error text,
  content_hash text REFERENCES crawler.json_response_cache (content_hash),
  sys_period tstzrange,
  last_observed_at timestamp with time zone,
  observation_count bigint DEFAULT 1 NOT NULL,
  CHECK (
    (sys_period IS NULL
      AND last_observed_at IS NULL)
      OR (sys_period IS NOT NULL
      AND last_observed_at IS NOT NULL
      AND NOT (isempty(sys_period))
      AND NOT (lower_inf(sys_period))
      AND lower_inc(sys_period)
      AND NOT (upper_inc(sys_period))
      AND lower(sys_period) = fetched_at
      AND sys_period @> last_observed_at)
  ),
  CHECK (observation_count > 0)
);

CREATE TYPE federated.federation_event_year AS (year int, event_count int, mapped_event_count int);

CREATE TYPE federated.federation_event_facets AS (years federated.federation_event_year[]);

CREATE TYPE public.announcement_audience_type_input AS (id bigint, cohort_id bigint, audience_role public.tenant_role);

CREATE TYPE public.announcement_type_input AS (id bigint, title text, body text, is_sticky boolean, scheduled_since timestamp with time zone, scheduled_until timestamp with time zone, status public.announcement_status);

CREATE TYPE public.article_type_input AS (id bigint, title text, preview text, body text, title_photo_url text, is_visible boolean, published_at timestamp with time zone);

CREATE TYPE public.competition_participation_record AS (person_id bigint, person_name text, federation text, federated_person_id text, competitor_id text, competitor_name text, competitor_type federated.competitor_type, event_id bigint, event_name text, event_location text, competition_id bigint, competition_date date, check_in_end time, category federated.category, dances text[], participants int, ranking int, ranking_to int, point_gain numeric(10, 3), is_final boolean, has_result boolean, competition_type federated.competition_type, event_external_id text, competition_external_id text, final_gain numeric(10, 3));

CREATE TYPE public.event_conflict AS (person_id bigint, person_name text, first_event_id bigint, first_event_name text, first_since timestamp with time zone, first_until timestamp with time zone, second_event_id bigint, second_event_name text, second_since timestamp with time zone, second_until timestamp with time zone, overlap_range tstzrange);

CREATE TYPE public.event_details_input AS (parent_id bigint, name text, type public.event_type, location_id bigint, location_text text, capacity int, capacity_unit public.event_capacity_unit, is_visible boolean, is_public boolean, has_public_details boolean, enable_notes boolean, registration_period tstzrange);

CREATE TYPE public.event_registration_input AS (person_id bigint, couple_id bigint, target_cohort_id bigint, is_cancelled boolean);

CREATE TYPE public.event_input AS (id bigint, since timestamp with time zone, until timestamp with time zone, is_cancelled boolean, registrations public.event_registration_input[]);

CREATE TYPE public.event_registration_info AS (registrations int, people int, remaining_capacity int, my boolean, can_register boolean, registration_open boolean);

CREATE TYPE public.event_registration_person_input AS (first_name text, last_name text, gender public.gender_type, nationality text, email text, phone text, birth_date date, csts_id int, wdsf_id int);

CREATE TYPE public.event_series_input AS (id bigint, name text);

CREATE TYPE public.event_trainer_input AS (person_id bigint, lessons_offered int);

CREATE TYPE public.global_search_result AS (person public.person, couple public.couple, cohort public.cohort, location public.location, event public.event, score real, "position" int);

CREATE TYPE public.jwt_token AS (exp int, user_id bigint, tenant_id bigint, email text, my_person_ids bigint[], my_tenant_ids bigint[], my_cohort_ids bigint[], my_couple_ids bigint[], is_system_admin boolean, member_tenant_ids bigint[], trainer_tenant_ids bigint[], admin_tenant_ids bigint[]);

CREATE TYPE public.location_details_input AS (id bigint, name text, long_name text, description text, address public.address_domain, show_in_lists boolean, ordering int, latitude double precision, longitude double precision);

CREATE TYPE public.login_result AS (usr public.users, jwt public.jwt_token);

CREATE TYPE public.payment_group_item AS (person_id bigint, due_at timestamp with time zone, amount numeric);

CREATE TYPE public.person_federation_candidates_record AS (id int, name text, age_group text, similarity real, birth_year int, csts_id int, wdsf_id int, is_strong_match boolean);

CREATE TYPE public.scoreboard_record AS (person_id bigint, cohort_id bigint, lesson_total_score bigint, group_total_score bigint, event_total_score bigint, manual_total_score bigint, total_score bigint, ranking bigint);

CREATE TYPE public.trainer_group_attendance_completion AS (person_id bigint, total_events int, filled_events int, partially_filled_events int, unfilled_events int, filled_ratio double precision, total_attendances int, pending_attendances int);

CREATE FUNCTION app_private.normalize_name(
  text
) RETURNS text;

CREATE FUNCTION public.current_tenant_id() RETURNS bigint;

CREATE FUNCTION public.immutable_concat_ws(
  text,
  VARIADIC text[]
) RETURNS text;

CREATE FUNCTION app_private.accessible_event_ids(
  title_query tsquery DEFAULT CAST(NULL AS tsquery),
  event_ids bigint[] DEFAULT CAST(NULL AS bigint[])
) RETURNS SETOF bigint;

CREATE FUNCTION app_private.announcement_status_next(
  ts timestamp with time zone,
  scheduled_since timestamp with time zone,
  scheduled_until timestamp with time zone,
  current_status public.announcement_status
) RETURNS public.announcement_status;

CREATE FUNCTION app_private.can_edit_person(
  p_person_id bigint
) RETURNS boolean;

CREATE FUNCTION app_private.can_trainer_edit_event(
  p_event_id bigint
) RETURNS boolean;

CREATE FUNCTION app_private.cohort_has_accessible_event(
  p_cohort_id bigint
) RETURNS boolean;

CREATE FUNCTION app_private.competitor_category_candidates(
  age_groups text[] DEFAULT CAST(NULL AS text[]),
  classes text[] DEFAULT CAST(NULL AS text[]),
  disciplines text[] DEFAULT CAST(NULL AS text[])
) RETURNS TABLE (
  competitor_id text,
  age_group_code text,
  class text,
  discipline text,
  age_matches boolean,
  class_matches boolean,
  discipline_matches boolean
);

CREATE FUNCTION app_private.create_jwt_token(
  u public.users
) RETURNS public.jwt_token;

CREATE FUNCTION app_private.create_latest_lesson_payments() RETURNS SETOF public.payment;

CREATE FUNCTION app_private.cron_update_memberships() RETURNS void;

CREATE FUNCTION app_private.current_shared_event_ids() RETURNS bigint[];

CREATE FUNCTION app_private.drop_policies(
  tbl text
) RETURNS void;

CREATE FUNCTION app_private.ensure_couple_person_registrations(
  p_registration_id bigint
) RETURNS void;

CREATE FUNCTION app_private.event_manager_person_ids(
  p_event_id bigint
) RETURNS bigint[];

CREATE FUNCTION app_private.event_share_claims(
  p_tenant_id bigint,
  p_share text
) RETURNS TABLE (
  instance_ids bigint[]
);

CREATE FUNCTION app_private.is_system_admin(
  bigint
) RETURNS boolean;

CREATE FUNCTION app_private.payment_search_ids(
  search text
) RETURNS SETOF bigint;

CREATE FUNCTION app_private.person_membership_candidates(
  membership_state text
) RETURNS TABLE (
  person_id bigint,
  in_state boolean,
  cohort_ids bigint[],
  is_trainer boolean,
  is_admin boolean
);

CREATE FUNCTION app_private.queue_announcement_notifications(
  in_announcement_id bigint
) RETURNS void;

CREATE FUNCTION app_private.rebuild_tenant_relation(
  target_tenant_id bigint,
  target_person_id bigint
) RETURNS void;

CREATE FUNCTION app_private.reconcile_event_cohort_registrations(
  p_event_ids bigint[],
  p_person_ids bigint[] DEFAULT CAST(NULL AS bigint[])
) RETURNS void;

CREATE FUNCTION app_private.refresh_competition_round_results(
  p_competition_id bigint
) RETURNS void;

CREATE FUNCTION app_private.refresh_competitor_activity(
  competitor_ids text[]
) RETURNS void;

CREATE FUNCTION app_private.refresh_event_manager_person_ids(
  p_event_id bigint
) RETURNS void;

CREATE FUNCTION app_private.refresh_event_series_info(
  p_series_ids bigint[]
) RETURNS void;

CREATE FUNCTION app_private.refresh_event_stats(
  p_event_id bigint
) RETURNS void;

CREATE FUNCTION app_private.refresh_wdsf_round_dances(
  p_competition_id bigint
) RETURNS int;

CREATE FUNCTION app_private.relationship_status_next(
  ts timestamp with time zone,
  range tstzrange,
  current public.relationship_status
) RETURNS public.relationship_status;

CREATE FUNCTION app_private.resolve_due_payments() RETURNS SETOF public.payment;

CREATE FUNCTION public.current_user_id() RETURNS bigint;

CREATE FUNCTION app_private.set_lesson_request(
  registration public.event_registration,
  trainer_id bigint,
  lesson_count int
) RETURNS public.event_lesson_request;

CREATE FUNCTION app_private.set_login_claims(
  jwt public.jwt_token
) RETURNS void;

CREATE FUNCTION app_private.tg__timestamps() RETURNS trigger;

CREATE FUNCTION app_private.tg_account_balances__update() RETURNS trigger;

CREATE FUNCTION app_private.tg_aktuality__author() RETURNS trigger;

CREATE FUNCTION app_private.tg_aktuality__sync_attachments() RETURNS trigger;

CREATE FUNCTION app_private.tg_announcement__after_write() RETURNS trigger;

CREATE FUNCTION app_private.tg_announcement__author() RETURNS trigger;

CREATE FUNCTION app_private.tg_announcement__status() RETURNS trigger;

CREATE FUNCTION app_private.tg_announcement__sync_attachments() RETURNS trigger;

CREATE FUNCTION app_private.tg_announcement_audience__after_write() RETURNS trigger;

CREATE FUNCTION app_private.tg_cohort_membership__refresh() RETURNS trigger;

CREATE FUNCTION app_private.tg_competition_dates__refresh_competitor_activity() RETURNS trigger;

CREATE FUNCTION app_private.tg_competitor_activity__refresh() RETURNS trigger;

CREATE FUNCTION app_private.tg_couple__names() RETURNS trigger;

CREATE FUNCTION app_private.tg_event__delete_payment_on_cancellation() RETURNS trigger;

CREATE FUNCTION app_private.tg_event__refresh_manager_person_ids() RETURNS trigger;

CREATE FUNCTION app_private.tg_event__refresh_series_info() RETURNS trigger;

CREATE FUNCTION app_private.tg_event__validate_parent() RETURNS trigger;

CREATE FUNCTION app_private.tg_event_people__refresh() RETURNS trigger;

CREATE FUNCTION app_private.tg_event_registration__attendance_timestamps() RETURNS trigger;

CREATE FUNCTION app_private.tg_event_registration__refresh_stats_stmt() RETURNS trigger;

CREATE FUNCTION app_private.tg_event_registration__sync_lesson_payment() RETURNS trigger;

CREATE FUNCTION app_private.tg_event_series__refresh_info() RETURNS trigger;

CREATE FUNCTION app_private.tg_event_trainer__refresh_manager_person_ids() RETURNS trigger;

CREATE FUNCTION app_private.tg_file__delete() RETURNS trigger;

CREATE FUNCTION app_private.tg_payment__fill_accounting_period() RETURNS trigger;

CREATE FUNCTION app_private.tg_person__couple_names() RETURNS trigger;

CREATE FUNCTION app_private.tg_person_invitation__send() RETURNS trigger;

CREATE FUNCTION app_private.tg_relationship__status() RETURNS trigger;

CREATE FUNCTION app_private.tg_resolve_age_group() RETURNS trigger;

CREATE FUNCTION app_private.tg_security_event__credential() RETURNS trigger;

CREATE FUNCTION app_private.tg_security_event__password() RETURNS trigger;

CREATE FUNCTION app_private.tg_security_event__range() RETURNS trigger;

CREATE FUNCTION app_private.tg_security_event__user_proxy() RETURNS trigger;

CREATE FUNCTION app_private.tg_tenant_relation__refresh() RETURNS trigger;

CREATE FUNCTION app_private.tg_transaction__effective_date() RETURNS trigger;

CREATE FUNCTION app_private.tg_users__encrypt_password() RETURNS trigger;

CREATE FUNCTION app_private.tg_users__trim_login() RETURNS trigger;

CREATE FUNCTION app_private.transaction_search_ids(
  search text
) RETURNS SETOF bigint;

CREATE FUNCTION app_private.tstzrange_overlaps_internal(
  tstzrange,
  anyrange
) RETURNS boolean;

CREATE FUNCTION app_private.tstzrange_overlaps(
  tstzrange,
  tstzrange
) RETURNS boolean;

CREATE FUNCTION app_private.visible_announcement_ids() RETURNS SETOF bigint;

CREATE FUNCTION app_private.visible_file_ids() RETURNS SETOF bigint;

CREATE FUNCTION app_private.visible_payment_ids() RETURNS SETOF bigint;

CREATE FUNCTION app_private.visible_person_ids(
  include_partners boolean DEFAULT false
) RETURNS SETOF bigint;

CREATE FUNCTION app_private.visible_user_proxy_ids() RETURNS SETOF bigint;

CREATE FUNCTION crawler.next_fetch_at(
  p_federation text,
  p_kind text,
  p_reference_date date,
  p_fetched_at timestamp with time zone
) RETURNS timestamp with time zone;

CREATE FUNCTION crawler.recalculate_fetch_times(
  p_federation text,
  p_kind text
) RETURNS int;

CREATE FUNCTION crawler.reserve_request(
  in_host text,
  OUT granted boolean,
  OUT allowed_at timestamp with time zone
) RETURNS record;

CREATE FUNCTION crawler.store_response(
  p_frontier_id bigint,
  p_url text,
  p_http_status int,
  p_error text,
  p_content jsonb,
  p_fetch_status crawler.fetch_status
) RETURNS bigint;

CREATE FUNCTION crawler.tg_frontier_reference_date() RETURNS trigger;

CREATE FUNCTION federated.class_rank(
  class text
) RETURNS int;

CREATE FUNCTION federated.federation_competitor_facets(
  federation federated.federation,
  search text DEFAULT NULL::text,
  competitor_types federated.competitor_type[] DEFAULT CAST(NULL AS federated.competitor_type[]),
  age_groups text[] DEFAULT CAST(NULL AS text[]),
  classes text[] DEFAULT CAST(NULL AS text[]),
  disciplines text[] DEFAULT CAST(NULL AS text[]),
  competed_since date DEFAULT NULL::date
) RETURNS TABLE (
  facet text,
  value text,
  count int
);

CREATE FUNCTION federated.federation_event_facets(
  federation federated.federation,
  include_cancelled boolean DEFAULT true
) RETURNS federated.federation_event_facets;

CREATE FUNCTION federated.federation_people_facets(
  federation federated.federation,
  search text DEFAULT NULL::text,
  age_groups text[] DEFAULT CAST(NULL AS text[]),
  genders text[] DEFAULT CAST(NULL AS text[]),
  nationalities text[] DEFAULT CAST(NULL AS text[])
) RETURNS TABLE (
  facet text,
  value text,
  count int
);

CREATE FUNCTION federated.resolve_age_group(
  source_name text
) RETURNS text;

CREATE FUNCTION public.access_credential_last_used(
  c public.access_credential
) RETURNS timestamp with time zone;

CREATE FUNCTION public.announcement_author_name(
  a public.announcement
) RETURNS text;

CREATE FUNCTION public.archive_cohort(
  cohort_id bigint
) RETURNS public.cohort;

CREATE FUNCTION public.change_password(
  new_pass text
) RETURNS void;

CREATE FUNCTION public.competition_suggestions(
  event_ids bigint[],
  since date DEFAULT CURRENT_DATE,
  until date DEFAULT NULL::date,
  person_ids bigint[] DEFAULT CAST(NULL AS bigint[]),
  couple_id bigint DEFAULT CAST(NULL AS bigint),
  cohort_id bigint DEFAULT CAST(NULL AS bigint),
  registered_only boolean DEFAULT false,
  cohort_ids bigint[] DEFAULT CAST(NULL AS bigint[])
) RETURNS TABLE (
  competition federated.competition,
  person public.person,
  couple public.couple,
  status text
);

CREATE FUNCTION public.confirm_membership_application(
  application_id bigint,
  is_member boolean DEFAULT true,
  is_trainer boolean DEFAULT false,
  is_admin boolean DEFAULT false,
  join_date timestamp with time zone DEFAULT now(),
  cohort_ids bigint[] DEFAULT CAST(ARRAY[] AS bigint[])
) RETURNS public.person;

CREATE FUNCTION public.couple_age_group(
  c public.couple
) RETURNS text;

CREATE FUNCTION public.create_credit_transaction_for_person(
  v_person_id bigint,
  v_description text,
  v_amount numeric,
  v_currency text,
  v_date timestamp with time zone DEFAULT now()
) RETURNS public.transaction;

CREATE FUNCTION public.create_event_payment(
  target_event public.event
) RETURNS public.payment;

CREATE FUNCTION public.create_missing_cohort_subscription_payments(
  c public.cohort_subscription
) RETURNS SETOF public.payment;

CREATE FUNCTION public.create_next_cohort_subscription_payment(
  c public.cohort_subscription
) RETURNS SETOF public.payment;

CREATE FUNCTION public.create_person(
  person_id bigint,
  INOUT p public.person,
  is_member boolean,
  is_trainer boolean,
  is_admin boolean,
  send_invitation boolean,
  join_date timestamp with time zone
) RETURNS public.person;

CREATE FUNCTION public.current_account_ids() RETURNS SETOF bigint;

CREATE FUNCTION public.current_admin_tenant_ids() RETURNS bigint[];

CREATE FUNCTION public.current_claims() RETURNS jsonb;

CREATE FUNCTION public.current_cohort_ids() RETURNS bigint[];

CREATE FUNCTION public.current_couple_ids() RETURNS bigint[];

CREATE FUNCTION public.current_person_ids() RETURNS bigint[];

CREATE FUNCTION public.event_approx_price(
  v_instance public.event
) RETURNS TABLE (
  amount numeric,
  currency text
);

CREATE FUNCTION public.event_conflicts(
  start_range timestamp with time zone,
  end_range timestamp with time zone,
  condition public.event_search_condition DEFAULT CAST(NULL AS public.event_search_condition)
) RETURNS SETOF public.event_conflict;

CREATE FUNCTION public.event_facets(
  start_range timestamp with time zone,
  end_range timestamp with time zone,
  condition public.event_search_condition DEFAULT CAST(NULL AS public.event_search_condition)
) RETURNS TABLE (
  facet text,
  value text,
  count int
);

CREATE FUNCTION public.event_registration_info(
  e public.event
) RETURNS public.event_registration_info;

CREATE FUNCTION public.event_registration_last_attended(
  reg public.event_registration
) RETURNS timestamp with time zone;

CREATE FUNCTION public.event_share_token(
  i public.event
) RETURNS text;

CREATE FUNCTION public.event_trainer_lessons_remaining(
  e public.event_trainer
) RETURNS int;

CREATE FUNCTION public.federation_person_candidates(
  first_name text,
  last_name text,
  federation text,
  gender public.gender_type DEFAULT CAST(NULL AS public.gender_type),
  birth_date date DEFAULT NULL::date,
  "limit" int DEFAULT 10,
  threshold real DEFAULT 0.4
) RETURNS SETOF public.person_federation_candidates_record;

CREATE FUNCTION public.get_current_tenant() RETURNS public.tenant;

CREATE FUNCTION public.get_current_user(
  version_id text DEFAULT NULL::text
) RETURNS public.users;

CREATE FUNCTION public.global_search(
  search text,
  "limit" int DEFAULT 20,
  scope text[] DEFAULT CAST(NULL AS text[])
) RETURNS SETOF public.global_search_result;

CREATE FUNCTION public.invitation_info(
  token uuid
) RETURNS text;

CREATE FUNCTION public.invitation_name(
  token uuid
) RETURNS text;

CREATE FUNCTION public.log_in_as(
  id bigint
) RETURNS public.login_result;

CREATE FUNCTION public.login(
  login text,
  passwd text
) RETURNS public.login_result;

CREATE FUNCTION public.move_event(
  id bigint,
  since timestamp with time zone,
  until timestamp with time zone,
  trainer_person_id bigint DEFAULT CAST(NULL AS bigint),
  location_id bigint DEFAULT CAST(NULL AS bigint),
  location_text text DEFAULT NULL::text
) RETURNS public.event;

CREATE FUNCTION public.my_tenants_array() RETURNS bigint[];

CREATE FUNCTION public.otp_login(
  token uuid
) RETURNS public.login_result;

CREATE FUNCTION public.payment_debtor_price(
  p public.payment_debtor,
  OUT amount numeric,
  OUT currency text
) RETURNS record;

CREATE FUNCTION public.payment_facets(
  only_status public.payment_status DEFAULT CAST(NULL AS public.payment_status),
  only_kind public.payment_kind DEFAULT CAST(NULL AS public.payment_kind),
  person_ids bigint[] DEFAULT CAST(NULL AS bigint[]),
  search text DEFAULT NULL::text
) RETURNS TABLE (
  facet text,
  value text,
  count int,
  label text
);

CREATE FUNCTION public.person_account(
  p_id bigint,
  in_currency text,
  OUT acc public.account
) RETURNS public.account;

CREATE FUNCTION public.person_age_group(
  p public.person
) RETURNS text;

CREATE FUNCTION public.person_birthday(
  p public.person,
  since date DEFAULT CURRENT_DATE
) RETURNS date;

CREATE FUNCTION public.person_facets(
  membership_states text[] DEFAULT ARRAY['current'::text],
  in_cohorts bigint[] DEFAULT CAST(NULL AS bigint[]),
  is_trainer boolean DEFAULT CAST(NULL AS boolean),
  is_admin boolean DEFAULT CAST(NULL AS boolean)
) RETURNS TABLE (
  facet text,
  value text,
  count int
);

CREATE FUNCTION public.person_federation_candidates(
  in_person public.person,
  federation text,
  "limit" int DEFAULT 10,
  threshold real DEFAULT 0.4
) RETURNS SETOF public.person_federation_candidates_record;

CREATE FUNCTION public.refresh_jwt() RETURNS public.jwt_token;

CREATE FUNCTION public.register_using_invitation(
  email text,
  passwd text,
  token uuid,
  login text DEFAULT NULL::text
) RETURNS public.login_result;

CREATE FUNCTION public.register_without_invitation(
  email text,
  passwd text
) RETURNS public.login_result;

CREATE FUNCTION public.reject_membership_application(
  application_id bigint
) RETURNS public.membership_application;

CREATE FUNCTION public.resend_person_invitation(
  invitation_id bigint
) RETURNS void;

CREATE FUNCTION public.reset_password(
  email varchar
) RETURNS void;

CREATE FUNCTION public.resolve_payment_with_credit(
  p public.payment
) RETURNS public.payment;

CREATE FUNCTION public.save_events(
  details public.event_details_input,
  events public.event_input[],
  trainers public.event_trainer_input[] DEFAULT CAST('{}' AS public.event_trainer_input[]),
  cohort_ids bigint[] DEFAULT CAST('{}' AS bigint[]),
  series public.event_series_input DEFAULT CAST(NULL AS public.event_series_input)
) RETURNS SETOF public.event;

CREATE FUNCTION public.save_payment_group(
  group_id bigint,
  payments public.payment_group_item[]
) RETURNS SETOF public.payment;

CREATE FUNCTION public.scoreboard_entries(
  since date,
  until date,
  cohort_id bigint DEFAULT CAST(NULL AS bigint)
) RETURNS SETOF public.scoreboard_record;

CREATE FUNCTION public.set_event_registration(
  event_id bigint,
  person_id bigint,
  couple_id bigint,
  is_registered boolean,
  note text DEFAULT NULL::text,
  lesson_trainer_ids bigint[] DEFAULT CAST(NULL AS bigint[]),
  lesson_counts int[] DEFAULT CAST(NULL AS int[]),
  person public.event_registration_person_input DEFAULT CAST(NULL AS public.event_registration_person_input)
) RETURNS public.event_registration;

CREATE FUNCTION public.set_event_sharing(
  id bigint,
  p_enabled boolean
) RETURNS text;

CREATE FUNCTION public.set_lesson_request(
  registration_id bigint,
  trainer_id bigint,
  lesson_count int
) RETURNS public.event_lesson_request;

CREATE FUNCTION public.submit_form(
  type text,
  data jsonb,
  url text
) RETURNS void;

CREATE FUNCTION public.suggested_competition_matches(
  since date,
  until date DEFAULT NULL::date,
  person_ids bigint[] DEFAULT CAST(NULL AS bigint[]),
  couple_id bigint DEFAULT CAST(NULL AS bigint),
  cohort_id bigint DEFAULT CAST(NULL AS bigint),
  event_ids bigint[] DEFAULT CAST(NULL AS bigint[]),
  registered_only boolean DEFAULT false,
  cohort_ids bigint[] DEFAULT CAST(NULL AS bigint[])
) RETURNS TABLE (
  competition_id bigint,
  competitor_id text,
  local_person_id bigint,
  local_couple_id bigint,
  status text
);

CREATE FUNCTION public.sync_cohort_memberships(
  person_id bigint,
  cohort_ids bigint[]
) RETURNS void;

CREATE FUNCTION public.system_admin_update_tenant(
  tenant_id bigint,
  name text DEFAULT NULL::text,
  description text DEFAULT NULL::text,
  bank_account text DEFAULT NULL::text,
  origins text[] DEFAULT CAST(NULL AS text[]),
  address public.address_domain DEFAULT CAST(NULL AS public.address_type),
  cz_ico text DEFAULT NULL::text,
  cz_dic text DEFAULT NULL::text,
  settings jsonb DEFAULT NULL::jsonb
) RETURNS public.tenant;

CREATE FUNCTION public.tenant_account(
  in_currency text,
  OUT acc public.account
) RETURNS public.account;

CREATE FUNCTION public.trainer_group_attendance_completion(
  since timestamp with time zone DEFAULT CAST(NULL AS timestamp with time zone),
  until timestamp with time zone DEFAULT CAST(NULL AS timestamp with time zone)
) RETURNS SETOF public.trainer_group_attendance_completion;

CREATE FUNCTION public.transaction_facets(
  since timestamp with time zone DEFAULT CAST(NULL AS timestamp with time zone),
  until timestamp with time zone DEFAULT CAST(NULL AS timestamp with time zone),
  sources public.transaction_source[] DEFAULT CAST(NULL AS public.transaction_source[]),
  account_ids bigint[] DEFAULT CAST(NULL AS bigint[]),
  search text DEFAULT NULL::text
) RETURNS TABLE (
  facet text,
  value text,
  count int
);

CREATE FUNCTION public.update_attendance(
  eir_id bigint,
  status public.attendance_type,
  note text
) RETURNS public.event_registration;

CREATE FUNCTION public.update_tenant_settings_key(
  path text[],
  new_value jsonb
) RETURNS public.tenant_settings;

CREATE FUNCTION public.upsert_announcement(
  info public.announcement_type_input,
  audiences public.announcement_audience_type_input[] DEFAULT CAST(NULL AS public.announcement_audience_type_input[]),
  attachments bigint[] DEFAULT CAST(NULL AS bigint[])
) RETURNS public.announcement;

CREATE FUNCTION public.upsert_article(
  info public.article_type_input,
  attachments bigint[] DEFAULT CAST(NULL AS bigint[])
) RETURNS public.aktuality;

CREATE FUNCTION public.upsert_location(
  details public.location_details_input,
  image_ids bigint[] DEFAULT CAST(NULL AS bigint[]),
  cover_image_id bigint DEFAULT CAST(NULL AS bigint)
) RETURNS public.location;

CREATE FUNCTION public.users_claims(
  u public.users
) RETURNS jsonb;

CREATE FUNCTION public.verify_function(
  f regproc,
  relid regclass DEFAULT 0
) RETURNS void;
