CREATE TYPE public.event_registration_info AS (
	registrations integer,
	people integer,
	remaining_capacity integer,
	my boolean,
	can_register boolean,
	registration_open boolean
);

COMMENT ON COLUMN public.event_registration_info.registrations IS '@notNull';
COMMENT ON COLUMN public.event_registration_info.people IS '@notNull';
COMMENT ON COLUMN public.event_registration_info.my IS '@notNull';
COMMENT ON COLUMN public.event_registration_info.can_register IS '@notNull';
COMMENT ON COLUMN public.event_registration_info.registration_open IS '@notNull';
