CREATE TYPE public.series_info AS (
	id bigint,
	name text,
	"position" integer,
	length integer,
	since timestamp with time zone,
	until timestamp with time zone
);

COMMENT ON COLUMN public.series_info.id IS '@notNull';
COMMENT ON COLUMN public.series_info."position" IS '@notNull';
COMMENT ON COLUMN public.series_info.length IS '@notNull';
COMMENT ON COLUMN public.series_info.since IS '@notNull';
COMMENT ON COLUMN public.series_info.until IS '@notNull';
