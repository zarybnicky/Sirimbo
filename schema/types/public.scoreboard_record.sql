CREATE TYPE public.scoreboard_record AS (
	person_id bigint,
	cohort_id bigint,
	lesson_total_score bigint,
	group_total_score bigint,
	event_total_score bigint,
	manual_total_score bigint,
	total_score bigint,
	ranking bigint
);

COMMENT ON TYPE public.scoreboard_record IS '@foreignKey (person_id) references person (id)
@foreignKey (cohort_id) references cohort (id)';
COMMENT ON COLUMN public.scoreboard_record.person_id IS '@notNull';
COMMENT ON COLUMN public.scoreboard_record.lesson_total_score IS '@notNull';
COMMENT ON COLUMN public.scoreboard_record.group_total_score IS '@notNull';
COMMENT ON COLUMN public.scoreboard_record.event_total_score IS '@notNull';
COMMENT ON COLUMN public.scoreboard_record.manual_total_score IS '@notNull';
COMMENT ON COLUMN public.scoreboard_record.total_score IS '@notNull';
COMMENT ON COLUMN public.scoreboard_record.ranking IS '@notNull';
