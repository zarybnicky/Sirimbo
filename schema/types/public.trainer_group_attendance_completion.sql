CREATE TYPE public.trainer_group_attendance_completion AS (
	person_id bigint,
	total_events integer,
	filled_events integer,
	partially_filled_events integer,
	unfilled_events integer,
	filled_ratio double precision,
	total_attendances integer,
	pending_attendances integer
);

COMMENT ON TYPE public.trainer_group_attendance_completion IS '@foreignKey (person_id) references person (id)';
COMMENT ON COLUMN public.trainer_group_attendance_completion.person_id IS '@notNull';
COMMENT ON COLUMN public.trainer_group_attendance_completion.total_events IS '@notNull';
COMMENT ON COLUMN public.trainer_group_attendance_completion.filled_events IS '@notNull';
COMMENT ON COLUMN public.trainer_group_attendance_completion.partially_filled_events IS '@notNull';
COMMENT ON COLUMN public.trainer_group_attendance_completion.unfilled_events IS '@notNull';
COMMENT ON COLUMN public.trainer_group_attendance_completion.filled_ratio IS '@notNull';
COMMENT ON COLUMN public.trainer_group_attendance_completion.total_attendances IS '@notNull';
COMMENT ON COLUMN public.trainer_group_attendance_completion.pending_attendances IS '@notNull';
