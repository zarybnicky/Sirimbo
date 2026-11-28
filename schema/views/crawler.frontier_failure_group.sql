CREATE VIEW crawler.frontier_failure_group AS
 SELECT federation,
    kind,
    failure,
    http_status,
    "left"(regexp_replace(COALESCE(NULLIF(error_text, ''::text), '-'::text), '\s+'::text, ' '::text, 'g'::text), 180) AS error_fingerprint,
    (count(*))::integer AS count,
    max(failed_at) AS failed_at
   FROM crawler.frontier_failure
  GROUP BY federation, kind, failure, http_status, ("left"(regexp_replace(COALESCE(NULLIF(error_text, ''::text), '-'::text), '\s+'::text, ' '::text, 'g'::text), 180));

COMMENT ON VIEW crawler.frontier_failure_group IS '@name crawler_target_failure_group
@behavior +list -connection -insert -update -delete';
COMMENT ON COLUMN crawler.frontier_failure_group.federation IS '@notNull';
COMMENT ON COLUMN crawler.frontier_failure_group.kind IS '@notNull';
COMMENT ON COLUMN crawler.frontier_failure_group.failure IS '@notNull';
COMMENT ON COLUMN crawler.frontier_failure_group.error_fingerprint IS '@notNull';
COMMENT ON COLUMN crawler.frontier_failure_group.count IS '@notNull';
COMMENT ON COLUMN crawler.frontier_failure_group.failed_at IS '@notNull';

GRANT SELECT ON TABLE crawler.frontier_failure_group TO system_admin;
