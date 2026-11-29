# Sirimbo repository map and contributor notes

## Workflow expectations
- Do not create Git commits or change the Git index. Leave staging and commits to the maintainer.
- Preserve existing work, including unrelated changes in files you edit.
- Never run `schema/after-commit.sh`, directly or through a command that invokes it. It regenerates broad portions of the working tree and disrupts the maintainer's work. Do not reproduce its dump/regeneration steps as a workaround. Leave this workflow to the maintainer.
- Use the checked-in PNPM 10 workspaces (Node 24.x) for JavaScript/TypeScript tooling.
- After code changes, run the affected package's lint and typecheck commands, plus relevant tests. Report failures without changing unrelated code to fix them.
- Prefer incremental SQL migrations. For changes under `migrations/current/` or `migrations/fixtures/`, follow `migrations/current/AGENTS.md`.
- For direct checks against the local development database, use `psql olymp` as the prefix; `.envrc` supplies the connection settings. Use a transaction and `ROLLBACK` for temporary test writes.

## Running development services
- The maintainer often runs `overmind` with the root `Procfile`. It starts the web server, migration watcher, and code generators among other services.
- Before starting a service, run `overmind status` from the repository root. If the command reports a permission error, retry with the required sandbox approval. A permission error does not mean that Overmind is stopped.
- If `web` is running, reuse it, it is listening on port 5100. If the port remains unknown, ask the maintainer for the URL instead of starting another server.
- Do not start a second Next.js server in the same checkout. A different port still shares `frontend/.next/` and can cause conflicts. Before a build or cleanup of `.next/`, coordinate with the maintainer if the web server is running. Do not stop or restart maintainer-owned services without direction.
- Background watchers can apply migrations and regenerate files before a manual command runs. For migration verification, use the command in `migrations/current/AGENTS.md` even when the watcher is running. Do not infer success from a running process or changed generated files. Keep generated output intact, as described below.
- Before finishing, stop temporary processes you started. Leave maintainer-owned processes running.

## Browser testing authentication

- In development, use the sidebar’s **PŘIHLÁSIT JAKO** control (`DevelopmentIdentity` in `frontend/ui/TenantSelect.tsx`) to select a test role or identity. Wait for its user query to load before selecting a role. A login redirect is not a blocker for browser testing.
- The development-only `/login/elevated?role=administrator&from=/pary` route also selects a development identity and redirects to the requested local page.

## Design preferences

- Trace the affected data flow and callers, inspect existing implementations, and briefly state what you will extend before editing. Fix the cause at the appropriate shared boundary.
- Prefer brief, human-maintainable code without superfluous abstractions or overly descriptive naming. Evaluate total code, branching, indirection, and concepts. More elementary steps do not necessarily make code simpler.
- Extend existing queries, components, and modules at their current boundaries. Follow repository patterns and use native platform features before adding custom machinery or dependencies.
- Extract functions to remove meaningful duplication, isolate complex behavior, or name a real concept. Keep related logic together. Avoid speculative flexibility and trivial single-use wrappers.
- Preserve correctness, security, data integrity, and required behavior. Keep accessibility work, defensive handling, and verification proportional to concrete task needs. Extra fallbacks and hypothetical edge-case handling are not automatically improvements.
- Apply corrections to the underlying design across the whole change. Review the complete diff against these rules; passing checks alone does not establish that the design is appropriate.
- Avoid one-line or single-use functions; they usually make this codebase harder to read than an inline expression.

## Direct SQL queries
- Use named pgtyped queries in `.sql` files for application SQL executed through `pg`. Use the generated parameter and result types. A handwritten `client.query<Row>(sql, params)` type does not check the SQL against the database.
- Reserve raw `client.query()` calls for trivial transaction or process commands such as `BEGIN`, `COMMIT`, `SET`, or `ROLLBACK`. Parameterized data queries and function calls belong in pgtyped too.
- Keep feature-specific SQL near its callers; put shared operations such as job enqueueing in `frontend/lib/`. Avoid one file per trivial caller and unrelated catch-all query files.
- Inside a transaction, call the generated query's `.run(params, client)` with that transaction's client. Frontend `runQuery()` uses the pool and does not inherit a caller's transaction or request settings.

## High-level structure
- `frontend/`: Next.js 16 App Router app using TypeScript, Tailwind, and URQL. Shared UI primitives are in `frontend/ui`, routes in `frontend/app`. Tenant-specific overrides live in `frontend/tenant`.
- `worker/`: Graphile Worker package. Queue tasks live in `worker/tasks`, MJML email templates in `worker/templates`, and the federated dance-data crawler/frontier system in `worker/crawler`.
- `graphql/`: Shared PostGraphile configuration, plugins, and schema exporter; applications supply their own database pools.
- `frontend/graphql/`: GraphQL operation documents, generated TypeScript bindings, and the cache-key lint helper.
- `e2e/`: Playwright smoke tests and auth fixtures.
- `migrations/`: Graphile Migrate directory layout. `committed/` holds historical migrations, `current/` is the scratchpad for new idempotent changes, `fixtures/` contains repeatable helper SQL/PLpgSQL objects, and `initial_schema.sql` mirrors the baseline dump.
- `schema.sql` and `schema/`: generated database DDL for review. `python schema/split.py < schema.sql` produces the split tree. Do not hand-edit either output or run the dump workflow.

## Frontend tenancy model
- Tenant hostnames come from `public.tenant.origins` through the shared snapshot. The first hostname is canonical. `frontend/proxy.ts` seeds a missing `tenant_id` cookie from the host or default tenant. In production, a hostname listed by exactly one tenant selects that tenant regardless of the cookie. Shared hosts and development retain cookie-based tenant selection.
- Production tenant switches use `/api/auth/handoff?tenant=…&from=…` to transfer sign-in to the tenant's origin. Development keeps cookie-based switching. Tenant hand-off OTPs are single-use and bound to the destination tenant; the return path is restricted to its origin.
- Tenant-specific assets/config live under `frontend/tenant/{olymp,kometa,starlet}`. `frontend/tenant/ui.pages.ts` wires those configs to dynamically loaded tenant UI components.
- Shared tenant metadata/types sit in `frontend/tenant/types.ts`; use these helpers when adding new tenant-aware UI.
- Pages and components should read the active tenant configuration rather than hard-coding IDs. `frontend/lib/query.ts` injects the active `x-tenant-id` header for URQL requests.

## Backend tenancy model
- The Next GraphQL route uses `frontend/lib/server/tenant.ts`: API requests accept bearer tokens and `x-tenant-id`, then fall back to session/tenant cookies and the hostnames in the snapshot. SSR selects the tenant from cookies and the hostnames in the snapshot. Both paths read tenant settings from the shared snapshot. The first request loads it, and later requests can trigger a background refresh after 60 seconds.
- `graphql/graphile.config.ts` configures the shared schema. Next serves `/graphql` through the WHATWG adapter; `frontend/lib/server/graphql.ts` executes server-side operations locally with Grafast. Calendar export supplies owner claim settings directly.
- `current_tenant_id()` (defined in `migrations/committed/000026.sql`) returns the active tenant ID from the current PostgreSQL session (defaulting to `1`). Nearly every table includes a `tenant_id` column defaulting to this function.
- `app_private.create_jwt_token(users)` builds tenant and cohort claims from `app_private.tenant_relation`, with `user_proxy` links and system-admin status. Couple claims still read their source table. The fixture is `migrations/fixtures/functions/create_jwt_token.sql`. The old `auth_details` views and refresh jobs are removed.
- `getRequestContext` accepts a bearer token or the `rozpisovnik` cookie. It chooses the database role from the token's system-admin flag and tenant-specific role arrays, then copies claims into `jwt.claims.*` settings. The request tenant overrides the token's `tenant_id`; memberships are not reloaded on each request. The web frontend uses session cookies; bearer authentication remains available for external consumers.
- `frontend/lib/server/tenant.ts` currently uses `ignoreExpiration: true`. JWTs contain a seven-day expiry, but verification does not enforce it - intentionally postponed, will be relevant soon.
- Request auth passes the event-share token in `jwt.claims.shared.event_token` without a database lookup. SQL policies resolve it through `app_private.current_shared_event_ids()` and `app_private.event_share_claims`, scoped to the request tenant. Frontend `getRequestContext(eventShare?)` accepts an explicit event-share token.
- When adding claims, update the `jwt_token` composite type, `create_jwt_token`, frontend claim types, and any required anonymous defaults. Check the frontend database-context builder; it maps claim arrays to PostgreSQL array literals.

## Session refresh and RLS patterns
- Web login and refresh actions in `frontend/lib/server/auth-actions.ts` set an HttpOnly session cookie. `current_claims()` and `refresh_jwt()` rebuild claims from the database; `SessionRefresher` checks for changes every 30 seconds while the page is visible.
- `current_person_ids()` and related helpers read session claims. `app_private.visible_person_ids()` combines tenant relations, own people, event relationships, and couple visibility. Person and couple policies use uncorrelated `IN (SELECT ...)` lookups against that set. Its fixture is `migrations/fixtures/functions/visible_person_ids.sql`.

## Database entities worth knowing
- `tenant`: master tenant records with allowed `origins` for host matching.
- `users` + `user_proxy`: authentication identities linked to `person` records; JWT creation relies on `app_private.create_jwt_token`.
- `person`, `couple`, `cohort`, `event_*`, `payment_*`: core CRM/scheduling/accounting tables, each row-secured by tenant.
- `tenant_settings`: key/value settings scoped by tenant.
- `app_private.tenant_relation`: maintained role, cohort, and event-participation summaries per `(tenant_id, person_id)`. Read summaries here; use source tables for writes, history, dates, and pricing. Its maintenance fixture is `migrations/fixtures/functions/tenant_relation.sql`.
- `app_private.current_tenant_relation`: current-tenant rows with current roles, replacing the three `current_tenant_*` role views. Role flags exclude cohort-only and event-only relations. Empty rows can exist, so row existence alone does not establish membership.
- Membership `status` is authoritative; date triggers and scheduled maintenance keep it current.
- Supporting functions under `schema/functions/public.*.sql` expose helpers such as `filtered_people`, `create_missing_cohort_subscription_payments`, and `get_current_tenant()`. Many assume `current_tenant_id()` is set.

## GraphQL stack
- PostGraphile exposes the database schema. Custom plugins add fields, filters, and Grafast plans.
- The frontend consumes the API via URQL. Operation documents reside in `frontend/graphql/*.graphql`, and the generated typed documents next to them. Avoid hand-editing generated files!
- `graphql.config.yml` and `graphql-starlet.config.yml` configure code generation for different tenant bundles.
- `Person.roles` exposes current-tenant roles as `[TenantRole!]!` from `public.tenant_role`. An empty array means external. Authentication flags and similarly named fields on other types have separate meanings.

## Database performance investigations

- Compare actual GraphQL operations under member and administrator roles with representative claims. Keep data, parameters, and JIT settings consistent. Owner-only helper timings omit RLS costs.
- Inspect emitted SQL with `EXPLAIN (ANALYZE, BUFFERS)`. Report before/after timings and the plan changes that explain them, including regressions. Compare returned results. Prioritize per-call responsiveness over total execution time, and distinguish SQL timings from request latency.
- Check Grafast inlining and batching against the resulting plan. Either can cause repeated scans or RLS work. Fewer SQL statements do not necessarily mean a faster request.

## Worker and crawler model
- Graphile Worker loads TypeScript tasks through `worker/graphile.config.ts`. `worker/crontab` schedules membership refreshes, accounting/event discovery, and `frontier_schedule`; the scheduler seeds root frontiers and enqueues `frontier_fetch`/`frontier_process` jobs as needed.
- The crawler stores work in `crawler.frontier`. Loader definitions in `worker/crawler/handlers.ts` fetch federation-specific JSON or HTML, persist raw responses, and then normalize them through each loader's `load` handler into federated tables. Loader side effects are batched through `worker/crawler/effects.ts`.
- JSON loaders define Zod schemas. After changes to schemas or loaders, run `pnpm --silent crawler backtest <federation>:<kind>` against cached responses.
- Local crawler development uses the root CLI in `worker/crawler/cli.ts`: run `pnpm crawler list` to list local loaders, `pnpm crawler backtest [federation[:kind]]` to validate cached JSON, and `pnpm crawler process <target> [--commit]` to replay local loaders. Operational status, failures, jobs, response inspection, and refetching live in the `/crawler` web UI; crawler data is also exposed through GraphQL (`frontend/graphql/Crawler.graphql`).
- Fetch responses are stored in `crawler.json_response` / `crawler.json_response_cache`; each frontier points to its latest response and latest successful response so operational reads do not scan history.
- Crawler SQL lives in `worker/crawler/*.sql`; pgtyped outputs `worker/crawler/*.queries.ts`. When SQL changes, regenerate the typed queries with `pnpm --filter @rozpisovnik/worker sql:generate` instead of hand-editing the generated files.
- Refetch intervals live in `crawler.refetch_policy`. A NULL `reference_offset` supplies the default; signed interval offsets select rules before or after a frontier's `reference_date`. SQL calculates `next_fetch_at` in UTC and checks again at the next rule boundary. Reference-date updates reschedule affected rows through the trigger. Pending requests and retry backoff keep their deadlines.
- Loaders can return `referenceDate` for their own frontier and attach it to individual `upsertFrontier` effects. Use competition/event dates, month-end dates, or ranking snapshot dates; leave person and couple frontiers undated. Rediscovery still immediately revives `gone` frontiers. The frontier detail page in `/crawler` displays the reference date.
- Prefer bulk loader queries shaped as `pgtypedCollection` + `unnest` arrays. Keep per-loader query count low, and make merge/upsert statements semantic no-ops on repeated loads except where the table is intentionally cleared and reinserted.
- Normalize incoming federation quirks in Zod schemas or enum mappers before load logic. Keep loader bodies focused on building federated rows and frontier keys.
- Inspect cached response bodies in the `/crawler` web UI or with the GraphQL `crawlerResponse` field. Use `pnpm crawler process <frontier-key>` for rollback-by-default validation with local loader code. Use `--commit` only when intentionally replaying into the dev database.

## Frontend conventions
- This is an App Router app. Use the `@/*` import alias to reference files from the frontend root.
- Import `Image` from `@/ui/Image` for app images. The shared component wraps `next/image` and loads `/f/` sources directly with width presets so browser requests include session and tenant cookies. The file route generates WebP thumbnails on demand and stores them in S3 after checking existing file visibility. Originals and variants use a one-hour private browser cache. Other sources retain Next.js optimization. Keep image-loading behavior in this component rather than adding per-page loaders or `unoptimized` props. `RichTextView` uses this component for `/f/` images with valid dimensions, with a native `<img>` fallback for external sources, authored `srcset` attributes, or missing dimensions.
- `RichTextEditor` is controlled by React Hook Form. Initialize and refresh its HTML through the form's defaults or `reset()`; use `keepDirtyValues: true` to preserve drafts. Do not pass query data directly to CKEditor or call `setData()` on refetch: replacing its document resets the caret and undo history. Pass HTML as-is; CKEditor handles HTML entities.
- We use Radix primitives wrapped in our custom wrappers.
- We use Tailwind processed Radix colors. In the project they are aliased as `accent` and `neutral`, with the usual scale 1 to 12 (`bg-neutral-2`, `text-accent-11`). We don't use shadcn colors (border, background, etc.).

- 1: App background (page, root, outer container) → Use for body, app shell, or scroll areas.
- 2: Slightly raised elements (cards, panels, sections) → Use for cards, secondary surfaces, or hover backgrounds on dark text.
- 3: Input backgrounds, subtle separators → Use for form fields, menu items, table rows, nested surfaces.
- 4: Neutral border, subtle component outlines. → Use for borders, dividers, disabled controls, tooltips.
- 5: Interactive hover states (backgrounds that respond). → Use for button hover, list hover, tabs, switch track.
- 6: More prominent but still restrained backgrounds. → Use for active background, selected state, focused field bg.
- 7: Default solid surfaces or filled components. → Use for filled buttons, accent UI, highlighted areas.
- 8: Hover/active state for filled UI, or strong accent background. → Use for button hover, selected tab bg, slider fill, badge bg.
- 9: Base accent color (the “brand” shade). → Use for primary buttons, links, toggles, charts, icons.
- 10: Text/foreground on colored backgrounds. → Use for text over accent (on 9/8), icons, badges, contrast overlays.
- 11: Strong text color within accent schemes. → Use for headings, highlighted text, active icon, focus border.
- 12: Primary foreground (text/icons on neutral backgrounds). → Use for body text, titles, critical info, any high-contrast content.
- Avoid using 9–12 for large surfaces; keep them for accents or text.
- Step down (e.g., 3–5) for backgrounds, up (10–12) for text/foreground.
- For dark themes, Radix automatically inverts the perceptual weight—keep the same numeric semantics.

## Common tasks & commands
- Check external API consumers with `bash check-consumers.sh [schema file or URL] [refs...]`. Defaults to local `schema.graphql` and both the latest published release and `main`. After GraphQL schema changes, run this check against the updated local schema before applying production migrations. Report incompatible operations; do not silently exclude them - a failure in this script is for the programmer to communicate to 3rd party developers or to introduce a temporary ship, not a reason to avoid a change.
- Run all typechecks: `pnpm -r typecheck`
- Run all lints: `pnpm -r lint`
- Frontend checks use lint and typecheck - not the Next.js build which is slow.
- Run queue workers: `pnpm --filter @rozpisovnik/worker start`
- Run the crawler dev tool: `pnpm crawler --help`
- Run Playwright smoke tests: `pnpm --filter @rozpisovnik/e2e test` (defaults to `PLAYWRIGHT_BASE_URL=http://localhost:5100`).
- Create a new migration: follow `migrations/current/AGENTS.md`, including its fixture inclusion and testing steps.
- Change GraphQL documents in `frontend/graphql/`. Regenerate bindings with `pnpm schema` or `pnpm schema-starlet`, or wait for the watcher to regenerate them.
- Frontend lint includes `.graphql` documents under `frontend/graphql/` and their custom validation rules.
- After frontend SQL changes, wait for the watcher to regenerate them, or run `pnpm --filter @rozpisovnik/web sql:generate`.
- Leave regenerated files in the working tree for the maintainer to review.
- Do not hand-patch or revert generated output to restore its previous state or reduce the diff. This includes `frontend/graphql/`, `schema.sql`, `schema/`, `schema.graphql`, and `*.queries.ts`. If output is wrong, fix the source or generator and regenerate it. Follow explicit user instructions for any requested rollback.

Keep this guide in sync as the project evolves.
