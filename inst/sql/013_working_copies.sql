-- Schema version 13.
--
-- Working copies for AI apps, and saving a working copy without losing
-- what was kept elsewhere (`R/report.R`, `R/mcp-copies.R`).
--
--  * sessions.for_tools: 1 for the working copy of an AI app's caller on
--    one project (`tool_copy()`). It has a draft like a browser tab's
--    session, no session key, cookie or auth token, and is found again by
--    its user and project. It is removed with its draft when it has not
--    been used for `session_ttl`, as a tab's session is.
--
--  * drafts.copied: what the draft started from, the last time it was
--    filled from its project (`report_copy()`): the keys of the project's
--    visit log, Report items and workflow runs, as JSON by table. `{}` for
--    drafts from before this version: their rows all count as changed and
--    nothing is taken to have been removed from them.
--
--  * page_visits.changed, report_items.changed, workflow_runs.changed:
--    1 for a draft's row that is new or was changed since the draft was
--    filled from its project, 0 for one that is as it was copied. Project
--    rows keep the default, which means nothing for them.
--
-- Save writes a draft into its project by these (`report_merge()`): the
-- rows the draft changed or added, by key; the removal of rows the draft
-- had and no longer has; and nothing else, so that what another tab or
-- app saved meanwhile stays.
--
-- Nothing here is part of the usage record.

ALTER TABLE sessions ADD COLUMN for_tools INTEGER NOT NULL DEFAULT 0;
CREATE INDEX sessions_for_tools ON sessions (user_id, for_tools) WHERE for_tools = 1;

ALTER TABLE drafts ADD COLUMN copied TEXT NOT NULL DEFAULT '{}';

ALTER TABLE page_visits   ADD COLUMN changed INTEGER NOT NULL DEFAULT 1;
ALTER TABLE report_items  ADD COLUMN changed INTEGER NOT NULL DEFAULT 1;
ALTER TABLE workflow_runs ADD COLUMN changed INTEGER NOT NULL DEFAULT 1;
