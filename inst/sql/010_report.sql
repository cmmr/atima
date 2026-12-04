-- Schema version 10.
--
-- What was tried with a project, and what was kept for its Report
-- (REVAMP.md, "Guided Analysis"; `R/report.R`).
--
-- Both belong to a project, and, like its state, to the working copy
-- (draft) of each session that opens it: a draft starts with a copy of the
-- project's rows, saving copies the draft's rows over the project's, and
-- saving as a new project gives the copy the draft's rows. Each row has
-- exactly one owner, a draft or a project, and goes with it.
--
-- Nothing here is part of the usage record: these rows hold settings and
-- column names, which the usage tables never do.
--
--  * page_visits: the visit log. One row per distinct page and settings
--    (the steps' functions and arguments as checked, and the preparation
--    in force; not the plot or its colours), updated when the same
--    settings run again. At most `visit_log_max` rows per owner: the
--    oldest go first.
--  * report_items: the results kept for the Report, in the order the user
--    chose, with a caption and a note. Each keeps what re-makes it: the
--    request as the browser sent it, the figure's size and the project's
--    state when it was kept. At most `report_max` per owner.
--
-- `workflow` and `workflow_step` say which step of a guided workflow a row
-- came from, when one did (R7).


-- page_visits ----------------------------------------------------------------

CREATE TABLE page_visits (
  visit_id      INTEGER  PRIMARY KEY,
  draft_id      INTEGER      NULL DEFAULT NULL
    REFERENCES drafts (draft_id) ON DELETE CASCADE,
  project_id    INTEGER      NULL DEFAULT NULL
    REFERENCES projects (project_id) ON DELETE CASCADE,
  page          TEXT     NOT NULL,
  settings_key  TEXT     NOT NULL,
  settings      TEXT     NOT NULL DEFAULT '{}',
  request       TEXT     NOT NULL DEFAULT '{}',
  summary       TEXT     NOT NULL DEFAULT '',
  outcome       TEXT     NOT NULL,
  message       TEXT     NOT NULL DEFAULT '',
  n_runs        INTEGER  NOT NULL DEFAULT 1,
  first_utc     DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
  last_utc      DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
  user_id       INTEGER      NULL DEFAULT NULL
    REFERENCES users (user_id) ON DELETE SET NULL,
  who           TEXT     NOT NULL DEFAULT '',
  workflow      TEXT         NULL DEFAULT NULL,
  workflow_step INTEGER      NULL DEFAULT NULL,
  CHECK ((draft_id IS NULL) <> (project_id IS NULL)),
  CHECK (outcome IN ('ran', 'failed'))
);

CREATE UNIQUE INDEX page_visits_draft   ON page_visits (draft_id, page, settings_key)   WHERE draft_id   IS NOT NULL;
CREATE UNIQUE INDEX page_visits_project ON page_visits (project_id, page, settings_key) WHERE project_id IS NOT NULL;
CREATE INDEX page_visits_user ON page_visits (user_id);


-- report_items ---------------------------------------------------------------

CREATE TABLE report_items (
  item_id       INTEGER  PRIMARY KEY,
  draft_id      INTEGER      NULL DEFAULT NULL
    REFERENCES drafts (draft_id) ON DELETE CASCADE,
  project_id    INTEGER      NULL DEFAULT NULL
    REFERENCES projects (project_id) ON DELETE CASCADE,
  position      INTEGER  NOT NULL,
  page          TEXT     NOT NULL,
  settings_key  TEXT     NOT NULL,
  summary       TEXT     NOT NULL DEFAULT '',
  request       TEXT     NOT NULL DEFAULT '{}',
  image         TEXT     NOT NULL DEFAULT '{}',
  state         TEXT     NOT NULL DEFAULT '{}',
  caption       TEXT     NOT NULL DEFAULT '',
  note          TEXT     NOT NULL DEFAULT '',
  kept_utc      DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
  user_id       INTEGER      NULL DEFAULT NULL
    REFERENCES users (user_id) ON DELETE SET NULL,
  who           TEXT     NOT NULL DEFAULT '',
  workflow      TEXT         NULL DEFAULT NULL,
  workflow_step INTEGER      NULL DEFAULT NULL,
  CHECK ((draft_id IS NULL) <> (project_id IS NULL))
);

CREATE INDEX report_items_draft   ON report_items (draft_id)   WHERE draft_id   IS NOT NULL;
CREATE INDEX report_items_project ON report_items (project_id) WHERE project_id IS NOT NULL;
CREATE INDEX report_items_user ON report_items (user_id);
