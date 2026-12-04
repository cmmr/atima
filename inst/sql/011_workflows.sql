-- Schema version 11.
--
-- Where a guided workflow stands (REVAMP.md, "Guided Analysis";
-- `R/workflows.R`).
--
-- Like the visit log and the Report (`010_report.sql`), a workflow's
-- progress belongs to a project, and to the working copy (draft) of each
-- session that opens it: a draft starts with a copy of the project's rows,
-- saving copies the draft's rows over the project's, and saving as a new
-- project gives the copy the draft's rows (`report_copy()`). Each row has
-- exactly one owner, a draft or a project, and goes with it.
--
--  * workflow_runs: one row per owner and workflow. `answers` holds the
--    questionnaire's answers (JSON, by question id); `step` the step the
--    user is on (its number in the workflow's file, from 1); `settings`
--    the settings the user changed on each step (JSON, by step number, as
--    an analysis page keeps them); `finished_utc` when the last step was
--    left for the Report.
--
-- Nothing here is part of the usage record.


-- workflow_runs --------------------------------------------------------------

CREATE TABLE workflow_runs (
  run_id        INTEGER  PRIMARY KEY,
  draft_id      INTEGER      NULL DEFAULT NULL
    REFERENCES drafts (draft_id) ON DELETE CASCADE,
  project_id    INTEGER      NULL DEFAULT NULL
    REFERENCES projects (project_id) ON DELETE CASCADE,
  workflow      TEXT     NOT NULL,
  answers       TEXT     NOT NULL DEFAULT '{}',
  step          INTEGER  NOT NULL DEFAULT 1,
  settings      TEXT     NOT NULL DEFAULT '{}',
  started_utc   DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
  updated_utc   DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
  finished_utc  DATETIME     NULL DEFAULT NULL,
  user_id       INTEGER      NULL DEFAULT NULL
    REFERENCES users (user_id) ON DELETE SET NULL,
  who           TEXT     NOT NULL DEFAULT '',
  CHECK ((draft_id IS NULL) <> (project_id IS NULL))
);

CREATE UNIQUE INDEX workflow_runs_draft   ON workflow_runs (draft_id, workflow)   WHERE draft_id   IS NOT NULL;
CREATE UNIQUE INDEX workflow_runs_project ON workflow_runs (project_id, workflow) WHERE project_id IS NOT NULL;
CREATE INDEX workflow_runs_user ON workflow_runs (user_id);
