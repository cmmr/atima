-- Schema version 9.
--
-- A project is one stored file and its state (REVAMP.md, "Project state").
--
--  * projects and drafts keep one stored file, `bf_id`, where they had an
--    original upload, the counts as uploaded and the counts rarefied. The
--    rarefied table is now a cached intermediate, never a stored file.
--  * Both get `state`: JSON with the data type, the roles of the metadata
--    columns and the shared preparation (`R/project-state.R`). `{}` means
--    nothing has been confirmed yet; what is detected from the file stands
--    in for it until then.
--  * `median_depth` and the unused `selections` columns go.
--
-- Existing projects keep their counts as uploaded (`full_bf_id`) and start
-- with an empty state, so their owner sees the confirmation screen when
-- they next open them. Stored files that nothing refers to any more are
-- removed by the cleanup timer as before.


-- projects -------------------------------------------------------------------

CREATE TABLE new_projects (
  project_id    INTEGER  PRIMARY KEY,
  title         TEXT     NOT NULL,
  bf_id         INTEGER  NOT NULL
    REFERENCES biom_files (biom_file_id) ON DELETE RESTRICT,
  state         TEXT     NOT NULL DEFAULT '{}',
  access_key    TEXT     NOT NULL,
  description   TEXT     NOT NULL DEFAULT '',
  n_samples     INTEGER  NOT NULL DEFAULT 0,
  n_taxa        INTEGER  NOT NULL DEFAULT 0,
  has_tree      INTEGER  NOT NULL DEFAULT 0,
  meta_colnames TEXT     NOT NULL DEFAULT '[]',
  editors       TEXT     NOT NULL DEFAULT '[]',
  n_views       INTEGER  NOT NULL DEFAULT 0,
  jstree_icon   TEXT     NOT NULL DEFAULT '',
  created_utc   DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
  public_collection_id INTEGER NULL DEFAULT NULL
    REFERENCES collections (collection_id) ON DELETE SET NULL,
  public_key    TEXT     NULL DEFAULT NULL,
  deleted_utc   DATETIME NULL DEFAULT NULL
);

INSERT INTO new_projects (
  project_id, title, bf_id, state, access_key, description, n_samples,
  n_taxa, has_tree, meta_colnames, editors, n_views, jstree_icon,
  created_utc, public_collection_id, public_key, deleted_utc )
SELECT
  project_id, title, full_bf_id, '{}', access_key, description, n_samples,
  n_taxa, has_tree, meta_colnames, editors, n_views, jstree_icon,
  created_utc, public_collection_id, public_key, deleted_utc
FROM projects;

DROP TABLE projects;
ALTER TABLE new_projects RENAME TO projects;

CREATE UNIQUE INDEX projects_access_key        ON projects (access_key);
CREATE        INDEX projects_public_collection ON projects (public_collection_id);
CREATE UNIQUE INDEX projects_public_key        ON projects (public_key);
CREATE        INDEX projects_deleted           ON projects (deleted_utc);


-- drafts ---------------------------------------------------------------------

CREATE TABLE new_drafts (
  draft_id    INTEGER  PRIMARY KEY,
  project_id  INTEGER  NOT NULL
    REFERENCES projects (project_id) ON DELETE CASCADE,
  bf_id       INTEGER  NOT NULL
    REFERENCES biom_files (biom_file_id) ON DELETE RESTRICT,
  state       TEXT     NOT NULL DEFAULT '{}'
);

INSERT INTO new_drafts (draft_id, project_id, bf_id, state)
SELECT draft_id, project_id, full_bf_id, '{}'
FROM drafts;

DROP TABLE drafts;
ALTER TABLE new_drafts RENAME TO drafts;

CREATE INDEX drafts_project_id ON drafts (project_id);
