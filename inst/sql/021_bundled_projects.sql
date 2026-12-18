-- Schema version 21.
--
--  * bundled_projects lists the keys of the BIOM files that come with atima
--    (inst/projects/<key>.biom) that this database has already made public
--    projects of. Each start adds the files not listed here (`db_seed()`),
--    so a project an administrator deleted, or published under another key,
--    does not come back.
--  * A database that already holds projects was seeded with rbiom's two
--    examples, hmp50 and gems, when it was new.

CREATE TABLE bundled_projects (
  public_key  TEXT     PRIMARY KEY,
  loaded_utc  DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP
);

INSERT INTO bundled_projects (public_key)
  SELECT 'hmp50' WHERE EXISTS (SELECT 1 FROM projects);

INSERT INTO bundled_projects (public_key)
  SELECT 'gems' WHERE EXISTS (SELECT 1 FROM projects);
