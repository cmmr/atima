-- Schema version 16.
--
-- The pages and plots a person starred (`R/stars.R`): the same in every
-- project, for browsers and guests alike.
--
--  * page: the id of an analysis page (`R/pages.R`).
--  * plot: '' for the page itself, else the page's plot tab, as
--    "<step>/<type>" ("curve/curve"), which is the page's own: the same
--    kind of plot on another page is another star.
--
-- A starred plot's page is starred too; unstarring a page unstars its
-- plots. A page that is no longer in the registry is left out when the
-- stars are listed, and removed when they change.

CREATE TABLE stars (
  star_id     INTEGER  PRIMARY KEY,
  user_id     INTEGER  NOT NULL
    REFERENCES users (user_id) ON DELETE CASCADE,
  page        TEXT     NOT NULL,
  plot        TEXT     NOT NULL DEFAULT '',
  created_utc DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
  UNIQUE (user_id, page, plot)
);
