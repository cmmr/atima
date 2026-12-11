-- Schema version 17.
--
-- The tests, methods and metrics a person starred (`R/stars.R`): a choice
-- of a control that picks one from mieco's registries, the same in every
-- project and on every page that offers it. A starred choice is listed
-- first in its control's list; it changes no default.
--
--  * param: the control's name ("metric", "method", "test", ...).
--  * choice: the choice's id ("bray", "pcoa", "wilcox", ...).

CREATE TABLE star_choices (
  star_choice_id INTEGER  PRIMARY KEY,
  user_id        INTEGER  NOT NULL
    REFERENCES users (user_id) ON DELETE CASCADE,
  param          TEXT     NOT NULL,
  choice         TEXT     NOT NULL,
  created_utc    DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
  UNIQUE (user_id, param, choice)
);
