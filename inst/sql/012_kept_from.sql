-- Schema version 12.
--
-- What a kept result was made from (`R/report-items.R`).
--
-- A Report item keeps its request and the project's state when it was
-- kept, and the Report makes it again from those, on the project's file
-- as it is when the Report is made. If the file has changed since (a new
-- upload), or the state in force for the kept state is no longer the same
-- (a default that follows the data), the result can differ from the one
-- that was kept, and the Report says so on that result.
--
--  * report_items.made_from: a fingerprint of the stored file the result
--    was made from and of the state in force for it then (`hash_key()`),
--    or NULL for items kept before this version, which get no note.
--
-- Nothing here is part of the usage record.

ALTER TABLE report_items ADD COLUMN made_from TEXT NULL DEFAULT NULL;
