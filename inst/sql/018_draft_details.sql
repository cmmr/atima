-- Schema version 18.
--
-- A working copy's own title and description (Settings > Description,
-- which applies its changes at once): NULL while they are the project's.
-- Save writes them into the project and sets them back to NULL.

ALTER TABLE drafts ADD COLUMN title       TEXT;
ALTER TABLE drafts ADD COLUMN description TEXT;
