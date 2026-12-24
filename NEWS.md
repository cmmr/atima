# atima (development version)

## Security

- **Models are checked before they are run.** The text of a model was passed
  to mieco as it was typed, and R runs what a term of a model calls. Anyone
  who could open a project (on a server with public projects, a visitor
  without an account) could run code as the server's user, in a worker and,
  while the controls were being set, in the server's own process. A model
  is now parsed, checked part by part against a list of what it may have,
  and written again for mieco; so is one that was stored before. Any other
  text that mieco could read as a model is refused. Whoever runs a shared
  server should upgrade at once, and read "Security" in the article "Running
  a shared server" for what to do after.
- Some models that used to run are refused: comparisons (`I(Age > 40)`),
  `ifelse()`, `cut()` and any other function that is not on the list. The
  message at the control says what can be used.
- A metadata column whose name has a backtick, a backslash or a `~` is left out
  of the analyses, with a message in the preparation.
- What a job started is ended with it: when it is done, stopped or out of
  time, and when the server stops.
- Worker processes no longer get the server's environment variables.
- The description in an uploaded BIOM file is reduced to plain formatting
  when it is imported, as one typed in the browser was.
- `deploy/compose.yaml` limits how many processes the container can have.
