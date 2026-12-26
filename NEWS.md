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
- Some models that used to run are refused: `ifelse()`, `cut()` and any other
  function that is not on the list, and models too large to fit in the time a
  page has. The message at the control says what can be used. Comparisons
  go inside `I()`: `I(Age > 40)`, `I(Site %in% c("gut", "skin"))`,
  `I(Dose %in% 1:3)`.
- **An upload cannot name other files.** An HDF5 file can say that some of its
  data are in another file, by any path, and the server read that file and
  showed it as part of the project: whoever could upload a file, a visitor
  without an account too, could read any file the server can. Such a file is
  refused now.
- **atima needs h5lite 2.2.0.2 or later**, which opens no file that an HDF5 file
  names, and does not start with an older one. CRAN does not have it yet: it is
  installed from GitHub (`cmmr/h5lite`) with atima. Refusing such uploads is left
  to h5lite and rbiom now, which know what is in a file, rather than to a search
  of its bytes, which also refused some harmless ones.
- An upload that crashes the process that reads it is answered with "This file
  could not be read" instead of "Internal error".
- A compressed HDF5 file is refused with what to do about it.
- **A request's body is only ever read, never opened.** A body that was the
  path of a file, or an address, was opened by the server: anyone could have
  it request an address of its own network, without a session. A body must
  be JSON or a form, and say so in its `Content-Type`; any other is answered 415.
- A request that has a name twice in an object is refused.
- A model can be given as its parts with `interactions` and `splines`, by an
  app or a script, and with the line ends of Windows.
- A kept result whose stored settings no longer suit the project says so in
  the Report, instead of being made with others.
- A metadata column whose name has a backtick, a backslash or a `~` is left out
  of the analyses, with a message in the preparation.
- What a job started is ended with it: when it is done, stopped or out of
  time, and when the server stops.
- Worker processes no longer get the server's environment variables, and the
  server ends only processes that it started itself.
- The description in an uploaded BIOM file is reduced to plain formatting
  when it is imported, as one typed in the browser was.
- `deploy/compose.yaml` limits how many processes the container can have.
- A download is never given a name that Windows keeps for a device (`con.csv`).
