# Helpers for the tests of pages that borrow a second project's table
# (`R/second-project.R`).


# A small table of simulated metabolites for the samples of rbiom's hmp50
# (all but the first two, and three samples it does not have), written as a
# BIOM file; returns its path. Not whole numbers, no taxonomy and no tree:
# the first five follow the reads of a genus, the others are noise.
#
#   rename  a function of the samples' names, to spoil them
#   names   the features' names, for features of the same name as taxa
second_biom_file <- function (rename = identity, names = sprintf("M%02d", 1:20), env = parent.frame()) {

  biom <- rbiom::hmp50
  gen  <- as.matrix(mieco::count_rollup(biom, "Genus"))
  ids  <- rownames(gen)[-(1:2)]
  top  <- names(sort(colSums(gen), decreasing = TRUE))[1:5]

  m <- withr::with_seed(7, vapply(seq_along(names), FUN.VALUE = numeric(length(ids) + 3), function (k) {
    signal <- if (k <= 5) c(log1p(gen[ids, top[[k]]]), 1, 1, 1) else 0
    round(exp(1 + signal / 4 + stats::rnorm(length(ids) + 3, 0, 0.3)), 3)
  }))
  dimnames(m) <- list(rename(c(ids, "X01", "X02", "X03")), names)

  file <- withr::local_tempfile(fileext = ".biom", .local_envir = env)
  rbiom::write_biom(rbiom::as_rbiom(list(counts = t(m))), file, format = "json")
  file
}


# Add a project to the database, as saved, and return its id: its stored
# file, its summary's numbers and its state. Nobody has a grant on it unless
# given one.
#   grants  by user id (names), "view" or "edit"
add_project <- function (REQ, file, title, state = "{}", grants = list(), public_key = NULL) {

  DB   <- REQ$DB
  ctx  <- worker_ctx(REQ$CONFIG)
  made <- work_import(ctx, file, basename(file))
  id   <- db_insert(DB, "projects", "TAddP1",
    title = title, bf_id = register_biom_file(DB, made$file), access_key = random_string(24), state = state,
    n_samples = made$details$n_samples, n_taxa = made$details$n_taxa,
    meta_colnames = as.character(jsonlite::toJSON(made$details$meta_colnames)))
  if (!is.null(public_key)) db_update(DB, "projects", id, "TAddP2", public_key = public_key)
  for (u in names(grants)) update_permissions(DB, as.integer(u), id, grants[[u]])
  as.integer(id)
}
