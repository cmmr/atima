#______________________________________________________________________________
# The chain runner: one analysis page's request, run in a worker.
#
# A request has been checked against the page registry and mieco's
# descriptions (`check_page_request()` in `R/schema.R`) before it gets here.
# The worker:
#
#  1. prepares the data every step starts from, as the page's preparation
#     says (`prepare_table()`), with rbiom: the column classes the user
#     confirmed (`rbiom::mutate()`), the samples kept and controls left out
#     (`rbiom::subset_samples()`), rarefied (`rbiom::rarefy()`) or not; and
#     the features summed to a rank (`mieco::count_rollup()`);
#  2. runs each step the request needs, in chain order, giving it the
#     prepared rbiom object (or the table summed to a rank) or the result
#     of the step it names, and the rbiom object as `data`;
#  3. draws the requested plot of one of the results (`R/figures.R`), and
#     returns that file with the results' tables, Methods paragraph
#     (`R/methods-text.R`), R code (`R/code.R`) and warnings.
#
# The prepared table is cached under a hash of the stored file and the
# preparation; each step's result under a hash of its function, its
# arguments and its inputs' keys. So a second page that computes the same
# distances reuses them, a new plot type or size redraws from the cache,
# and only a step whose arguments changed is run again. Keys include a hash
# of mieco's own description, so that a new mieco computes afresh.
#______________________________________________________________________________


#' Run a page request.
#'
#' @param ctx      From `worker_ctx()`.
#' @param file     The stored file.
#' @param out_dir  Where to write the figure (the session's temporary
#'                 directory).
#' @param page     The page's id.
#' @param request  From `check_page_request()`, or as the browser sent it
#'                 when `checked` is `FALSE`.
#' @param state    The project's state in force, or the stored state when
#'                 `checked` is `FALSE`.
#' @param image    From `check_image()`, or as sent when not `checked`.
#' @param full     Also return the whole tables, as data frames (`frames`),
#'                 and the checked request, for a download.
#' @param second   The second project the page borrows the table of, opened
#'                 for the user who asks (`second_open()`), or `NULL`.
#' @param checked  Were `request` and `image` checked in the main process?
#'                 They are not when it did not have the project's summary;
#'                 the worker makes the summary, then the checks.
#' @return `list(file, image, plots, tables, methods, code, warnings, notes,
#'         prep_warnings, preparation, data)`; `prep_warnings`, what the
#'         preparation says (`prepare_table()`), apart from the rest; `data` is the summary, when it was made
#'         here, and then `visit` too (`visit_settings()`). Or `list(needs,
#'         choices, preparation, data)` when the controls are not yet enough to
#'         make the figure (`R/needs.R`); `choices`, what its controls offer of
#'         the results, when it was only the figure (`needs_response()`).
#' @noRd
work_page <- function (ctx, file, out_dir, page, request, state, image, checked = TRUE, code_file = "full.hdf5", full = FALSE, second = NULL) {

  worker_init(ctx)

  data <- NULL
  if (!checked) {
    data    <- cached_summary(ctx, file)
    state   <- state_replayed(state, data)
    request <- tryCatch(check_page_request(page, request, data, state), error = function (e) stop_arg("request", e))
    image   <- tryCatch(check_image(image), error = function (e) stop_arg("image", e))
  }

  def <- second_def(page_def(page), !is.null(second))

  # A run that needs the tree's tips takes the features as uploaded, not
  # the rank atima chose (`request_needs_tree()`).
  if (isTRUE(request[['tree_rank']])) state <- state_features(state)

  # What the controls still need, found by the checks or by mieco when a
  # step or the plot ran (an input error): no figure, and no error.
  # (`seen`: what the results made before it have to choose from, so that a
  # need of the figure can be met: the covariates of a model.)
  seen    <- new.env(parent = emptyenv())
  needing <- function (needs) list(
    needs       = needs,
    choices     = seen[['choices']],
    preparation = page_preparation_text(def, state, request[['preparation']]),
    preparation_short = page_preparation_short(def, state, request[['preparation']]),
    data        = data )
  # No second project was opened for a request that borrows one: the main
  # process never sends such a job (`page_job_args()`), and none is run.
  if (is.null(second) && (!is.null(request[['second']]) || isTRUE(page_second(page_def(page))[['required']])))
    return (needing(list(second_need(second_words[['gone']]))))
  if (!is.null(request[['needs']])) return (needing(request[['needs']]))

  out <- tryCatch(
    expr        = work_page_run(ctx, file, out_dir, page, def, request, state, image, code_file, data, full, second, seen),
    atima_needs = function (e) needing(lapply(e[['needs']], function (n)
      # (A drawing step's figure is made of the step's own controls.)
      if (is.null(n[['step']])) need_entry(def, if (draws_itself(def[['chain']][[def[['result']]]][['fn']])) def[['result']] else "plot", n) else n)) )

  # The settings that tell this visit from others, where the main process
  # could not check the request (`visit_settings()`).
  if (!checked) out[['visit']] <- visit_settings(page, request, state)
  out
}


#' The run itself, once the request is checked; see `work_page()`.
#' @noRd
work_page_run <- function (ctx, file, out_dir, page, def, request, state, image, code_file, data, full = FALSE, second = NULL, seen = new.env()) {

  asked    <- request
  prep     <- page_preparation(def, state, request[['preparation']])
  cache    <- worker_cache(ctx)
  warnings <- character(0)

  # What the preparation says (samples left out by rarefying) is kept
  # apart: the browser shows it with the preparation, not on every page.
  # The prepared rbiom object, with the columns the page makes from the
  # roles, is every step's `data`; it is their `counts` too, unless the
  # features were summed to a rank (a table with the samples in rows).
  if (!is.null(second)) {
    alone    <- Filter(function (name) second_alone(def[['chain']][[name]]), request[['needed']])
    second   <- second_ready(ctx, second, features = request_needs_tree(request[['steps']][alone]))
    prepared <- prepare_pair(ctx, file, state, prep, second)
  } else {
    prepared <- prepare_table(ctx, file, state, prep)
  }
  # (And those whose levels a step tests in an order the user gave.)
  request[['made']] <- orders_present(def, request, prepared[['biom']]$metadata)
  made     <- role_edits(request[['made']])
  biom     <- if (length(made) > 0) rbiom_mutate(prepared[['biom']], made) else prepared[['biom']]
  counts   <- prepared[['counts']] %||% biom
  history  <- attr(if (!is.null(prepared[['counts']])) prepared[['counts']] else biom$counts, ".mieco")[['history']]

  # What the steps and the plot are given, as mieco judges data: the main
  # process judged the request by the project's summary (`check_data()`),
  # which does not know every sample the preparation keeps.
  known <- prepared_data(counts, biom, prep[['rank']])

  # With a second project's table: what is known of it, and what the R code
  # calls the two tables.
  if (!is.null(second)) {
    other       <- prepared[['other']]
    known_other <- prepared_data(second_table(other), other[['biom']], second[['prep']][['rank']])
    vars        <- code_tables(prepared[['calls']], other[['calls']], request[['needed']])
  }

  # The steps.
  results <- list()
  keys    <- list()
  inputs  <- list()
  drawing <- list()   # what each drawing step draws (`draws_itself()`)
  autos   <- list()   # what mieco chose for arguments given "auto"
  given_data <- character(0)   # the steps given the metadata
  borrowed <- list()  # how the R code writes the second project's table, by step

  for (name in request[['needed']]) {

    # Subjects with one sample in each level of a split are no random effect.
    request[['steps']][[name]] <- split_subjects(request[['steps']][[name]], biom$metadata)
    s     <- request[['steps']][[name]]
    takes <- names(formals(getExportedValue("mieco", s[['fn']])))
    given <- def[['chain']][[name]][['inputs']]
    from  <- given[names(given) %in% takes]

    call_args <- s[['args']]
    in_keys   <- list(prepared[['key']], request[['made']])
    inputs[[name]] <- list()

    for (arg in names(from)) {
      call_args[[arg]]      <- results[[from[[arg]]]]
      # An attribute of the other step's result (`step(input_attrs)`).
      if (arg %in% names(of <- def[['chain']][[name]][['input_attrs']])) {
        call_args[[arg]] <- attr(call_args[[arg]], of[[arg]], exact = TRUE)
        from[[arg]]      <- structure(from[[arg]], of = of[[arg]])
      }
      # A value for each sample, of a split result (`step(split_value)`).
      if (arg %in% names(of <- def[['chain']][[name]][['split_value']]) && !is.null(split_info_of(call_args[[arg]]))) {
        # (The page's own code, with nothing of the request's in it.)
        call_args[[arg]] <- eval(str2lang(split_value_code("result", of[[arg]])), list(result = call_args[[arg]]), globalenv())
        from[[arg]]      <- structure(from[[arg]], column = of[[arg]])
      }
      in_keys               <- c(in_keys, keys[[as.character(from[[arg]])]])
      inputs[[name]][[arg]] <- from[[arg]]
    }
    # The second project's table, where the step takes it.
    takes_second <- if (!is.null(second)) def[['chain']][[name]][['second']]
    if (length(takes_second) > 0) {
      got <- second_args(def[['chain']][[name]], prepared, second, vars)
      for (arg in names(got[['args']])) call_args[[arg]] <- got[['args']][[arg]]
      if (second_alone(def[['chain']][[name]])) inputs[[name]][[counts_arg(s[['fn']])]] <- "second"
      borrowed[[name]] <- got[['code']]
      in_keys          <- c(in_keys, list(takes_second))
    }
    # The prepared table, the metadata and the tree, where the step's
    # function (or the method it passes its `...` on to) takes them, unless
    # the page omits them or mieco says they are not in force (`withhold`,
    # `step_call()`). The metadata is the rbiom object (`data = biom`);
    # mieco takes the tree from it when it is the counts, and is given it
    # (`tree = biom$tree`) when the counts are another step's table. A
    # table summed to a rank has no tree.
    passed <- Filter(function (arg) step_takes(s, arg), c("data", "tree"))
    gives  <- setdiff(c(takes, passed), c(def[['chain']][[name]][['omit']], s[['withhold']]))
    table_arg <- counts_arg(s[['fn']])
    if (table_arg %in% gives && !table_arg %in% c(names(from), names(takes_second))) {
      call_args[[table_arg]]      <- counts
      inputs[[name]][[table_arg]] <- "counts"
    }
    if ("data" %in% gives) { call_args[['data']] <- biom; given_data <- c(given_data, name) }
    if ("tree" %in% gives && !is.null(biom$tree) && is.null(prep[['rank']]) && !inherits(call_args[['counts']], "rbiom"))
      call_args[['tree']] <- biom$tree

    if (length(s[['derive']]) > 0) {
      d         <- def[['chain']][[name]][['defaults_from']]
      call_args <- tryCatch(
        expr        = derive_args(d, s[['derive']], results[[d[['step']]]], call_args),
        atima_needs = function (e) stop(needs_condition(lapply(e[['needs']], function (n) need_entry(def, name, n)))) )
      autos <- c(autos, auto_reports(def, name, d[['fn']], attr(call_args, "auto")))
      attr(call_args, "auto") <- NULL
      in_keys   <- c(in_keys, keys[[d[['step']]]], list(s[['derive']]))
    }

    keys[[name]] <- hash_key("step", list(mieco_schema_hash(), s[['fn']], s[['args']], in_keys))

    # Roles that leave no source or no sink to trace (`R/result-notes.R`).
    if (!is.null(need <- sources_need(def[['chain']][[name]], call_args, biom$metadata)))
      stop(needs_condition(list(need_entry(def, name, need))))

    # A test of whole subjects, without them.
    if (!is.null(need <- plots_need(def[['chain']][[name]], call_args, biom$metadata)))
      stop(needs_condition(list(need_entry(def, name, need))))

    # The call judged again with the data it is given: what the settings
    # still need is a need, as the main process would have said, not a
    # failed run.
    refused_in(def, name, rejudge_step(def, name, s, call_args, names(from), if (second_alone(def[['chain']][[name]])) known_other else known,
                                       setdiff(names(call_args), names(s[['args']]))))

    # A drawing step is not run here: the figure is its call.
    if (draws_itself(s[['fn']])) {
      drawing[[name]] <- if (length(from) > 0) results[[from[[1]]]] else counts
      next
    }

    call_args <- with_cpus(ctx, getExportedValue("mieco", s[['fn']]), call_args)
    out <- refused_in(def, name, with_cache(cache, keys[[name]], run_captured(function ()
      mieco_call(s[['fn']], call_args, columns_known(biom$metadata), made = c(setdiff(names(call_args), names(s[['args']])), s[['derive']])))))
    if (isTRUE(out[['input']])) {
      shown <- c(step_shown(def[['chain']][[name]], s[['fn']], s[['own']]), split_params)
      stop(needs_condition(list(need_entry(def, name, list(param = if (isTRUE(out[['arg']] %in% shown)) out[['arg']], message = out[['error']])))))
    }
    if (!is.null(out[['error']])) stop_user(sprintf("Step '%s' (%s) failed: %s", name, s[['fn']], out[['error']]))

    results[[name]] <- out[["value"]]
    # A warning names arguments as an error does: under the controls' labels.
    warnings        <- c(warnings, vapply(as.character(out[['warnings']]), function (w) need_labelled(def, name, w, c(s[['fn']], s[['own']])), "", USE.NAMES = FALSE))
    autos           <- c(autos, split_autos(auto_reports(def, name, s[['fn']], out[['auto']]), s[['split']]))
  }

  # One level of a split in place of all of them, where the page asks for
  # one (`R/split.R`): what is drawn and tabled. The R code is written from
  # the results as they were made.
  all_levels <- results
  results    <- split_views(def, results, request[['steps']])
  for (name in names(results)) if (!is.null(level <- request[['steps']][[name]][['split']][['level']]))
    keys[[name]] <- hash_key("level", list(keys[[name]], level))

  # The plots each drawn result has; a drawing step has its own.
  drawn  <- intersect(def[['draw']], c(names(results), names(drawing)))
  titles <- lapply(stats::setNames(nm = drawn), function (name)
    split_titled(result_title(def, name, results[[name]], drawing = name %in% names(drawing)), request[['steps']][[name]][['split']]))
  plots  <- lapply(drawn, function (name) {
    types <- if (name %in% names(drawing)) sub("^plot_", "", request[['steps']][[name]][['fn']])
             else result_types(results[[name]])
    c(list(step = unbox(name), title = unbox(titles[[name]]), types = types),
      if (!name %in% names(drawing)) list(choices = result_choices(results[[name]], types)) )
  })

  seen[['choices']] <- stats::setNames(lapply(plots, function (p) p[['choices']] %||% structure(list(), names = character(0))), drawn)

  # The figure: the plot asked for, or the result's own first when the
  # result cannot have it (`result_plot()`). A drawing step's is drawn from
  # its input, and what the plot function returns is its result.
  plot     <- request[['plot']]
  step     <- plot[['step']] %||% def[['result']]
  warnings <- c(warnings, unlist(lapply(request[['steps']], `[[`, "note"), use.names = FALSE))
  draws    <- step %in% names(drawing)
  image    <- split_image(image, plot, results[[step]], request[['steps']][[step]], known, draws)
  warnings <- c(warnings, plot[['note']])
  idle <- list()
  if (!draws) {
    s    <- request[['steps']][[step]]
    need <- plot_need(plot, results[[step]], step_shown(def[['chain']][[step]], s[['fn']], s[['own']]))
    if (!is.null(need)) stop(needs_condition(list(need_entry(def, step, need))))
    if ("halla" %in% as.character(unlist(attr(results[[step]], ".mieco")[['kind']])) && nrow(results[[step]]) == 0)
      warnings <- c(warnings, paste(
        "No cluster of features is associated with a cluster of variables at these settings. The Correlations and the table of",
        "associations show every pair; other variables, a coarser rank, or a higher Significance or False negative rate may show blocks."))
    plot     <- result_plot(plot, results[[step]], request[['steps']][[step]][['fn']])
    warnings <- c(warnings, attr(plot, "note"))
    idle     <- rejudge_plot(plot, known, results[[step]])
    plot     <- with_group_colors(plot, biom$metadata, request[['steps']][[step]][['args']], read_colors(stored_path(ctx, file)))
  }
  # Arrows fitted to the ordination, from a table of their own
  # (`R/arrows.R`): the ordination is the cached one, unchanged.
  arrows <- NULL
  if (!draws && !is.null(plot[['arrows']])) {
    got <- page_arrows(cache, list(keys[[step]], prepared[['key']], request[['made']]), biom, results[[step]], plot[['arrows']])
    # Arrows mieco cannot fit (a transform this table cannot take): the
    # figure without them, and why.
    if (!is.null(got[['error']]))
      warnings <- c(warnings, paste0("The arrows could not be fitted, so none are drawn: ", got[['error']]))
    else {
      arrows <- got[['value']]
      plot[['args']][['arrows']] <- arrows
    }
  }
  # Contours of a column, fitted to the ordination (`R/contours.R`).
  surface <- NULL
  if (!draws && !is.null(plot[['contours']])) {
    got <- page_contours(cache, list(keys[[step]], prepared[['key']], request[['made']]), biom, results[[step]], plot[['contours']])
    if (!is.null(got[['error']]))
      warnings <- c(warnings, paste0("The contours could not be fitted, so none are drawn: ", got[['error']]))
    else surface <- got[['value']]
  }
  if (!draws && isTRUE(plot[['arrows_auto']]) && !is.null(plot[['arrows_said']]))
    autos <- c(autos, list(list(step = "plot", arg = "arrows_rank", label = "Arrows", value = plot[['arrows_said']], reason = "", message = "")))
  fig   <- draw_page_plot(
    out_dir, keys[[step]], if (draws) drawing[[step]] else results[[step]], plot, biom, image,
    cache = cache, keep = draws, cpus = if (draws) as.integer(ctx[['cpus']]), rank = prep[['rank']], surface = surface )
  warnings <- c(warnings, fig[['warnings']])
  autos    <- c(autos, auto_reports(def, if (draws) step else "plot", plot[['fn']], fig[['auto']]))
  drew <- fig[['value']]
  # What a figure says of itself (how close the areas of a proportional Venn
  # diagram are).
  areas <- if (!draws) figure_frame(plot, drew)
  if (draws) results[[step]] <- split_drawn(drew, request[['steps']][[step]][['split']][['level']], def[['chain']][[step]][['table']])

  # Tables, Methods, code.
  tables <- unlist(recursive = FALSE, lapply(intersect(drawn, names(results)), function (name)
    step_tables(name, def[['chain']][[name]], results[[name]], titles[[name]], drawing = name %in% names(drawing)) ))
  # The levels of the split, once: how many samples each has, and why one was
  # not analysed.
  said_split <- if (!is.null(request[['split']]))
    split_said(request[['split']], c(if (draws) list(drew), all_levels[intersect(drawn, names(all_levels))]), drawn, titles, request[['steps']],
               split_whole(def, drawn, request[['steps']]),
               split_first(plot, request[['steps']][[step]], if (draws) drew else all_levels[[step]]),
               split_own_adjust(def, request[['steps']][drawn]),
               !draws && split_shown(request[['steps']][[step]]) && split_one_figure(plot, request[['steps']][[step]]))
  if (!is.null(said_split)) tables <- c(tables, list(table_json(said_split[['step']], said_split[['title']], said_split[['frame']])))

  # The contours' fit: how much of the column the surface explains.
  if (!is.null(surface)) tables <- c(tables, list(result_table("contours", surface, "Contours")))
  if (!is.null(areas)) tables <- c(tables, list(table_json(step, areas[['title']], areas[['df']])))

  frames <- if (full) unlist(recursive = FALSE, lapply(intersect(drawn, names(results)), function (name)
    step_frames(def[['chain']][[name]], results[[name]], titles[[name]], drawing = name %in% names(drawing)) ))
  if (full && !is.null(said_split)) frames <- c(frames, list(list(title = said_split[['title']], df = said_split[['frame']])))
  if (full && !is.null(surface)) frames <- c(frames, list(list(title = "Contours", df = result_frame(surface))))
  if (full && !is.null(areas)) frames <- c(frames, list(areas))

  # Matching to a second table, after rarefying, leaves out samples too:
  # `n_rare` is how many there were before.
  n       <- list(start = prepared[['n_start']], kept = prepared[['n_kept']], rarefied = prepared[['n_rare']] %||% prepared[['n_samples']],
                  features = prepared[['n_features']], unfiltered = prepared[['n_unfiltered']])
  # The prepared table the results came from, for the preparation box.
  sizes   <- list(features = prepared[['n_features']], kept = prepared[['n_samples']], rarefied = prepared[['n_rare']],
                  selected = prepared[['n_kept']], start = prepared[['n_start']], unfiltered = prepared[['n_unfiltered']])
  shown   <- methods_results(c(lapply(drawn, function (name) if (name %in% names(drawing)) drawing[[name]] else results[[name]]),
                               if (!is.null(arrows)) list(arrows), if (!is.null(surface)) list(surface)))
  said    <- prep_methods(prep, state, n, def = def, override = request[['preparation']],
                          rarefy_call = if (is.null(second)) methods_step_call(shown, "rarefy"))
  # The orders of levels tested that nobody confirmed (`R/level-order.R`).
  warnings <- c(warnings, orders_unconfirmed(request[['steps']][intersect(drawn, names(results))], biom$metadata))
  # What a result says that its figure does not show (`R/result-notes.R`).
  notes   <- if (draws) character(0) else result_notes(results[[step]], biom$metadata, request[['steps']][[step]][['args']])
  left    <- Filter(function (x) length(x) > 0, lapply(results[setdiff(names(results), names(drawing))], columns_left_out))
  methods <- page_methods(
    results     = shown,
    preparation = if (is.null(second)) said else second_methods(said, prepared, second),
    figure      = if (draws) sprintf("The figure was drawn with %s.", methods_call(plot[['fn']], plot[['args']])) )

  ran  <- setdiff(names(results), names(drawing))
  code <- page_code(
    file     = code_file,
    calls    = prepared[['calls']],
    history  = history,
    made     = made,
    second   = if (!is.null(second)) list(
      file = second[['code_file']], calls = prepared[['other']][['calls']], vars = vars,
      history = attr(prepared[['other']][['counts']] %||% prepared[['other']][['biom']]$counts, ".mieco")[['history']] ),
    steps    = lapply(stats::setNames(nm = ran), function (name) list(
      result = all_levels[[name]], level = if (name %in% drawn) request[['steps']][[name]][['split']][['level']], inputs = inputs[[name]], args = request[['steps']][[name]][['args']], data = name %in% given_data,
      tables = borrowed[[name]] )),
    plot     = list(
      fn = plot[['fn']], step = if (draws) unlist(inputs[[step]])[1] %||% "counts" else step,
      args = plot[['args']][setdiff(names(plot[['args']]), "arrows")],
      data = plot_takes_data(plot), columns = plot[['columns']], arrows = if (!is.null(arrows)) plot[['arrows']],
      contours = if (!is.null(surface)) plot[['contours']] ) )

  list(
    file        = fig[['file']],
    image       = image,
    plot        = list(step = step, type = plot[['type']]),
    plot_idle   = idle,
    plots       = plots,
    tables      = tables,
    methods     = methods,
    code        = as.character(code),
    sections    = attr(code, "sections"),
    warnings    = unique(warnings),
    notes       = notes,
    left_out    = left,
    split       = said_split[['json']],
    # The steps as they ran, where a split changed one (`split_subjects()`).
    visit_summary = if (!identical(asked[['steps']], request[['steps']])) visit_settings(page, request, state)[['summary']],
    chosen      = request[['chosen']],
    auto_prep   = if (page_auto_depth(def, state, request[['preparation']]))
      list(label = "Rarefaction depth", value = format(prep[['depth']][['depth']], big.mark = ",", scientific = FALSE)),
    auto        = autos[!duplicated(lapply(autos, function (a) a[c("step", "arg", "value")]))],
    prep_warnings = unique(c(as.character(prepared[['warnings']]),
      if (!is.null(second)) sprintf("'%s': %s", second[['title']], prepared[['other']][['warnings']]))),
    second      = if (!is.null(second)) second_json(prepared[['other']][['match']], second),
    preparation = page_preparation_text(def, state, request[['preparation']]),
    preparation_short = page_preparation_short(def, state, request[['preparation']], sizes = sizes),
    preparation_facts = page_preparation_facts(def, state, request[['preparation']], sizes = sizes),
    frames      = frames,
    request     = if (full) request,
    data        = data )
}


#______________________________________________________________________________
#' What the prepared table and the metadata hold, as `mieco::mieco_data()`
#' summarizes them for `mieco::mieco_resolve()`: the samples of each level
#' among those kept, the values missing, the features left, what the table
#' holds; and whether there is a tree (the rbiom object's; a table summed to
#' a rank has none).
#' @param counts  The steps' counts: the rbiom object, or the table summed
#'                to a rank.
#' @param biom    The rbiom object, whose metadata is the steps' `data`.
#' @param rank    The rank the table was summed to, or `NULL`. With one,
#'                the ranks that can group its features are the coarser
#'                ones, as the main process says (`taxonomy_ranks()`).
#' @noRd
prepared_data <- function (counts, biom, rank = NULL) {
  out <- mieco_data(if (inherits(counts, "rbiom")) counts else unclass_counts(counts), biom$metadata)
  if (!is.null(rank)) out[['ranks']] <- taxonomy_ranks(biom$ranks, rank)
  out
}


#' A prepared table as a plain matrix, for `mieco_data()`: without the
#' record of what mieco did to it, which is no part of the values.
#' @noRd
unclass_counts <- function (counts) {
  attr(counts, ".mieco") <- NULL
  if (inherits(counts, "mieco")) class(counts) <- setdiff(class(counts), "mieco")
  counts
}


#' Judge a step's call again with the data it is given (`prepared_data()`),
#' before it runs: each of `mieco::mieco_resolve()`'s problems is a need,
#' which names its control where the page shows it. The inputs from other
#' steps are not judged: the main process judged their stand-ins.
#' @param s          The checked step, `list(fn, own, args, derive)`.
#' @param call_args  The arguments it is called with, those worked out from
#'                   another step's result among them.
#' @param from       The names of the arguments that are other steps'
#'                   results.
#' @param supplies   The arguments the worker gives besides the step's own:
#'                   the inputs, the table, the metadata, the tree.
#' @noRd
rejudge_step <- function (def, name, s, call_args, from, known, supplies = character(0)) {
  params <- mieco_entry(s[['fn']])[['params']]
  # (And the switches atima passes itself, a method's too: `R/schema-switches.R`.)
  r_only <- c(vapply(Filter(function (p) isTRUE(p[['r_only']]), params), `[[`, "", "name"), switch_names())
  args   <- c(s[['args']], call_args[intersect(names(call_args), s[['derive']])])
  args   <- args[setdiff(names(args), c(r_only, from))]
  r      <- mieco_judge(s[['fn']], args, known, supplies = setdiff(supplies, c(names(args), s[['derive']])),
                        labels = step_labels(def[['chain']][[name]], c(s[['fn']], s[['own']])))
  probs  <- Filter(function (p) !isTRUE(p[['arg']] %in% c(from, r_only)), r[['problems']])
  if (length(probs) == 0) return (invisible())
  shown <- c(step_shown(def[['chain']][[name]], s[['fn']], s[['own']]), split_params)
  stop(needs_condition(lapply(probs, function (p) need_entry(def, name, list(
    param = if (isTRUE(p[['arg']] %in% shown)) p[['arg']], message = plots_words(sub("[.]$", "", p[['message']]), def[['chain']][[name]], c(s[['fn']], s[['own']])) )))))
}


#' Judge the plot's arguments again with the data it is drawn with, as a
#' step's (`rejudge_step()`): needs that name no step, which `work_page()`
#' makes the plot's.
#' @param plot    From `result_plot()`.
#' @param result  The result drawn, for mieco to say which controls have
#'                nothing to choose in it.
#' @return The controls that have no effect on this result, by name,
#'         `list(active = FALSE, why)`, for the browser to leave out.
#' @noRd
rejudge_plot <- function (plot, known, result = NULL) {
  kind   <- mieco_entry(plot[['fn']])[['kinds']][[plot[['kind']]]]
  panels <- if (!is.null(split_info_of(result))) kind[['split']][['args']]
  # Given the result itself, mieco also says which controls have nothing to
  # choose in it (the metric of a test of one metric).
  r     <- mieco_judge(plot[['fn']], plot[['args']], known, if (is.null(result)) plot[['kind']] else result,
                       labels = mieco_labels(plot[['fn']], params = c(kind[['args']], panels)))
  probs <- r[['problems']]
  if (length(probs) == 0)
    return (lapply(Filter(function (p) isFALSE(p[['active']]), r[['params']]), function (p) list(active = FALSE, why = p[['why']])))
  shown <- c(names(offered_params(kind[['args']])), split_arg_names(panels))
  stop(needs_condition(lapply(probs, function (p) list(
    param = if (isTRUE(p[['arg']] %in% shown)) p[['arg']], message = sub("[.]$", "", p[['message']]) ))))
}


#______________________________________________________________________________
#' The read totals of the samples a preparation keeps, for the Preparation
#' dialog to say how many of them a depth keeps (`/api/project/depths`):
#' the samples kept as the pages keep them (`prepare_samples()`). The
#' project's `depths` are its totals without repeats, which cannot be
#' counted as samples.
#' @param samples  The preparation's samples to keep, by column.
#' @return `list(n_kept, depths)`: how many samples the preparation keeps
#'         before rarefying, and their totals, sorted.
#' @noRd
work_prep_depths <- function (ctx, file, state, samples) {
  worker_init(ctx)
  biom <- read_biom(ctx, stored_path(ctx, file))
  kept <- tryCatch(prepare_samples(biom, state, list(samples = samples))[['biom']], atima_http_error = function (e) NULL)
  if (is.null(kept)) return (list(n_kept = unbox(0L), depths = numeric(0)))
  list(n_kept = unbox(kept$n_samples), depths = sort(as.numeric(Matrix::colSums(kept$counts))))
}


#______________________________________________________________________________
#' The table every step of a page starts from, made with rbiom and mieco as
#' the R code makes it (`page_code()`): the file read (`rbiom::read_biom()`);
#' the column classes the user set and the columns to ignore
#' (`rbiom::mutate()`); the samples kept and the controls left out
#' (`rbiom::subset_samples()`); rarefied (`rbiom::rarefy()`, which runs
#' `mieco::rarefy()` and keeps its record on the counts) or not; the
#' features summed to a rank (`mieco::count_rollup()`), when one is chosen;
#' and the taxa that are found in enough samples kept
#' (`mieco::filter_features()`), when the preparation filters them: last, so
#' that what is filtered is what the page analyses.
#'
#' @return `list(key, biom, counts, name, calls, n_start, n_kept,
#'         n_samples, n_features, warnings)`: the prepared rbiom object,
#'         which is every step's `data` (and its `counts`, without a rank);
#'         the table summed to the rank (samples in rows), or `NULL`;
#'         the calls the R code writes (`prepare_samples()`, and `rarefy`,
#'         `rank`, `filter`); the number of samples in the file, those the conditions
#'         keep, and those left; the features left; and what the preparation
#'         says for the user.
#' @noRd
prepare_table <- function (ctx, file, state, prep) {
  key <- hash_key("prep4", prep_key_parts(file, state, prep))
  with_cache(worker_cache(ctx), key, c(list(key = key), prepare_features(ctx, prepare_rows(ctx, file, state, prep), prep)))
}


#' What a prepared table is made from, for its cache key: the version of the
#' layout ("prep4": rarefied before summing to a rank, by rbiom; columns to
#' ignore left out with rbiom::select()) is the key's own; mieco's
#' description and rbiom's version, a change of either of which gives other
#' tables; the stored file (named by its content), the preparation, and the
#' parts of the state it reads.
#' @noRd
prep_key_parts <- function (file, state, prep) {
  list(
    mieco_schema_hash(), as.character(utils::packageVersion("rbiom")), basename(file), prep,
    state[['columns']], state[['roles']][['control']] )
}


#' The first part of a preparation, which is about the samples: the file
#' read, the columns and samples chosen (`prepare_samples()`), rarefied or
#' not. A page that borrows a second project's table leaves out the samples
#' the two do not share after it (`prepare_pair()`, `R/second-project.R`).
#' @return `list(biom, calls, n_start, n_kept, n_samples, all, warnings)`:
#'         `all`, the names of the file's samples.
#' @noRd
prepare_rows <- function (ctx, file, state, prep) {

  biom     <- read_biom(ctx, stored_path(ctx, file))
  n_start  <- biom$n_samples
  all      <- as.character(biom$samples)
  unsafe   <- columns_unsafe_note(names(biom$metadata))
  samples  <- prepare_samples(biom, state, prep)
  biom     <- samples[['biom']]
  n_kept   <- biom$n_samples
  warnings <- unsafe

  # Rarefied, or as is. rbiom leaves out the samples with fewer reads, from
  # the counts and the metadata alike, and keeps mieco's record of it.
  depth <- prep[['depth']]
  rare  <- NULL
  if (identical(depth[['route']], "rarefy")) {
    rare <- list(depth = as.integer(depth[['depth']]), seed = as.integer(depth[['seed']] %||% 0L))
    biom <- tryCatch(
      expr  = rbiom::rarefy(biom, depth = rare[['depth']], seed = rare[['seed']], cpus = as.integer(ctx[['cpus']])),
      error = function (e) {
        if (grepl("No sample has", conditionMessage(e), fixed = TRUE))
          stop_user("Fewer than two samples have enough reads to rarefy to that depth. Choose a lower depth.")
        stop_user("The counts could not be rarefied: ", plain_message(e))
      })
    lost <- n_kept - biom$n_samples
    if (lost > 0)
      warnings <- c(warnings, sprintf(
        "%i of %i samples had fewer than %s reads and were left out by rarefying.",
        lost, n_kept, format(rare[['depth']], big.mark = ",") ))
    if (biom$n_samples < 2)
      stop_user("Fewer than two samples have enough reads to rarefy to that depth. Choose a lower depth.")
  }

  list(biom = biom, calls = c(samples[['calls']], list(rarefy = rare)), n_start = n_start, n_kept = n_kept,
       n_samples = biom$n_samples, all = all, warnings = warnings)
}


#' The second part of a preparation, which is about the features: summed to
#' a rank, then filtered.
#' @param rows  From `prepare_rows()`.
#' @return What `prepare_table()` returns, without its key.
#' @noRd
prepare_features <- function (ctx, rows, prep) {

  biom <- rows[['biom']]

  # Features summed to a rank: a table with the samples in rows, which
  # continues the record of the rarefying. (The rank's name is the upload's:
  # mieco must not read it as a model, `R/mieco-calls.R`.)
  if (any(grepl("~", prep[['rank']], fixed = TRUE)))
    stop_user("The taxonomy's rank '", log_truncate(prep[['rank']], 60L), "' has a ~ in its name and cannot be used. Rename that column of the taxonomy, or choose another rank.")
  counts <- if (!is.null(prep[['rank']]))
    mieco_call("count_rollup", list(biom, feature_groups = prep[['rank']], cpus = as.integer(ctx[['cpus']])), character(0))

  # The taxa found in enough samples: of the table at the rank, or of the
  # rbiom object, whose taxonomy and tree follow its features.
  n_all  <- if (is.null(counts)) biom$n_otus else ncol(counts)
  filter <- if (prep_filters(prep)) prep_filter_args(prep)
  if (!is.null(filter)) {
    # mieco warns when none is left, which is said below.
    kept <- suppressWarnings(mieco_call("filter_features", c(list(if (is.null(counts)) biom else counts), filter, list(value = "names", cpus = as.integer(ctx[['cpus']]))), character(0)))
    if (length(kept) < 2)
      stop_user(sprintf("The filter keeps %s. Choose a looser one in the preparation.", if (length(kept) == 0) "no taxa" else "only one taxon"))
    if (is.null(counts)) {
      before <- biom$n_samples
      biom   <- eval(quote(rbiom::subset_taxa(biom, .otu %in% kept)))
      empty  <- before - sum(Matrix::colSums(biom$counts) > 0)
    } else {
      counts <- mieco_call("filter_features", c(list(counts), filter, list(cpus = as.integer(ctx[['cpus']]))), character(0))
      empty  <- sum(Matrix_row_sums(counts) <= 0)
    }
    # A sample with nothing left has no composition to compare.
    if (empty > 0)
      stop_user(sprintf("The filter leaves %i sample%s without any taxa. Choose a looser one in the preparation.", as.integer(empty), if (empty == 1) "" else "s"))
  }

  list(
    biom       = biom,
    counts     = counts,
    calls      = c(rows[['calls']], list(rank = prep[['rank']], filter = filter)),
    n_start    = rows[['n_start']],
    n_kept     = rows[['n_kept']],
    n_samples  = biom$n_samples,
    n_features = if (is.null(counts)) biom$n_otus else ncol(counts),
    n_unfiltered = if (!is.null(filter)) n_all,
    warnings   = rows[['warnings']] )
}


#' The filter of a preparation as `mieco::filter_features()` takes it: the
#' arguments that are not its defaults.
#' @noRd
prep_filter_args <- function (prep) {
  f    <- prep[['filter']]
  most <- if (identical(f[['prevalence']], "all")) Inf else as.numeric(f[['prevalence']])
  c(if (!identical(as.numeric(f[['detection']] %||% 0), 0)) list(detection = as.numeric(f[['detection']])), list(prevalence = most))
}


#' The samples a preparation keeps, as rbiom keeps them: the metadata
#' without the columns to ignore (`rbiom::select()` of those kept) and with
#' the column classes the user set (`rbiom::mutate()`, `column_edits()`);
#' then the samples that meet the
#' conditions, less the controls (the role's) unless the page keeps them
#' (`rbiom::subset_samples()`, `prep_keep_drop()`), which also leaves out
#' the features none of them has.
#' @return `list(biom, calls)`; `calls` is `list(select, edits, keep,
#'         drop, only)`, for the R code.
#' @noRd
prepare_samples <- function (biom, state, prep) {

  kept  <- columns_kept(biom$metadata, state[['columns']])
  if (!is.null(kept)) biom <- rbiom_select(biom, kept)
  edits <- column_edits(biom$metadata, state[['columns']])
  if (length(edits) > 0) biom <- suppressWarnings(rbiom_mutate(biom, edits))

  control <- state[['roles']][['control']]
  if (!is.null(control) && (!control[['column']] %in% biom$fields || identical(prep[['controls']], "keep"))) control <- NULL
  kd <- prep_keep_drop(prep[['samples']], control)
  if (!is.null(kd[['keep']]) || !is.null(kd[['drop']]))
    biom <- tryCatch(
      expr  = rbiom::subset_samples(biom, keep = kd[['keep']], drop = kd[['drop']]),
      error = function (e) {
        if (grepl("No samples meet", conditionMessage(e), fixed = TRUE))
          stop_user("The preparation keeps fewer than two samples. Choose other samples to keep.")
        stop_user("The samples could not be chosen: ", plain_message(e))
      })
  # The samples some roles name, on a page that is about them (`prep_only()`).
  only <- prep[['only']]
  if (length(only) > 0) {
    if (!all(names(only) %in% biom$fields)) stop_user("The columns of the project's sources and sinks are not both among its columns now. Set those roles again.")
    is_in <- Reduce(`|`, lapply(names(only), function (col) as.character(biom$metadata[[col]]) %in% only[[col]]))
    if (sum(is_in) < 2) stop_user("The preparation keeps fewer than two of the source and sink samples. Choose other samples to keep.")
    biom <- eval(call("subset_samples_of", quote(biom), prep_only_call(only)), list(biom = biom, subset_samples_of = rbiom::subset_samples), baseenv())
  }
  if (biom$n_samples < 2)
    stop_user("The preparation keeps fewer than two samples. Choose other samples to keep.")

  list(biom = biom, calls = list(select = kept, edits = edits, keep = kd[['keep']], drop = kd[['drop']], only = if (length(only) > 0) prep_only_call(only)))
}


#' The metadata columns to keep when some are to be ignored, in the
#' project's order and without `.sample` (which `rbiom::select()` always
#' keeps); `NULL` when none is ignored. When every column is ignored, none
#' is kept: `rbiom::select(biom)` leaves only the sample names. A column whose
#' name mieco could read as code (`column_unsafe()`) is never kept, whatever
#' the state says of it.
#' @noRd
columns_kept <- function (metadata, columns) {
  fields  <- setdiff(names(metadata), ".sample")
  ignored <- union(intersect(fields, names(Filter(function (k) identical(k, "ignore"), columns %||% list()))), fields[column_unsafe(fields)])
  if (length(ignored) == 0) return (NULL)
  setdiff(fields, ignored)
}


#' `rbiom::select(biom, <field>, ...)`: the fields named, as symbols.
#' @noRd
rbiom_select <- function (biom, fields) {
  eval(as.call(c(list(quote(rbiom::select), quote(biom)), lapply(fields, as.name))), list(biom = biom), baseenv())
}


#' The edits of the metadata that the column classes the user set make, as
#' `rbiom::mutate()` takes them: by column, the expression of its new
#' values. A column taken as numeric that is not, as numbers (a factor's
#' values, not its codes); one taken as categorical that is numeric or
#' logical, as a factor. (Columns to ignore are left out before, by
#' `rbiom::select()`, `columns_kept()`.)
#' @return A named list of calls, in the columns' order.
#' @noRd
column_edits <- function (metadata, columns) {
  out <- list()
  for (col in intersect(names(metadata), names(columns))) {
    if (identical(col, ".sample")) next
    kind <- columns[[col]]
    x    <- metadata[[col]]
    sym  <- as.name(col)
    if (identical(kind, "numeric") && !is.numeric(x))
      out[[col]] <- if (is.factor(x)) call("as.numeric", call("as.character", sym)) else call("as.numeric", sym)
    else if (identical(kind, "categorical") && (is.numeric(x) || is.logical(x)))
      out[[col]] <- call("factor", sym)
  }
  out
}


#' `rbiom::mutate(biom, <name> = <expression>, ...)`, the expressions given
#' as a named list of calls (`NULL` leaves a column out).
#' @noRd
rbiom_mutate <- function (biom, edits) {
  eval(as.call(c(list(quote(rbiom::mutate), quote(biom)), edits)), list(biom = biom), baseenv())
}


#' The columns a page makes from the project's roles (`role_columns()`),
#' as `rbiom::mutate()` makes them: a flag, `TRUE` where the role's column
#' holds one of the role's values; or those values, `NA` elsewhere; and a
#' column put in order for a step (`order_columns()`), an ordered factor.
#' @return A named list of calls, for `rbiom_mutate()` and the R code.
#' @noRd
role_edits <- function (made) {
  out <- list()
  for (name in names(made)) {
    m   <- made[[name]]
    sym <- as.name(m[['column']])
    lv  <- as.character(unlist(m[['levels']]))
    out[[name]] <- if (identical(m[['made']], "flag")) call("%in%", sym, lv)
                   else if (identical(m[['made']], "order")) call("factor", sym, levels = lv, ordered = TRUE)
                   else call("factor", call("ifelse", call("%in%", sym, lv), call("as.character", sym), NA), levels = lv)
  }
  out
}


#______________________________________________________________________________
#' Call a function, keeping its warnings and messages, and its error as a
#' message rather than raising it, so that what happened can be cached and
#' reported. What mieco chose for an argument given `"auto"` (a condition
#' of class `mieco_auto`: `fn`, `arg`, `value`, `message`) is no warning:
#' it is kept apart (`auto`), each report once.
#' @return `list(value, warnings, auto, error)`; with an error, also
#'         `input` (was it mieco's input error, a setting to change?) and
#'         `arg` (the argument it is about, if mieco said).
#' @noRd
run_captured <- function (fn) {

  warnings <- character(0)
  auto     <- list()

  value <- tryCatch(
    expr = withCallingHandlers(
      expr    = fn(),
      warning = function (w) {
        warnings <<- c(warnings, plain_message(w))
        invokeRestart("muffleWarning")
      },
      message = function (m) {
        if (inherits(m, "mieco_auto")) {
          said <- list(fn = m[['fn']], arg = m[['arg']], value = m[['value']], columns = m[['columns']], message = plain_message(m))
          if (!any(vapply(auto, identical, logical(1), said))) auto[[length(auto) + 1L]] <<- said
        }
        else if (!inherits(m, "mieco_plot_note")) warnings <<- c(warnings, plain_message(m))
        invokeRestart("muffleMessage")
      }),
    # An error for the user (atima's own) is raised again, not kept: in the
    # one handler, since a handler after it would catch it again. So is an
    # argument that mieco was not given (`mieco_args()`).
    error = function (e) {
      if (inherits(e, c("atima_http_error", "atima_refused"))) stop(e)
      structure(class = "captured_error", list(
        message = step_failure(e),
        input   = inherits(e, "mieco_input_error"),
        arg     = if (is_scalar_character(e[['arg']])) e[['arg']] ))
    })

  if (inherits(value, "captured_error"))
    return (list(value = NULL, warnings = warnings, auto = auto, error = value[['message']], input = value[['input']], arg = value[['arg']]))

  list(value = value, warnings = warnings, auto = auto, error = NULL)
}


#' What mieco chose for a step's arguments given `"auto"`, for the page:
#' each report with its step, the control's label (the step's, else
#' atima's) and the value in words, and mieco's reason, the part of its
#' sentence after the value ("n_folds = 2: the smallest class has 2
#' samples." -> "the smallest class has 2 samples"); a report of the
#' columns mieco left out is its sentence alone.
#' @param name  The step's name, or `"plot"`.
#' @param fn    The function that made the reports.
#' @param auto  From `run_captured()`.
#' @return A list of `list(step, arg, label, value, reason, message)`.
#' @noRd
auto_reports <- function (def, name, fn, auto) {
  lapply(auto, function (a) {
    arg    <- as.character(a[['arg']] %||% "")[1]
    msg    <- as.character(a[['message']] %||% "")[1]
    reason <- if (grepl(":", msg, fixed = TRUE)) sub("^[^:]*:\\s*", "", msg) else ""
    # A report of columns left out ("Left out 3 columns with one value or
    # none: Kind, Site, e.") is its own sentence, not a value and a reason.
    if (length(a[['columns']]) > 0)
      return (list(step = name, arg = arg, label = "", value = "", reason = sub("[.]$", "", msg), message = msg))
    list(
      step    = name,
      arg     = arg,
      label   = def[['chain']][[name]][['labels']][[arg]] %||% param_label(arg, a[['fn']] %||% fn),
      value   = auto_value(a[['value']]),
      reason  = sub("[.]$", "", reason),
      message = msg )
  })
}


#' A value mieco chose, in a few words for a control ("auto: 1-7"): a
#' run of whole numbers as its ends, named values as "name: value", and a
#' long list as its first two and its last.
#' @noRd
auto_value <- function (v) {
  v <- unlist(v)
  if (length(v) == 0) return ("")
  if (is.numeric(v) && length(v) > 2 && all(v == round(v)) && all(diff(v) == 1))
    return (sprintf("%s\u2013%s", format(v[[1]]), format(v[[length(v)]])))
  text <- vapply(v, function (x) format(x, trim = TRUE), "", USE.NAMES = FALSE)
  if (!is.null(names(v)) && all(nzchar(names(v)))) text <- paste0(names(v), ": ", text)
  if (length(text) > 4) text <- c(text[1:2], "\u2026", text[[length(text)]])
  paste(text, collapse = ", ")
}


#' A cache key: a prefix and the hash of some values.
#' @noRd
hash_key <- function (prefix, values) {
  paste0(prefix, "_", substr(as.character(sha256(serialize(values, NULL, version = 3L))), 1, 32))
}


#______________________________________________________________________________
#' The plot a result is drawn with: the one asked for, if the result has it;
#' else the result's own first (`attr(x, ".mieco")$plots`, which can depend
#' on the result, such as an UpSet plot before a Venn diagram for many
#' groups, or on the method, such as the scatter plot of a correlation test
#' where a function's description lists the box plot of its other tests),
#' with the arguments of the one asked for that it also takes. This is the
#' one fallback: the page follows the plot the response names.
#'
#' @param plot  From `check_plot()`.
#' @param fn    The function that made the result (for its kind, when the
#'              result does not name its own).
#' @return The plot, as `check_plot()` gives it; with attribute `note` when
#'         the plot asked for by name could not be drawn.
#' @noRd
result_plot <- function (plot, result, fn) {

  own <- result_types(result)
  if (length(own) == 0 || identical(plot[['type']], own[[1]]) || (isTRUE(plot[['chosen']]) && plot[['type']] %in% own))
    return (plot)

  type    <- own[[1]]
  plot_fn <- paste0("plot_", type)
  kinds   <- mieco_entry(plot_fn)[['kinds']]
  kind    <- intersect(c(as.character(unlist(attr(result, ".mieco")[['kind']])), unlist(mieco_entry(fn)[['returns']][['kind']])), names(kinds))
  if (length(kind) == 0) return (plot)
  offered <- c(names(offered_params(kinds[[kind[[1]]]][['args']])), if (!is.null(split_info_of(result))) split_arg_names(kinds[[kind[[1]]]][['split']][['args']]))

  out <- utils::modifyList(plot, list(type = type, fn = plot_fn, kind = kind[[1]]))
  out['args'] <- list(plot[['args']][intersect(names(plot[['args']]), offered)])
  out['columns'] <- list(plot[['columns']][intersect(names(plot[['columns']]), names(out[['args']]))])
  if (isTRUE(plot[['chosen']]))
    attr(out, "note") <- sprintf("This result has no %s plot, so it is drawn as %s.", plot[['type']], type)
  out
}


#' A plot asked for by name that its result cannot have, where another
#' figure in its place (`result_plot()`) would hide what to change: what to
#' change, as a need (the owner's rule for controls that cannot make the
#' figure asked for).
#'
#'  * A ROC or precision-recall curve of a model that predicts a number: a
#'    random forest of a number (`type` "regression") or a lasso of a number
#'    (`family` "gaussian") has none.
#'  * A Venn diagram of a hierarchical partitioning of more than four sets
#'    (`varpart_hierarchical()`, whose single set of several columns is a
#'    set for each column).
#'  * Either plot of a scan of RMT cutoffs at which no cutoff left enough
#'    features to test (`assoc_rmt()` of a few features): there is nothing
#'    to draw, and more features (a finer rank, a looser filter) would give
#'    something.
#'  * A box plot of stochasticity ratios made without comparing the groups
#'    (`stochasticity_ratio(compare = FALSE)`): its boxes are the bootstrap
#'    values, which only the comparison makes.
#'
#'  * The null distribution of a co-inertia analysis run without
#'    permutations (`coinertia(permutations = 0)`).
#' @param shown  The step's controls, so that the control to change is named
#'               when it is one of them.
#' @return `list(param, message)` for `need_entry()`, or `NULL`.
#' @noRd
plot_need <- function (plot, result, shown = character(0)) {
  type  <- plot[['type']]
  own   <- as.character(unlist(attr(result, ".mieco")[['plots']]))
  kinds <- as.character(unlist(attr(result, ".mieco")[['kind']]))

  if ("assoc_rmt" %in% kinds && is.data.frame(result) && all(is.na(result[['p_poisson']])))
    return (list(param = NULL, message = paste(
      "No cutoff of the associations left enough features linked to test (11), so the scan has nothing to draw.",
      "Use more features: a finer rank, or a looser filter of the taxa, in the Preparation") ))

  if (!isTRUE(plot[['chosen']]) || !is_scalar_character(type) || type %in% own) return (NULL)

  curves <- c(roc = "ROC curves", pr = "Precision-recall curves")
  if (type %in% names(curves) &&
      (identical(attr(result, "type"), "regression") || identical(attr(result, "family"), "gaussian")))
    return (list(
      param   = if ("y" %in% shown) "y",
      message = sprintf("%s are drawn for an outcome of groups, and this model predicts a number. Choose a column of groups, or another figure", curves[[type]]) ))

  if (identical(type, "venn") && "varpart_hierarchical" %in% kinds && is.data.frame(result) && nrow(result) > 4)
    return (list(
      param   = if ("sets" %in% shown) "sets",
      message = sprintf("A Venn diagram is drawn for two to four sets, and these are %d (a set of several columns alone is a set for each). Choose at most four sets, or the bar chart", nrow(result)) ))

  if (identical(type, "box") && "stochasticity_ratio" %in% kinds && is.null(attr(result, "bootstrap_values")))
    return (list(
      param   = if ("compare" %in% shown) "compare",
      message = "The box plot shows each group's bootstrap values, which are made only when the groups are compared. Turn on Compare, or choose the bar chart" ))

  if (identical(type, "null") && "coinertia" %in% kinds && is.null(result[['test']]))
    return (list(
      param   = if ("permutations" %in% shown) "permutations",
      message = "The null plot shows the RV coefficients of permuted samples, and Permutations is 0. Set Permutations above 0 (999 is usual), or choose the scatter plot" ))

  NULL
}


#' The plots a result has, in the order of its tabs, its default first:
#' mieco's order, but LEfSe's cladogram (a result tested on every clade,
#' `lefse(taxonomy = )`) before its bars, as LEfSe draws it first.
#' @noRd
result_types <- function (result) {
  own <- as.character(unlist(attr(result, ".mieco")[['plots']]))
  if ("tree" %in% own && "lefse" %in% as.character(unlist(attr(result, ".mieco")[['kind']])))
    own <- c("tree", setdiff(own, "tree"))
  own
}


# The plots that draw a numeric column's colors by a gradient's name
# (`col = "roma"`): those mieco's other plots take are colors by group.
gradient_plots <- c("plot_scatter")


#' The plot's colors: given by the page (a color for each group, by name,
#' "this page only"), or, where the plot takes `col` and is colored by
#' a categorical column with colors of its own, the project's
#' (`plot_group_colors()`), as the Sample metadata page sets them.
#' @param step_args  The drawn step's arguments, whose `groups` color its
#'                   result's plots when the plot names none.
#' @noRd
with_group_colors <- function (plot, metadata, step_args, colors) {
  kind <- mieco_entry(plot[['fn']])[['kinds']][[plot[['kind']]]]
  if (!"col" %in% vapply(kind[['args']], `[[`, "", "name")) return (plot)
  # Colours and symbols switched (`R/aesthetics.R`).
  if (!is.null(aes <- plot[['aes']])) plot <- with_aesthetics(plot, aes, metadata, step_args, colors)
  if (!is.null(aes) && !isTRUE(aes[['colors']])) return (plot)
  # A colour gradient (a heat map's) is chosen by name, not by group.
  if (identical(Find(function (a) identical(a[['name']], "col"), kind[['args']])[['from']], "gradients")) return (plot)
  given <- plot[['args']][['col']]
  if (is.list(given)) {
    plot[['args']][['col']] <- vapply(given, function (v) as.character(v)[[1]], "")
    return (plot)
  }
  if (!is.null(given)) return (plot)
  col <- plot[['args']][['groups']] %||% step_args[['groups']]
  if (!is_scalar_character(col) || !col %in% names(metadata)) return (plot)
  # A numeric field's gradient, where the plot draws one by name.
  if (is.numeric(metadata[[col]])) {
    grad <- field_gradient(colors, col)
    if (!is.null(grad) && plot[['fn']] %in% gradient_plots) plot[['args']][['col']] <- grad
    return (plot)
  }
  own <- plot_group_colors(colors, col, metadata[[col]])
  if (!is.null(own)) plot[['args']][['col']] <- own
  plot
}


#' The choices of plot arguments that are in the result, for the browser's
#' controls of its plots, by argument: the values of a column of the
#' result's table (mieco's `choices_in`: simper's pairs, a model's
#' covariates, the metrics of `alpha_test()`; or the column's place in it, for
#' one that the data name) or of another part of it (`choices_part`: iCAMP's
#' groups, of its bins; the levels of a split result, for its `panels`); its
#' columns but some (`choices_not`: the indices of `niche_breadth()`); or the
#' names of one of its attributes (`choices_attr`: the settings
#' `da_sensitivity()` varied).
#' @param types  The result's plot types.
#' @return A named list of vectors; empty where none of its plots has one.
#' @noRd
result_choices <- function (x, types) {
  kinds <- as.character(unlist(attr(x, ".mieco")[['kind']]))
  out   <- structure(list(), names = character(0))
  dfs   <- list()
  for (type in types) {
    entry <- mieco_entry(paste0("plot_", type))[['kinds']]
    kind  <- intersect(kinds, names(entry))
    if (length(kind) == 0) next
    of <- entry[[kind[[1]]]]
    for (a in c(of[['args']], if (!is.null(split_info_of(x))) of[['split']][['args']])) {
      if (!is.null(out[[a[['name']]]])) next
      if (!is.null(at <- a[['choices_attr']])) {
        got <- names(attr(x, at, exact = TRUE))
        if (length(got) > 0) out[[a[['name']]]] <- as.character(got)
        next
      }
      col <- a[['choices_in']]
      if (is.null(col) && is.null(a[['choices_not']])) next
      part <- a[['choices_part']] %||% ""   # "" is the result's own table
      if (is.null(dfs[[paste0(".", part)]]))
        dfs[[paste0(".", part)]] <- tryCatch(if (nzchar(part)) as.data.frame(x, part = part) else as.data.frame(x), error = function (e) data.frame())
      df <- dfs[[paste0(".", part)]]
      if (is.null(col)) { if (ncol(df) > 0) out[[a[['name']]]] <- setdiff(names(df), unlist(a[['choices_not']])); next }
      if (is.numeric(col)) col <- names(df)[col]
      if (!isTRUE(col %in% names(df))) next
      values <- unique(df[[col]][!is.na(df[[col]])])
      # (Of thousands of features, those of the page's rank are offered
      # instead, which the browser has.)
      if (identical(a[['type']], "features") && length(values) > choices_most) next
      out[[a[['name']]]] <- if (is.numeric(values)) values else as.character(values)
    }
  }
  out
}


# The most features of a result that are listed with it.
choices_most <- 2000L


#' Does a plot function take the metadata, for the kind of result drawn?
#' @noRd
plot_takes_data <- function (plot) {
  args <- if (is.null(plot[['kind']])) mieco_entry(plot[['fn']])[['params']]   # a drawing step's
          else mieco_entry(plot[['fn']])[['kinds']][[plot[['kind']]]][['args']]
  any(vapply(args, function (a) identical(a[['name']], "data"), logical(1)))
}


#' Draw a plot of a result to a file in the session's temporary directory.
#' The file's name is a hash of the result's key, the plot and the image
#' settings, so the same figure is drawn once.
#'
#' @param cache  For a drawing step (`draws_itself()`): the worker's cache,
#'               where what the plot function returns is kept with its
#'               warnings, under the step's key, so that a figure that is
#'               not drawn again still has its result.
#' @param cpus   For a drawing step: the threads it may use.
#' @param biom   The prepared rbiom object: the plot's `data`, and where
#'               the columns and the taxonomy the plot is given come from.
#' @param rank   The rank the prepared features were summed to, or `NULL`,
#'               for an argument given each feature's group at a rank
#'               (`rank_args()`, `feature_groups_value()`).
#' @param keep   Keep what the plot function returns, with its warnings and
#'               what it chose for arguments given "auto": for a drawing
#'               step, whose result it is; and for a plot that returns a
#'               table of its own (`figure_tables`). Else only the warnings and
#'               those choices are kept, under the plot's own key.
#' @param surface  Contours to draw over the figure (`ord_surface()`), or `NULL`.
#' @return `list(file, warnings, auto, value)`: the file's name in
#'         `out_dir`, the plot's warnings and its reports of what mieco
#'         chose (`run_captured()`), and, with `keep`, what the plot
#'         function returned.
#' @noRd
draw_page_plot <- function (out_dir, key, result, plot, biom, image, cache = NULL, cpus = NULL, rank = NULL, keep = TRUE, surface = NULL) {

  name  <- paste0(hash_key("fig", list(key, plot, image, figure_font())), ".", image[['format']])
  path  <- file.path(out_dir, name)
  vkey  <- hash_key("drawn", if (keep) list(key) else list(key, plot))
  keep  <- keep || plot[['fn']] %in% names(figure_tables)
  if (file.exists(path) && file.size(path) > 0) {
    if (is.null(cache)) return (list(file = name, warnings = character(0)))
    kept <- cache_get(cache, vkey)
    if (!is.null(kept)) return (list(file = name, warnings = kept[['warnings']], auto = kept[['auto']], value = kept[['value']]))
  }

  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  args <- c(list(result), plot[['args']])
  if (plot_takes_data(plot)) args[['data']] <- biom
  for (arg in names(plot[['columns']])) {
    cl          <- plot[['columns']][[arg]]
    args[[arg]] <- if (!is.null(cl[['rank']])) feature_groups_value(result, biom, cl[['rank']], rank)
                   else if (isTRUE(cl[['frame']])) biom$metadata[cl[['of']]] else rbiom::pull(biom, cl[['of']])
  }
  if (!is.null(cpus) && "cpus" %in% names(formals(getExportedValue("mieco", plot[['fn']])))) args[['cpus']] <- cpus

  value <- NULL
  out   <- run_captured(function () draw_figure(path, image, function () {
    value <<- mieco_call(plot[['fn']], args, columns_known(biom$metadata), made = c("data", "arrows", names(plot[['columns']])))
    if (!is.null(surface)) mieco::plot_contour(surface, add = TRUE, labcex = plot[['contours']][['labcex']])
    invisible(NULL)
  }))

  if (!is.null(out[['error']])) {
    unlink(path)
    if (isTRUE(out[['input']]))
      stop(needs_condition(list(list(param = if (isTRUE(out[['arg']] %in% c(names(plot[['args']]), plot_shown(plot)))) out[['arg']], message = score_tests_words(out[['error']])))))
    stop_user("The plot could not be drawn: ", out[['error']])
  }

  if (!is.null(cache)) cache_put(cache, vkey, list(value = if (keep) value, warnings = out[['warnings']], auto = out[['auto']]))
  list(file = name, warnings = out[['warnings']], auto = out[['auto']], value = value)
}


# The plots that can return a table of the figure, not the result they were
# given, and what the page calls it.
figure_tables <- list(plot_venn = "Areas of the regions")


#' The table of a figure that says how faithful it is: of each region of a Venn
#' diagram with areas in proportion, its value, its area and the difference.
#' mieco's areas are rounded: to four significant digits, and a difference too
#' small to see is none.
#' @param value  What the plot function returned: the result itself (a fixed
#'               layout), or its table.
#' @return `list(title, df)`, or `NULL`.
#' @noRd
figure_frame <- function (plot, value) {
  title <- figure_tables[[plot[['fn']]]]
  if (is.null(title) || !is.data.frame(value) || inherits(value, "mieco")) return (NULL)
  df     <- data.frame(unclass(value)[names(value)], stringsAsFactors = FALSE, check.names = FALSE)
  seen   <- function (v, digits) signif(ifelse(abs(v) < 1e-5 * sum(df[['area']]), 0, v), digits)
  df[['residual']]     <- seen(df[['residual']], 3)
  df[['area']]         <- signif(df[['area']], 4)
  df[['region_error']] <- round(df[['region_error']], 4)
  list(title = title, df = df)
}


#' The controls of a plot of a result: a need of one of them points at it,
#' given or not (the `group` that a split neutral model's figure asks for).
#' @noRd
plot_shown <- function (plot) {
  if (is.null(plot[['kind']])) return (character(0))
  names(offered_params(mieco_entry(plot[['fn']])[['kinds']][[plot[['kind']]]][['args']], fn = plot[['fn']]))
}


#' Each feature's group at a rank of the taxonomy, for a plot's argument
#' that names one (`feature_groups`), as the R code gives it
#' (`feature_groups_code()`): the rank's name, where the plot draws the
#' rbiom object itself, whose taxonomy mieco reads; else the rank of each
#' of the table's features, looked up in the object's taxonomy by the
#' features' names (their names at the rank the table was summed to, or the
#' OTUs'). A feature not in the taxonomy, or with no name at the rank, is
#' `NA`, which mieco groups as "Unassigned".
#' @param x     What the plot draws.
#' @param of    The rank asked for.
#' @param rank  The rank the table was summed to, or `NULL`.
#' @noRd
feature_groups_value <- function (x, biom, of, rank = NULL) {
  if (inherits(x, "rbiom")) return (of)
  tax <- biom$taxonomy
  as.character(tax[[of]])[match(colnames(x), tax[[rank %||% ".otu"]])]
}


#______________________________________________________________________________
#' What a result is called: mieco's title (every result has one; where its
#' function gives none, it is the method's name), else, for a drawing step,
#' whose `x` is what it draws and names nothing, the step's title or the
#' page's label.
#' @param drawing  Is it a drawing step (`draws_itself()`)?
#' @noRd
result_title <- function (def, name, x, drawing = FALSE) {
  if (!drawing) {
    title <- attr(x, ".mieco")[['title']]
    if (is_scalar_character(title) && nzchar(title)) return (title)
  }
  def[['chain']][[name]][['title']] %||% (if (drawing || identical(name, def[['result']])) def[['label']]) %||% name
}


#' The tables of a drawn step's result (`step(table)`): one, of the whole
#' result (its first part, for a result of several); one for each part
#' named, called after the part (a random forest's "importance" and
#' "performance"); or none. A part of a step's own result is named in its
#' title ("Volatility: means"); the part of what a drawing step's plot
#' function returns is the figure's data, and takes the step's title.
#' @noRd
step_tables <- function (name, step, x, title, drawing = FALSE) {
  lapply(step_frames(step, x, title, drawing), function (f) table_json(name, f[['title']], f[['df']]))
}


#' The whole tables of a step's result, for a download: `list(title, df)`
#' for each table `step_tables()` shows. A part named that this result does
#' not have is left out (the curves of a random forest of a number, the
#' comparisons of distance decay without groups): which parts a result has
#' can depend on its arguments, as its plots do.
#' @noRd
step_frames <- function (step, x, title, drawing = FALSE) {
  c(step_part_frames(step, x, title, drawing), step_attr_frames(step, x, title))
}


#' The tables of a step's result itself, or of its parts: see
#' `step_frames()`.
#' @noRd
step_part_frames <- function (step, x, title, drawing = FALSE) {
  parts <- step[['table_by']][[as.character(attr(x, "method", exact = TRUE) %||% "")[1]]] %||% step[['table']]
  if (isFALSE(parts)) return (list())
  if (is.null(parts)) return (list(list(title = title, df = result_frame(x))))
  if (inherits(x, "mieco")) {
    # A result of no parts (`varpart()`'s, where the step's other function
    # has them) is one table.
    has <- mieco::result_parts(x)
    if (length(has) == 0) return (list(list(title = title, df = result_frame(x))))
    parts <- intersect(parts, has)
  }
  lapply(parts, function (part) list(df = result_frame(x, part),
    title = if (drawing && length(parts) == 1) title else paste0(title, ": ", gsub("_", " ", part, fixed = TRUE)) ))
}


#' The tables of a step's result's attributes (`step(attrs)`), those it
#' has: a mieco result as mieco tables it (the distances of `rpca_joint()`),
#' a matrix with a row for each of its row names (a feature of
#' `percentile_norm()`'s `kept`, with a column for each batch), a data
#' frame as it is, or one value as a table of one cell, its column named
#' by the attribute (the small-world coefficient `sigma` of
#' `assoc_network_random()`).
#' @noRd
step_attr_frames <- function (step, x, title) {
  out <- list()
  for (name in names(step[['attrs']])) {
    a <- attr(x, name, exact = TRUE)
    if (is.null(a)) next
    df <- if (is.matrix(a)) {
      d <- as.data.frame(a, stringsAsFactors = FALSE, optional = TRUE)
      if (!is.null(rownames(a))) d <- cbind(data.frame(feature = rownames(a), stringsAsFactors = FALSE), d)
      rownames(d) <- NULL
      d
    } else if (is.data.frame(a)) a
    else if (inherits(a, "mieco")) result_frame(a)
    else if (is.atomic(a) && length(a) == 1) stats::setNames(data.frame(as.vector(a)), name)
    if (is.null(df)) next
    out[[length(out) + 1]] <- list(title = paste0(title, ": ", step[['attrs']][[name]]), df = df)
  }
  out
}


#' A result as a table for the browser: see `result_frame()`.
#'
#' @param title  What the table is called; else the result's own title,
#'               else the step's name.
#' @param part   The part of the result that is the table (`step(table)`).
#' @return `list(step, title, columns, rows, n_rows)`; at most
#'         `table_max_rows` rows, and `table_max_cells` cells, are sent
#'         (`table_rows_sent()`), as JSON already (`table_rows_json()`;
#'         `table_row_list()` reads them back). The whole table, as a data
#'         frame, is `result_frame()`'s.
#' @noRd
result_table <- function (name, x, title = NULL, part = NULL) {
  table_json(name, title %||% attr(x, ".mieco")[['title']] %||% name, result_frame(x, part))
}


#' A result as a data frame: the whole of what `result_table()` shows, for
#' a download.
#'
#' A mieco result is tabled by mieco (`as.data.frame(x, part = )`): what each
#' row is about in a column (`sample`, `feature`, `item1` and `item2` for a
#' pair, so distances are a row per pair), the default part of a result of
#' several unless one is named (`result_parts()`). What a drawing step's plot
#' function returns is not a mieco result: its part is an element of the
#' list it returns. Row names that are not row numbers (a count table's
#' samples, a matrix's) become the first column. The rows of an ordination of
#' subjects (`ctf()`) are subjects, which mieco's column `sample` holds: it
#' is called `subject` here. A p-value that is only known to be below a bound
#' is written so (`bounds_shown()`).
#' @noRd
result_frame <- function (x, part = NULL) {

  if (inherits(x, "mieco")) {
    df <- tryCatch(as.data.frame(x, part = part), error = function (e) NULL)
  } else {
    if (!is.null(part)) x <- if (is.list(x) && part %in% names(x)) x[[part]] else NULL
    df <- tryCatch(as.data.frame(x, stringsAsFactors = FALSE), error = function (e) NULL)
  }
  if (is.null(df)) return (data.frame())
  if (identical(attr(x, "method", exact = TRUE), "ctf") && identical(names(df)[1], "sample") && !"subject" %in% names(df)) names(df)[1] <- "subject"

  df <- bounds_shown(df)
  rn <- attr(df, "row.names")
  if (is.character(rn)) {
    id <- if (inherits(x, "mieco")) "sample" else "name"
    df <- cbind(stats::setNames(data.frame(rn, stringsAsFactors = FALSE), id), df)
  }
  rownames(df) <- NULL
  df
}


#' A table's p-values that are 0 as what they are, below a bound: "< 0.001".
#' mieco says the bound in a column of its own (`p_value_bound` beside
#' `p_value`: a bootstrap that never reached the statistic says only that
#' the p-value is below 1 in the number of draws), which is not shown. A
#' column with such a value is text; one without stays numbers.
#' @noRd
bounds_shown <- function (df) {
  for (bound in grep("_bound$", names(df), value = TRUE)) {
    name <- sub("_bound$", "", bound)
    if (!is.numeric(df[[name]]) || !is.numeric(df[[bound]])) next
    low <- !is.na(df[[name]]) & df[[name]] <= 0
    if (any(low)) {
      said <- ifelse(is.na(df[[name]]), NA_character_, format_each(df[[name]]))
      said[low]  <- paste("<", format_each(df[[bound]][low]))
      df[[name]] <- said
    }
    df[[bound]] <- NULL
  }
  df
}


#' Numbers as text, each by itself, to six significant digits.
#' @noRd
format_each <- function (x) vapply(x, function (v) format(v, digits = 6, scientific = if (isTRUE(abs(v) >= 1e-5)) FALSE else NA), "")


#' A data frame as a table for the browser; see `result_table()`.
#' @noRd
table_json <- function (name, title, df) {

  n  <- nrow(df)
  df <- utils::head(df, table_rows_sent(df))

  list(
    step    = unbox(name),
    title   = unbox(title),
    columns = names(df),
    rows    = table_rows_json(df),
    n_rows  = unbox(n) )
}


#' A table's rows as JSON, made here in the worker and in one call: an
#' array of rows, each an array of its values (numbers to six significant
#' digits, a cell of several values as one text). It is of class `json`,
#' which the main process writes into its answer as it is
#' (`json_verbatim`, `R/response.r`).
#' @noRd
table_rows_json <- function (df) {
  df <- as.data.frame(lapply(df, function (v) {
    if (is.factor(v)) return (as.character(v))
    if (is.numeric(v)) return (signif(v, 6))
    if (is.list(v)) return (vapply(v, function (x) paste(format(x), collapse = ", "), ""))
    v
  }), stringsAsFactors = FALSE, optional = TRUE)
  toJSON(df, dataframe = "values", digits = NA, na = "null")
}


#' A table's rows as R lists, a row each: from the JSON a run makes
#' (`table_rows_json()`), or as they are.
#' @noRd
table_row_list <- function (t) {
  rows <- t[['rows']]
  if (is.character(rows) && length(rows) == 1) return (json_read(rows, vectors = FALSE))
  rows
}

# The most rows of a result table sent to the browser, and the most cells.
# Encoding each cell in the main process took about 20 microseconds a cell,
# and nobody else was answered meanwhile, so tables were cut to 5,000 cells
# (four rows of a table with a column per sample of 1,000). The worker now
# makes the rows' JSON in one call (`table_rows_json()`, a quarter of a
# second for 200,000 cells), and the main process only passes it on. A
# larger table is still sent in part; its download has every row.
table_max_rows  <- 50000L
table_max_cells <- 200000L

#' How many of a table's rows are sent to the browser.
#' @noRd
table_rows_sent <- function (df) {
  min(table_max_rows, max(1L, table_max_cells %/% max(1L, ncol(df))))
}


#' The contours of an ordination (`R/contours.R`): `ord_surface()` of a
#' column of the prepared object's metadata, cached by the ordination's key,
#' the table's and the column; mieco's errors caught as the arrows' are.
#' @return list(value) or list(error).
#' @noRd
page_contours <- function (cache, key, biom, ord, contours) {
  ckey <- hash_key("contours", list(key, contours[['y']]))
  if (!is.null(cache) && !is.null(kept <- cache_get(cache, ckey))) return (list(value = kept))
  out <- run_captured(function () mieco_call("ord_surface", list(ord, y = contours[['y']], data = biom), columns_known(biom$metadata)))
  if (!is.null(out[['error']])) return (list(error = out[['error']]))
  if (!is.null(cache)) cache_put(cache, ckey, out[['value']])
  list(value = out[['value']])
}


#' The arrows of an ordination (`R/arrows.R`): `ord_biplot()` of the
#' prepared rbiom object, summed to the rank (".otu": as it is), cached by
#' the ordination's key, the table's and the rank and transform. mieco's
#' errors are caught as a step's are (`run_captured()`): they are the
#' user's to read, not the server's.
#' @param key  What the ordination and the prepared table are keyed by.
#' @return list(value) or list(error): mieco's message.
#' @noRd
page_arrows <- function (cache, key, biom, ord, arrows) {
  make <- function () {
    tab <- if (identical(arrows[['rank']], ".otu")) biom else mieco_call("count_rollup", list(biom, feature_groups = arrows[['rank']]), character(0))
    mieco_call("ord_biplot", list(ord, tab, norm = arrows[['norm']]), character(0))
  }
  ckey <- hash_key("arrows", list(key, arrows[c("rank", "norm")]))
  if (!is.null(cache) && !is.null(kept <- cache_get(cache, ckey))) return (list(value = kept))
  out <- run_captured(make)
  if (!is.null(out[['error']])) return (list(error = out[['error']]))
  if (!is.null(cache)) cache_put(cache, ckey, out[['value']])
  list(value = out[['value']])
}


#' A plot's colours and symbols as its switches say (`R/aesthetics.R`):
#' without colours, one for every point; with symbols, one by group (the
#' page's own, else the project's, else the defaults, in the order of the
#' column's levels: mieco reads them by position); without either, no
#' legend.
#' @noRd
with_aesthetics <- function (plot, aes, metadata, step_args, colors) {
  col <- plot[['args']][['groups']] %||% step_args[['groups']]
  categorical <- is_scalar_character(col) && col %in% names(metadata) && !is.numeric(metadata[[col]])
  if (!isTRUE(aes[['colors']])) plot[['args']][['col']] <- one_color
  if (isTRUE(aes[['symbols']]) && categorical)
    plot[['args']][['pch']] <- plot_group_symbols(aes[['symbols_page']] %||% field_symbols(colors, col), metadata[[col]])
  else if (!isTRUE(aes[['symbols']]))
    plot[['args']][['pch']] <- NULL
  if (!isTRUE(aes[['colors']]) && !isTRUE(aes[['symbols']])) plot[['args']][['legend']] <- FALSE
  plot
}
