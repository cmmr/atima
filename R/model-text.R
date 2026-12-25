#______________________________________________________________________________
# What a model may say (REVAMP.md, "Models are checked, not trusted").
#
# mieco is a library for people who write R: it reads a model's text as R
# code, and R runs what a term of a model calls. `~ Age + f(Age)` calls `f`.
# On a server that would let anyone who can open a page run any code as the
# server's user. So no model reaches mieco as it was typed:
#
#  1. The text is parsed, not evaluated, and must be one expression
#     (`model_parse()`).
#  2. Every part of what was parsed is looked at (`model_checked()`), and
#     must be on a list: a column of the project, a number, an operator of a
#     model, or one of the functions of `model_functions`, each with the
#     arguments that list gives it. What is not on the list is refused;
#     there is no list of what is dangerous.
#  3. A new expression is built from the parts as they pass. The text that
#     goes on to mieco is written from that expression (`model_text()`), and
#     is read back to be sure that R reads in it what was checked.
#
# Where this is asked for, and how the other values of a request are kept
# from being read as code, is in `R/mieco-calls.R`.
#
# `inst/www/js/model.js` reads a model the same way, so that the browser can
# say what is wrong while it is typed. That is a convenience: the check here
# is the one that counts. Both are tested on the same models
# (`tests/testthat/fixtures/models.json`).
#______________________________________________________________________________


# Limits on what is read at all. The parser and R's own reading of a model
# take time and memory that grow with these (`a * b * c ...` has 2^n terms).
# `columns` and `smooths` are what a page can fit: the columns of the model's
# matrix, as far as they can be told from the model and the groups of the
# columns in it, and the coefficients of its smooth terms, which take the
# square of their number for every sample (`model_size()`): 400 take about 20
# seconds, and 600 the minute that a job has.
model_most <- list(chars = 10000L, nodes = 2000L, depth = 40L, terms = 1000, columns = 10000, smooths = 400)


# What may stand before the `~`: a word for what is modelled. mieco gives it
# no meaning; the examples in its help have it.
model_left <- c("dm", "dist", "counts", "alpha", "x", "y")


# The functions a model may use, with the arguments of each: those by
# position, in R's order, then what more values without a name there may be
# (`dots`). Each argument has a kind (`model_arg()`):
#
#   value    numbers worked out from columns: columns, numbers, the
#            operators between values and the functions here that give values
#   test     a value, or a comparison of values, or of a column with text
#            (`Age > 40`, `Site %in% c("gut", "skin")`)
#   column   one column
#   terms    terms, as a model has them
#   flag     TRUE or FALSE
#   number   a number;                 numbers  one or more, in c()
#   count    a whole number, with its `min` and `max`; `counts`, in c()
#   orders   the orders of a smooth and its penalty: numbers from -10 to 10
#   word     one of `of`;              words    one or more, in c()
#   values   text, numbers, or TRUE and FALSE, in c() (levels)
#
# They are all functions of base R, stats, splines and mgcv that only
# compute. Those that take a function, an expression or text to run are not
# here and must not be added; nor are arguments like that of a function that
# is (`xt` of `s()`).
model_functions <- local({

  one     <- function (...) list(args = list(x = "value", ...))
  smooths <- c("tp", "ts", "cr", "cs", "cc", "ps", "cp", "bs", "ds", "gp", "re", "fs", "sz", "ad", "sos")
  count   <- function (min, max, kind = "count") list(kind = kind, min = min, max = max)
  words   <- function (of, kind = "words") list(kind = kind, of = of)

  smooth <- list(args = list(k = count(-1, 200), fx = "flag", bs = words(smooths, "word"), m = "orders", by = "column", id = "number", sp = "numbers", pc = "numbers"),
                 dots = "value", named = TRUE)
  tensor <- list(args = list(k = count(-1, 200, "counts"), bs = words(smooths), m = "orders", d = count(1, 5, "counts"), by = "column",
                             fx = "flag", np = "flag", id = "number", sp = "numbers", pc = "numbers"),
                 dots = "value", named = TRUE)
  full   <- tensor
  full[["args"]] <- c(tensor[["args"]][setdiff(names(tensor[["args"]]), c("fx", "np", "pc"))], list(full = "flag"))

  list(
    # The terms mieco reads itself.
    Condition = list(args = list(), dots = "terms"),
    # Values.
    log   = one(base = "number"), log2 = one(), log10 = one(), log1p = one(), exp = one(), sqrt = one(), abs = one(),
    expm1 = one(), sin = one(), cos = one(), tanh = one(), sign = one(),
    round = one(digits = count(-10, 15)), floor = one(), ceiling = one(),
    scale = one(center = "flag", scale = "flag"),
    I     = list(args = list(x = "test")),
    offset = list(args = list(object = "value")),
    cbind = list(args = list(), dots = "value"),
    # Curves.
    poly  = one(degree = count(1, 10), raw = "flag"),
    ns    = one(df = count(1, 50), knots = "numbers", intercept = "flag", Boundary.knots = "numbers"),
    bs    = one(df = count(1, 50), knots = "numbers", degree = count(1, 10), intercept = "flag", Boundary.knots = "numbers"),
    s     = smooth, te = tensor, ti = tensor, t2 = full,
    # Groups.
    factor     = list(args = list(x = "test", levels = "values", labels = "values", ordered = "flag")),
    ordered    = one(levels = "values", labels = "values"),
    as.factor  = list(args = list(x = "test")), as.numeric = list(args = list(x = "test")), as.integer = list(args = list(x = "test")),
    as.character = one(), droplevels = one(),
    relevel    = one(ref = "values"),
    interaction = list(args = list(drop = "flag"), dots = "value", named = TRUE) )
})

# (`factor()`'s fourth argument in R is `exclude`, which is not one here.)
model_named_only <- list(factor = "ordered")

# Functions of packages that R does not look in by itself are written with
# their package, as mieco's own models have them; mieco finds mgcv's.
model_packages <- list(ns = "splines", bs = "splines")

# The package a function may be given with (`stats::poly()`): its own.
# `Condition()` is mieco's word and no function.
model_prefixed <- local({
  of <- c(list(ns = "splines", bs = "splines", s = "mgcv", te = "mgcv", ti = "mgcv", t2 = "mgcv"),
          list(poly = "stats", relevel = "stats", offset = "stats"))
  c(of, stats::setNames(rep(list("base"), length(model_functions) - length(of) - 1L), setdiff(names(model_functions), c(names(of), "Condition"))))
})

# The operators between terms, those between values, and those of a
# comparison. (Not `|`: mieco takes one anywhere in a term for a random
# effect.)
model_operators <- list(
  terms  = c("+", "-", ":", "*", "/", "^", "%in%"),
  values = c("+", "-", "*", "/", "^", "%%", "%/%"),
  tests  = c("<", ">", "<=", ">=", "==", "!=", "&") )

# The most columns of one `interaction()`: it has a level for every
# combination.
model_most_interaction <- 4L


#______________________________________________________________________________
#' Refuse a model, saying what in it cannot be used and what can.
#' @param ...    What is wrong, as a sentence without its full stop.
#' @param rules  Say what a model may have?
#' @param code   Was it more than a slip of the pen: something R would run?
#'               The server's log notes those (`log_refused()`).
#' @noRd
model_refuse <- function (..., rules = TRUE, code = rules) {
  said <- paste0(...)
  stop(structure(class = c("atima_model_error", "error", "condition"), list(
    message = if (rules) paste0(said, ". ", model_rules()) else said, call = NULL,
    said = said, rules = if (rules) model_rules(), code = isTRUE(code) )))
}

#' What a model may have, in a sentence.
#' @noRd
model_rules <- function () {
  paste0("A model can use the project's columns, + - : * / ^ %in%, random effects such as (1 | subject), comparisons inside I() such as I(age > 40), and these functions: ",
         paste0(names(model_functions), "()", collapse = ", "))
}

#' Part of a model for a message, cut to size. Control characters go, and
#' so do the backticks, which `need_labelled()` reads as an argument's.
#' @noRd
model_said <- function (e) {
  # (R cannot write out what is nested thousands deep.)
  text <- if (is.character(e)) e else tryCatch(paste(deparse(e, width.cutoff = 60L, nlines = 2L), collapse = " "), error = function (e) "...")
  log_truncate(gsub("[[:cntrl:]`]+", " ", text), 60L)
}


#______________________________________________________________________________
#' A model given as text, as an expression, `~ ...`: parsed and not
#' evaluated. Text without a `~` is what comes after it; the name of a
#' column alone is that column, as mieco has it. Text from Windows has its
#' lines end in two characters, of which R reads one.
#' @noRd
model_parse <- function (text, columns) {

  if (!is_scalar_character(text) || is.na(text)) model_refuse("A model is one line of text, such as ~ treatment + age", rules = FALSE)
  text <- gsub("\r\n?", "\n", enc2utf8(text), useBytes = TRUE)
  Encoding(text) <- "UTF-8"
  if (!validUTF8(text) || grepl("[\001-\010\013\014\016-\037\177]", text, perl = TRUE)) model_refuse("The model has characters that are not text", rules = FALSE)
  if (nchar(text) > model_most[["chars"]])
    model_refuse(sprintf("The model is longer than %s characters", format(model_most[["chars"]], big.mark = ",")), rules = FALSE)
  if (!nzchar(trimws(text))) model_refuse("The model is empty", rules = FALSE)

  if (text %in% columns) return (call("~", as.name(text)))

  x <- tryCatch(suppressWarnings(parse(text = text, keep.source = FALSE, encoding = "UTF-8")), error = function (e) NULL)
  if (is.null(x))
    model_refuse("This is not a model that can be read: ", model_said(text), ". A model is written such as ~ treatment + age",
                 model_hint(text, columns), rules = FALSE)
  if (length(x) != 1) model_refuse("A model is one expression, and this has ", length(x), code = TRUE)
  x <- x[[1]]
  if (is.call(x) && identical(x[[1]], quote(`~`))) x else call("~", x)
}


#' For a model that cannot be read: a column in it whose name must be in
#' backticks, if there is one.
#' @noRd
model_hint <- function (text, columns) {
  odd  <- columns[make.names(columns) != columns]
  bare <- gsub("`[^`]*`", " ", text)
  odd  <- odd[vapply(odd, grepl, logical(1), x = bare, fixed = TRUE)]
  if (length(odd) == 0) return ("")
  sprintf(". Write a column whose name is not a plain word in backticks: %s", model_name(odd[[which.max(nchar(odd))]]))
}

#' A column's name as R code writes it.
#' @noRd
model_name <- function (name) paste(deparse(as.name(name), backtick = TRUE), collapse = "")


#______________________________________________________________________________
#' Check an expression made by `model_parse()`, part by part.
#'
#' @param x        A call of `~`.
#' @param columns  The names of the columns a model may use, with how many
#'                 groups each has as the attribute `groups` where that is known,
#'                 and more (`columns_known()`).
#' @param known    Are they the columns? `FALSE` is for `model_looked()` alone.
#' @return The expression, built again from the parts that were checked.
#' @noRd
model_checked <- function (x, columns, known = TRUE) {

  stopifnot(is.character(columns))

  nodes  <- 0L
  is_gap <- function (e) is.symbol(e) && !nzchar(as.character(e))   # `f(, 1)`

  enter <- function (depth) {
    nodes <<- nodes + 1L
    if (nodes > model_most[["nodes"]]) model_refuse("The model has too many parts", rules = FALSE, code = TRUE)
    if (depth > model_most[["depth"]]) model_refuse("The model has too many brackets inside each other", rules = FALSE, code = TRUE)
  }

  # What a call calls: the name of a plain function, else `NULL`. A function
  # of `model_prefixed` may have its package before it.
  head_of <- function (e) {
    h <- e[[1]]
    if (is.symbol(h)) return (as.character(h))
    for (f in names(model_prefixed))
      if (identical(h, call("::", as.name(model_prefixed[[f]]), as.name(f)))) return (f)
    NULL
  }

  refuse_call <- function (e) {
    h <- e[[1]]
    if (!is.symbol(h)) model_refuse("`", model_said(h), "` cannot be called in a model here")
    f <- as.character(h)
    if (grepl("^[A-Za-z.][A-Za-z0-9._]*$", f) && !f %in% c("if", "for", "while", "repeat", "function"))
      model_refuse("`", model_said(f), "()` cannot be used in a model here")
    model_refuse("'", model_said(f), "' cannot be used in a model here", if (nchar(model_said(e)) < 60) paste0(" (", model_said(e), ")"))
  }

  column <- function (e, depth) {
    enter(depth)
    if (!is.symbol(e) || is_gap(e)) model_refuse("`", model_said(e), "` stands where a model here takes one column")
    name <- as.character(e)
    # Whatever the list says: this is where a name goes into a model.
    if (column_unsafe(name)) model_refuse("The name '", model_said(name), "' cannot be used in a model: ", column_unsafe_why, rules = FALSE, code = TRUE)
    if (known && !name %in% columns)
      model_refuse("The project has no column '", model_said(name), "' to use in a model", model_hint(name, columns), code = FALSE, rules = FALSE)
    as.name(name)
  }

  number <- function (e) {
    sign <- 1
    if (is.call(e) && length(e) == 2 && identical(e[[1]], quote(`-`))) { sign <- -1; e <- e[[2]] }
    if (!is.numeric(e) || length(e) != 1 || !is.finite(e)) return (NULL)
    v <- if (is.integer(e)) as.integer(e) else as.numeric(e)
    if (sign < 0) call("-", v) else v
  }
  number_of <- function (v) if (is.call(v)) -v[[2]] else v

  # Text, but none that could be taken for a model.
  word_of <- function (e) {
    if (!is.character(e) || length(e) != 1 || is.na(e)) return (NULL)
    if (grepl("~", e, fixed = TRUE)) model_refuse("The text '", model_said(e), "' has a ~ in it, which text in a model cannot have", rules = FALSE, code = TRUE)
    as.character(e)
  }

  truth <- function (e) if (isTRUE(e) || isFALSE(e)) e

  # Whole numbers from one to another, as `1:3`: no more than a thousand.
  range_of <- function (e) {
    if (!is.call(e) || length(e) != 3 || !identical(e[[1]], quote(`:`)) || !is.null(names(e))) return (NULL)
    ends <- lapply(as.list(e)[-1], number)
    if (any(vapply(ends, is.null, logical(1)))) return (NULL)
    at   <- vapply(ends, number_of, 1)
    if (any(at %% 1 != 0) || any(abs(at) > 1e9)) return (NULL)
    if (abs(diff(at)) >= 1000) model_refuse("The numbers ", model_said(e), " are more than 1,000", rules = FALSE)
    nodes <<- nodes + 3L
    call(":", ends[[1]], ends[[2]])
  }

  # A constant, or several in `c()`: each made by `one`, which gives `NULL`
  # for what it does not take.
  constants <- function (e, one, many) {
    if (many && is.call(e) && identical(e[[1]], quote(c)) && length(e) > 1) {
      parts <- lapply(as.list(e)[-1], one)
      if (!is.null(names(parts)) || any(vapply(parts, is.null, logical(1)))) return (NULL)
      return (as.call(c(list(quote(c)), parts)))
    }
    one(e)
  }

  # One argument of a function, as `model_functions` says it must be.
  argument <- function (e, kind, fn, name, depth) {
    spec <- if (is.list(kind)) kind else list(kind = kind)
    bad  <- function (what) model_refuse(
      "`", fn, "()` takes ", what, if (nzchar(name)) paste0(" as its ", name), " in a model here, not ", if (is_gap(e)) "nothing" else model_said(e))
    if (is_gap(e)) bad("a value")
    whole <- function (e) {
      v <- number(e)
      if (is.null(v) || number_of(v) %% 1 != 0 || number_of(v) < spec[["min"]] || number_of(v) > spec[["max"]]) NULL else v
    }
    word  <- function (e) if (is.character(e) && length(e) == 1 && !is.na(e) && e %in% spec[["of"]]) spec[["of"]][[match(e, spec[["of"]])]]
    text  <- function (e) word_of(e) %||% number(e) %||% truth(e)
    order <- function (e) { v <- number(e); if (!is.null(v) && abs(number_of(v)) <= 10) v }
    range <- function () sprintf("a whole number from %s to %s", spec[["min"]], spec[["max"]])
    enter(depth)
    if (is.call(e) && identical(e[[1]], quote(c))) nodes <<- nodes + length(e)
    switch(spec[["kind"]],
      value   = value(e, depth),
      test    = value(e, depth, tests = TRUE),
      column  = column(e, depth),
      terms   = terms(e, depth, bars = FALSE),
      flag    = if (isTRUE(e)) TRUE else if (isFALSE(e)) FALSE else bad("TRUE or FALSE"),
      number  = number(e) %||% bad("a number"),
      numbers = constants(e, number, TRUE) %||% bad("numbers"),
      count   = whole(e) %||% bad(range()),
      counts  = constants(e, whole, TRUE) %||% bad(range()),
      orders  = constants(e, order, TRUE) %||% bad("numbers from -10 to 10"),
      word    = word(e) %||% bad(paste("one of", paste(spec[["of"]], collapse = ", "))),
      words   = constants(e, word, TRUE) %||% bad(paste("one of", paste(spec[["of"]], collapse = ", "))),
      values  = constants(e, text, TRUE) %||% bad("text or numbers, or TRUE and FALSE,"),
      stop("Unknown kind of argument") )
  }

  # A call of one of the functions.
  fcall <- function (e, fn, depth) {
    spec  <- model_functions[[fn]]
    takes <- spec[["args"]]
    args  <- as.list(e)[-1]
    given <- names(args) %||% rep("", length(args))
    if (length(args) == 0) model_refuse("`", fn, "()` has nothing in it", rules = FALSE)
    # Without a name, an argument is the next of those not named, in order;
    # but not of a function whose own arguments are all named.
    free  <- setdiff(if (isTRUE(spec[["named"]])) character(0) else names(takes), c(given, model_named_only[[fn]]))
    out   <- list()
    for (i in seq_along(args)) {
      name  <- given[[i]]
      label <- name
      kind  <- NULL
      if (nzchar(name)) {
        # (The whole name: R would take the start of one.)
        kind <- if (name %in% names(takes)) takes[[name]]
        if (is.null(kind) || sum(given == name) > 1) model_refuse("`", fn, "()` has no argument '", model_said(name), "' in a model here")
      } else if (length(free) > 0) {
        kind  <- takes[[free[[1]]]]
        label <- if (i > 1) free[[1]] else ""
        free  <- free[-1]
      } else kind <- spec[["dots"]]
      if (is.null(kind)) model_refuse("`", fn, "()` has too many arguments in a model here")
      out[[length(out) + 1L]] <- argument(args[[i]], kind, fn, label, depth + 1L)
    }
    if (fn == "interaction" && sum(!nzchar(given)) > model_most_interaction)
      model_refuse("`interaction()` takes at most ", model_most_interaction, " columns in a model here", rules = FALSE)
    if (fn %in% c("te", "ti", "t2", "s")) {
      vars <- which(!nzchar(given))
      if (length(vars) > 5) model_refuse("`", fn, "()` takes at most 5 columns in a model here", rules = FALSE)
      for (i in vars) if (length(all.vars(out[[i]])) == 0) model_refuse("`", fn, "()` smooths columns, and ", model_said(args[[i]]), " has none in it", rules = FALSE)
      d <- if ("d" %in% given) out[[match("d", given)]]
      if (!is.null(d) && sum(if (is.call(d)) vapply(as.list(d)[-1], as.numeric, 1) else d) != length(vars))
        model_refuse("The numbers in d of `", fn, "()` must add up to how many columns it smooths, ", length(vars), rules = FALSE)
    }
    if (any(nzchar(given))) names(out) <- given
    if (!any(!nzchar(given)) && !any(given %in% c("x", "object"))) model_refuse("`", fn, "()` has no column in it", rules = FALSE)
    fun <- if (is.null(model_packages[[fn]])) as.name(fn) else call("::", as.name(model_packages[[fn]]), as.name(fn))
    as.call(c(list(fun), out))
  }

  # A function as a term: of a column, at least one, since R makes nothing of
  # a constant but an error.
  term_call <- function (e, fn, depth) {
    out <- fcall(e, fn, depth)
    if (length(all.vars(out)) == 0) model_refuse("The term ", model_said(e), " has no column in it, only constants", rules = FALSE)
    out
  }

  # Values, as inside a function: what R works out. `tests`, whether it may
  # be a comparison, or have one in it.
  value <- function (e, depth, tests = FALSE) {
    enter(depth)
    if (is_gap(e)) model_refuse("The model has an empty place in a function", rules = FALSE)
    if (is.symbol(e)) {
      # (The number itself: mieco looks for a column of every name.)
      if (identical(e, quote(pi)) && !"pi" %in% columns) return (pi)
      return (column(e, depth))
    }
    if (is.numeric(e)) return (number(e) %||% model_refuse("'", model_said(e), "' is not a number a model can use", rules = FALSE, code = TRUE))
    if (!is.call(e)) model_refuse("'", model_said(e), "' stands where a model here takes a column or a number")
    fn <- head_of(e)
    if (is.null(fn)) refuse_call(e)
    if (!is.null(names(e)) && !fn %in% names(model_functions)) refuse_call(e)
    if (identical(fn, "(") && length(e) == 2) return (call("(", value(e[[2]], depth + 1L, tests)))
    if (fn %in% model_operators[["values"]]) {
      if (length(e) == 3) return (call(fn, value(e[[2]], depth + 1L, tests), value(e[[3]], depth + 1L, tests)))
      if (length(e) == 2 && fn %in% c("+", "-")) return (call(fn, value(e[[2]], depth + 1L, tests)))
    }
    if (fn %in% c(model_operators[["tests"]], "%in%", "!")) {
      if (!tests) model_refuse("A comparison, ", model_said(e), ", stands where a model here cannot have one: put it inside I()", rules = FALSE)
      side <- function (e) word_of(e) %||% truth(e) %||% value(e, depth + 1L, tests = TRUE)
      # What a column may be one of: as they are, ranges, or both, in c().
      each <- function (e) word_of(e) %||% number(e) %||% truth(e) %||% range_of(e)
      if (fn == "!" && length(e) == 2) return (call("!", value(e[[2]], depth + 1L, tests = TRUE)))
      if (fn == "%in%" && length(e) == 3) {
        nodes <<- nodes + length(e[[3]])
        return (call("%in%", side(e[[2]]), constants(e[[3]], each, TRUE) %||% value(e[[3]], depth + 1L)))
      }
      if (fn != "!" && length(e) == 3) return (call(fn, side(e[[2]]), side(e[[3]])))
    }
    if (fn %in% setdiff(names(model_functions), c("Condition", "offset", "s", "te", "ti", "t2"))) return (fcall(e, fn, depth))
    refuse_call(e)
  }

  # Terms. `bars`, whether a random effect may be among them.
  terms <- function (e, depth, bars = TRUE) {
    enter(depth)
    if (is_gap(e)) model_refuse("The model has an empty place in a function", rules = FALSE)
    if (is.symbol(e)) return (if (identical(e, quote(.)) && !"." %in% columns) quote(.) else column(e, depth))
    # 1 and 0: with the intercept, and without.
    if (is.numeric(e) && length(e) == 1 && !is.na(e) && e %in% c(0, 1)) return (if (e == 1) 1 else 0)
    if (!is.call(e)) model_refuse("'", model_said(e), "' stands where a model here takes a term: a column, or 1 or 0 for the intercept")
    fn <- head_of(e)
    if (is.null(fn)) refuse_call(e)
    if (fn %in% names(model_functions)) return (term_call(e, fn, depth))
    if (!is.null(names(e))) refuse_call(e)

    if (identical(fn, "(") && length(e) == 2) {
      if (is_bar(e[[2]])) {
        if (!bars) model_refuse("A random effect, ", model_said(e), ", stands where a model cannot have one")
        enter(depth)
        b <- e[[2]]
        return (call("(", call(as.character(b[[1]]), terms(b[[2]], depth + 2L, bars = FALSE), grouping(b[[3]], depth + 2L))))
      }
      return (call("(", terms(e[[2]], depth + 1L, bars)))
    }
    if (fn %in% c("|", "||")) model_refuse("A random effect is written in brackets, such as (1 | subject), and not as ", model_said(e), rules = FALSE)
    if (fn %in% c(model_operators[["tests"]], "!") || (fn == "%in%" && length(e) == 3 && (is.character(e[[3]]) || (is.call(e[[3]]) && identical(e[[3]][[1]], quote(c))))))
      model_refuse("A comparison, ", model_said(e), ", is a term only inside I()", rules = FALSE)

    if (fn == "^" && length(e) == 3) {
      p <- e[[3]]
      if (!is.numeric(p) || length(p) != 1 || !p %in% 1:10) model_refuse("Terms are raised to a whole number from 1 to 10, and not to ", model_said(p), rules = FALSE, code = is.language(p))
      return (call("^", terms(e[[2]], depth + 1L, bars = FALSE), as.numeric(p)))
    }
    if (fn %in% c("+", "-") && length(e) == 2) return (call(fn, terms(e[[2]], depth + 1L, bars)))
    # A sum, however long, is read from its right end, not one inside the other.
    if (fn %in% c("+", "-") && length(e) == 3) {
      parts <- list()
      while (is.call(e) && length(e) == 3 && is.null(names(e)) && (identical(e[[1]], quote(`+`)) || identical(e[[1]], quote(`-`)))) {
        parts[[length(parts) + 1L]] <- list(op = as.character(e[[1]]), e = e[[3]])
        e <- e[[2]]
        if (length(parts) > model_most[["nodes"]]) model_refuse("The model has too many parts", rules = FALSE, code = TRUE)
      }
      out <- terms(e, depth + 1L, bars)
      for (p in rev(parts)) out <- call(p[["op"]], out, terms(p[["e"]], depth + 1L, bars))
      return (out)
    }
    if (fn %in% model_operators[["terms"]] && fn != "^" && length(e) == 3) {
      if (is.numeric(e[[2]]) || is.numeric(e[[3]])) model_refuse("A number cannot be part of a term: ", model_said(e), ". Inside I() it can", rules = FALSE)
      return (call(fn, terms(e[[2]], depth + 1L, bars = FALSE), terms(e[[3]], depth + 1L, bars = FALSE)))
    }
    refuse_call(e)
  }

  # What a random effect is of: a column, or several nested or crossed.
  grouping <- function (e, depth) {
    enter(depth)
    if (is.call(e) && length(e) == 3 && is.symbol(e[[1]]) && as.character(e[[1]]) %in% c(":", "/"))
      return (call(as.character(e[[1]]), grouping(e[[2]], depth + 1L), grouping(e[[3]], depth + 1L)))
    column(e, depth)
  }

  if (!is.call(x) || !identical(x[[1]], quote(`~`)) || !length(x) %in% 2:3 || !is.null(names(x))) model_refuse("This is not a model", rules = FALSE, code = TRUE)
  right <- terms(x[[length(x)]], 1L)
  model_size_checked(right, columns)
  if (length(x) == 2) return (call("~", right))
  left <- if (is.symbol(x[[2]])) as.character(x[[2]]) else ""
  if (!left %in% model_left)
    model_refuse("Leave out what comes before the ~ in the model (", model_said(x[[2]]), "): what is modelled is chosen by the page", rules = FALSE, code = !is.symbol(x[[2]]))
  call("~", as.name(left), right)
}


# Is an expression what is in the brackets of a random effect?
is_bar <- function (e) is.call(e) && length(e) == 3 && is.symbol(e[[1]]) && as.character(e[[1]]) %in% c("|", "||")


#______________________________________________________________________________
#' How large a checked model is: `terms`, how many terms it is when it is
#' written out; `columns`, how many columns its matrix has; and `smooths`, how
#' many of those are the coefficients of smooth terms. At most, as far as the
#' model says it and the columns' numbers of groups are known: what costs a
#' machine its memory is in the model (`te(a, b, c, k = 200)` is 8 million), so
#' it is told before the data are read.
#' @param e        The right side of a checked model.
#' @param columns  As `model_checked()` takes them.
#' @noRd
model_size <- function (e, columns) {

  groups  <- attr(columns, "groups")   %||% list()
  values  <- attr(columns, "distinct") %||% list()
  samples <- attr(columns, "samples")  %||% Inf
  count   <- function (of, name) { n <- of[[name]]; if (length(n) == 1 && !is.na(n)) max(1, n) else 1 }
  groups_of <- function (name) count(groups, name)
  number  <- function (e) as.numeric(if (is.call(e)) -e[[2]] else e)
  each    <- function (e) if (is.call(e) && identical(e[[1]], quote(c))) vapply(as.list(e)[-1], number, 1) else number(e)
  name_of <- function (e) if (is.symbol(e[[1]])) as.character(e[[1]]) else as.character(e[[1]][[3]])
  tests   <- c(model_operators[["tests"]], "%in%", "!")

  # The arguments of a call, each with its name.
  args_of <- function (e, fn) {
    args  <- as.list(e)[-1]
    given <- names(args) %||% rep("", length(args))
    named <- names(model_functions[[fn]][["args"]])
    if (!isTRUE(model_functions[[fn]][["named"]])) {
      free <- utils::head(which(!nzchar(given)), length(setdiff(named, given)))
      given[free] <- setdiff(named, given)[seq_along(free)]
    }
    stats::setNames(args, given)
  }

  # How many groups are in a value that is made one of groups: every
  # combination of what its columns have, but no more than there are samples.
  levels_in <- function (e) {
    if (is.symbol(e)) return (max(groups_of(as.character(e)), count(values, as.character(e))))
    if (!is.call(e))  return (1)
    fn <- name_of(e)
    if (fn %in% tests) return (2)
    n  <- prod(vapply(as.list(e)[-1], levels_in, 1))
    if (fn == "interaction") n else min(n, samples)
  }

  # How many columns a value of numbers has: more than one from `cbind()` and
  # the curves, whatever is done with them after.
  wide <- function (e) {
    if (!is.call(e)) return (1)
    fn <- name_of(e)
    if (!fn %in% names(model_functions)) return (max(vapply(as.list(e)[-1], wide, 1)))
    if (fn == "cbind") return (sum(vapply(as.list(e)[-1], wide, 1)))
    args <- args_of(e, fn)
    of   <- wide(args[[1]])
    if (fn == "poly") return (choose(of + number(args[["degree"]] %||% 1), of) - 1)
    if (!fn %in% c("ns", "bs")) return (of)
    least <- if (fn == "ns") 1 else 1 + number(args[["degree"]] %||% 3)
    if (!is.null(args[["df"]])) return (max(least, number(args[["df"]])))
    least + 1 + if (!is.null(args[["knots"]])) length(each(args[["knots"]])) else 0
  }

  # How many coefficients one smooth of `d` variables has, before the groups
  # among them: `k`, or mgcv's own number, and more than what its penalty
  # leaves alone (the null space), which grows with the order `m`. As the
  # `smooth.construct()` methods of mgcv have it; a test compares them.
  basis <- function (bs, d, k, m) {
    given <- length(m) > 0 && !is.na(m[[1]])
    m1    <- if (given) round(m[[1]]) else 0
    null  <- switch(bs,
      ds = choose((if (given) max(1, m1) else 2) + d - 1, d),
      gp = d + 1,
      cr = , cs = , cc = 2, sos = , ad = , re = 0,
      ps = , cp = , bs = max(m1, 2) + 1,
      choose((if (2 * m1 < d + 1) ceiling((d + 2) / 2) else m1) + d - 1, d) )
    usual <- switch(bs,
      sos = 50, ad = if (d == 1) 40 else 15, cr = , cs = , cc = , ps = , cp = , bs = 10,
      ds = , gp = null + c(10, 30, 100)[[min(d, 3)]],
      null + c(8, 27, 100)[[min(d, 3)]] )
    n <- max(if (k > 0) k else usual, null + 1)
    if (bs == "ad") n^min(d, 2) else n
  }

  smooths <- list()

  # One call of a function as a term: its columns.
  of_call <- function (e) {
    fn   <- name_of(e)
    args <- args_of(e, fn)
    if (fn %in% c("factor", "ordered", "as.factor", "as.character", "droplevels", "relevel", "interaction")) return (levels_in(e))
    if (fn %in% c("I", "offset") && is.symbol(args[[1]])) return (groups_of(as.character(args[[1]])))
    if (!fn %in% c("s", "te", "ti", "t2")) return (wide(e))

    # A smooth: of its variables, those that are groups have a curve each.
    vars <- args[!names(args) %in% names(model_functions[[fn]][["args"]])]
    d    <- length(vars)
    curves  <- function (v) if (is.symbol(v)) groups_of(as.character(v)) else if (is.call(v) && name_of(v) %in% names(model_functions)) of_call(v) else 1
    each_of <- prod(vapply(vars, curves, 1))
    by   <- if (!is.null(args[["by"]])) groups_of(as.character(args[["by"]])) else 1
    k    <- if (!is.null(args[["k"]]))  each(args[["k"]]) else -1
    m    <- if (!is.null(args[["m"]]))  each(args[["m"]]) else NA
    bs   <- unlist(lapply(as.list(args[["bs"]]), function (b) if (is.character(b)) b))
    # (A random effect is one number a group, and cheap.)
    if (fn == "s" && identical(bs, "re")) return (each_of * by)
    # (In a curve for each group, the groups are no variable of the curve.)
    if (fn == "s" && identical(bs %in% c("fs", "sz"), TRUE)) d <- max(1, sum(vapply(vars, curves, 1) == 1))
    size <- if (fn == "s") basis(bs %||% "tp", d, k[[1]], m) else {
      dims <- if (!is.null(args[["d"]])) each(args[["d"]]) else rep(1, d)
      n    <- length(dims)
      k    <- if (any(k < 3) || !length(k) %in% c(1, n)) 5^dims else rep_len(k, n)
      m    <- if (length(m) %in% c(1, n)) pmax(0, rep_len(m, n)) else rep(0, n)
      bs   <- if (length(bs) %in% c(1, n)) rep_len(bs, n) else rep("cr", n)
      bs[dims > 1 & bs %in% c("cr", "cs", "ps", "cp")] <- "tp"
      prod(vapply(seq_len(n), function (i) basis(bs[[i]], dims[[i]], k[[i]], m[[i]]), 1))
    }
    smooths[[length(smooths) + 1L]] <<- list(size = size, times = each_of * by, id = if (!is.null(args[["id"]])) number(args[["id"]]))
    size * each_of * by
  }

  # The coefficients of all of them. Those with the same `id` are all made as
  # the first of them is.
  coefficients <- function () {
    ids <- vapply(smooths, function (s) s[["id"]] %||% NA_real_, 1)
    sum(vapply(seq_along(smooths), FUN.VALUE = 1, function (i) {
      like <- if (is.na(ids[[i]])) i else which(ids == ids[[i]])
      max(vapply(smooths[like], `[[`, 1, "size")) * smooths[[i]][["times"]]
    }))
  }

  # c(terms, columns)
  walk <- function (e) {
    if (is.numeric(e)) return (c(0, 0))
    if (is.symbol(e)) {
      if (identical(e, quote(.)) && !"." %in% columns) return (c(max(1, length(columns)), sum(1, vapply(columns, groups_of, 1))))
      return (c(1, groups_of(as.character(e))))
    }
    op <- if (is.symbol(e[[1]])) as.character(e[[1]]) else ""
    if (op == "Condition") return (Reduce(`+`, lapply(as.list(e)[-1], walk)))
    if (op == "(" && is_bar(e[[2]])) return (c(1, (1 + walk(e[[2]][[2]])[[2]]) * prod(vapply(all.vars(e[[2]][[3]]), function (v) levels_in(as.name(v)), 1))))
    if (op == "(") return (walk(e[[2]]))
    if (!op %in% model_operators[["terms"]]) return (c(1, of_call(e)))
    if (op %in% c("+", "-") && length(e) == 2) return (walk(e[[2]]))
    if (op %in% c("+", "-")) {
      out <- c(0, 0)
      while (is.call(e) && length(e) == 3 && (identical(e[[1]], quote(`+`)) || identical(e[[1]], quote(`-`)))) {
        if (identical(e[[1]], quote(`+`))) out <- out + walk(e[[3]])
        e <- e[[2]]
      }
      return (out + walk(e))
    }
    a <- walk(e[[2]])
    if (op == "^") {
      # Every combination of up to so many of the terms.
      m <- max(1, a[[1]])
      i <- seq_len(min(m, e[[3]]))
      return (c(sum(choose(m, i)), sum(choose(m, i) * (max(1, a[[2]]) / m)^i)))
    }
    b <- walk(e[[3]])
    if (op %in% c(":", "%in%")) a * b else a + b + a * b
  }

  out <- walk(e)
  list(terms = out[[1]], columns = out[[2]], smooths = coefficients())
}


#' Refuse a model that is larger than a page can fit (`model_most`).
#' @noRd
model_size_checked <- function (e, columns) {
  size <- model_size(e, columns)
  big  <- function (n) if (n < 1e15) format(ceiling(n), big.mark = ",", scientific = FALSE) else "far"
  over <- function (what) size[[what]] > model_most[[what]]
  if (over("terms")) model_refuse("The model has more than ", big(model_most[["terms"]]), " terms when it is written out", rules = FALSE, code = TRUE)
  if (over("smooths")) model_refuse(
    "The smooth terms of the model have up to ", big(size[["smooths"]]), " coefficients, more than the ", big(model_most[["smooths"]]),
    " that can be fitted here: lower k, or smooth fewer variables together", rules = FALSE )
  if (over("columns")) model_refuse(
    "The model has up to ", big(size[["columns"]]), " columns when it is written out, more than the ", big(model_most[["columns"]]),
    " that can be fitted here: use fewer interactions, or columns of fewer groups", rules = FALSE )
  invisible(NULL)
}


#______________________________________________________________________________
#' A checked expression as text, for mieco and for the R code: with as many
#' digits as it takes for R to read the same expression in it, 17 at most.
#' @param like  The text the user gave. mieco writes the models it makes
#'              from columns `"~ a"`, and R writes one `"~a"`: of the two,
#'              the one that was given stays as it was.
#' @noRd
model_written <- function (x, like = NULL) {
  control <- c("keepNA", "keepInteger")
  for (digits in list(NULL, "digits17")) {
    write <- function (e) paste(deparse(e, width.cutoff = 500L, backtick = TRUE, control = c(control, digits)), collapse = " ")
    both  <- c(write(x), if (length(x) == 2) paste("~", write(x[[2]])))
    same  <- vapply(both, function (t) identical(model_read(t), x), logical(1), USE.NAMES = FALSE)
    if (same[[1]]) return (if (length(both) == 2 && same[[2]] && identical(like, both[[2]])) both[[2]] else both[[1]])
  }
  both[[1]]
}

#' What R reads in a model's text; `NULL` if it cannot.
#' @noRd
model_read <- function (text) tryCatch(str2lang(text), error = function (e) NULL)


#' Are two expressions the same, but for the last digits of numbers?
#' @noRd
model_alike <- function (a, b) {
  # (A list of what is still to compare: a long sum is as deep as it is long.)
  todo <- list(list(a, b))
  while (length(todo) > 0) {
    a <- todo[[length(todo)]][[1]]
    b <- todo[[length(todo)]][[2]]
    todo[[length(todo)]] <- NULL
    if (is.double(a) && is.double(b)) {
      if (length(a) != 1 || length(b) != 1 || !isTRUE(abs(a - b) <= 1e-12 * abs(a) + 1e-300)) return (FALSE)
    } else if (is.call(a) && is.call(b)) {
      if (length(a) != length(b) || !identical(names(a), names(b))) return (FALSE)
      todo <- c(todo, lapply(seq_along(a), function (i) list(a[[i]], b[[i]])))
    } else if (!identical(a, b)) return (FALSE)
  }
  TRUE
}


#' A model given as text, checked, as text for mieco.
#'
#' What mieco gets is text, so it is what R reads in that text that has to have
#' been checked. It is the expression that was checked, but for a number of
#' many digits where R cannot read back what it wrote (on a Mac with an ARM
#' processor, which has no longer numbers to work it out in). There the last
#' digit moves, and the expression with the number as it is read is checked
#' in its turn, and becomes the model.
#' @param columns  As `model_checked()` takes them.
#' @noRd
model_text <- function (text, columns) {
  x    <- model_checked(model_parse(text, columns), columns)
  last <- NULL
  for (i in 1:20) {
    out  <- model_written(x, like = text)
    read <- model_read(out)
    if (identical(read, x)) return (out)
    if (!model_alike(read, x) || !identical(model_checked(read, columns), read)) model_refuse("This model cannot be written out. If it has a number of many digits, give it fewer", rules = FALSE, code = TRUE)
    last <- out
    x    <- read
  }
  last
}


#' Look at a model when the project's columns are not known, for what no
#' project could use (`request_refused()`). Any name passes for a column, so
#' there is no model in the answer for anybody to use: `NULL`, or the refusal.
#' @noRd
model_looked <- function (text) {
  model_checked(model_parse(text, character(0)), character(0), known = FALSE)
  invisible(NULL)
}


#______________________________________________________________________________
#' Is a column's name one that no analysis can be given? mieco writes models
#' and reads arguments as text, and takes text with a `~` for a model and a
#' backtick for the end of a name. A column whose name has one of them, or
#' a backslash, or is not itself when it is written in backticks and read
#' again, is left out of the analyses, as one to ignore is
#' (`state_effective()`, `columns_kept()`): it can be renamed.
#' @noRd
column_unsafe <- function (name) {
  name <- as.character(name)
  bad  <- is.na(name) | !nzchar(name) | !validUTF8(name) | grepl("[`\\\\~]", name, useBytes = TRUE)
  for (i in which(!bad & !grepl("^[A-Za-z][A-Za-z0-9._ ]*$", name)))
    bad[[i]] <- !identical(tryCatch(str2lang(paste0("`", name[[i]], "`")), error = function (e) NULL), as.name(name[[i]]))
  bad
}


#' The columns of a table of metadata as a model's check takes them: their
#' names, with as attributes how many `groups` each has, how many `distinct`
#' values one of numbers has, and how many `samples` there are, as far as that
#' is known.
#' @param metadata  A data frame, or the `columns` that `mieco_data()` and
#'                  `check_data()` give.
#' @noRd
columns_known <- function (metadata) {
  table <- is.data.frame(metadata)
  n <- lapply(metadata, function (x) {
    lev <- if (is.list(x)) x[["levels"]] else if (is.factor(x)) levels(x) else if (is.character(x)) unique(x)
    max(1L, length(lev))
  })
  distinct <- lapply(metadata, function (x) if (is.list(x)) x[["n_distinct"]] else if (is.numeric(x)) length(unique(x)))
  samples  <- if (table) nrow(metadata) else max(0, unlist(lapply(metadata, function (x) if (is.list(x) && length(x[["n"]]) > 0) sum(x[["n"]], x[["n_missing"]]))))
  structure(as.character(names(metadata)), groups = stats::setNames(n, names(metadata)), distinct = stats::setNames(distinct, names(metadata)),
            samples = if (samples > 0) samples else Inf)
}

column_unsafe_why <- "a column whose name has a backtick (`), a backslash (\\) or a ~ cannot be used in an analysis; rename it in the metadata table and upload that again"


#' For the preparation to say which columns it left out for their names.
#' @noRd
columns_unsafe_note <- function (names) {
  bad <- names[column_unsafe(names)]
  if (length(bad) == 0) return (character(0))
  sprintf("Left out %s: %s.", paste0("'", vapply(bad, log_truncate, "", max = 60L), "'", collapse = ", "), column_unsafe_why)
}
