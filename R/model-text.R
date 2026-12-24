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
#     goes on to mieco is written from that expression (`model_written()`),
#     and is read back to be sure that R reads in it what was checked.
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
model_most <- list(chars = 10000L, nodes = 2000L, depth = 40L, terms = 1000)


# What may stand before the `~`: a word for what is modelled. mieco gives it
# no meaning; the examples in its help have it.
model_left <- c("dm", "dist", "counts", "alpha", "x", "y")


# The functions a model may use, with the arguments of each: those by
# position, in R's order, then what more values without a name there may be
# (`dots`). Each argument has a kind (`model_arg()`):
#
#   value    numbers worked out from columns: columns, numbers, + - * / ^
#            and the functions here that give values
#   column   one column
#   terms    terms, as a model has them
#   flag     TRUE or FALSE
#   number   a number;                 numbers  one or more, in c()
#   count    a whole number, with its `min` and `max`; `counts`, in c()
#   word     one of `of`;              words    one or more, in c()
#   values   text or numbers, in c() (levels)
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

  smooth <- list(args = list(k = count(-1, 200), fx = "flag", bs = words(smooths), m = "numbers", by = "column", id = "number", sp = "numbers", pc = "numbers"),
                 dots = "value", named = TRUE)
  tensor <- list(args = list(k = count(-1, 200, "counts"), bs = words(smooths), m = "numbers", d = count(1, 5, "counts"), by = "column",
                             fx = "flag", np = "flag", id = "number", sp = "numbers", pc = "numbers"),
                 dots = "value", named = TRUE)
  full   <- tensor
  full[["args"]] <- c(tensor[["args"]][setdiff(names(tensor[["args"]]), c("fx", "np", "pc"))], list(full = "flag"))

  list(
    # The terms mieco reads itself.
    Condition = list(args = list(), dots = "terms"),
    # Values.
    log   = one(base = "number"), log2 = one(), log10 = one(), log1p = one(), exp = one(), sqrt = one(), abs = one(),
    sin   = one(), cos = one(),
    scale = one(center = "flag", scale = "flag"),
    I     = one(),
    offset = list(args = list(object = "value")),
    cbind = list(args = list(), dots = "value"),
    # Curves.
    poly  = one(degree = count(1, 10), raw = "flag"),
    ns    = one(df = count(1, 50), knots = "numbers", intercept = "flag", Boundary.knots = "numbers"),
    bs    = one(df = count(1, 50), knots = "numbers", degree = count(1, 10), intercept = "flag", Boundary.knots = "numbers"),
    s     = smooth, te = tensor, ti = tensor, t2 = full,
    # Groups.
    factor     = one(levels = "values", ordered = "flag"),
    ordered    = one(levels = "values"),
    as.factor  = one(), as.numeric = one(),
    relevel    = one(ref = "values"),
    interaction = list(args = list(drop = "flag"), dots = "value", named = TRUE) )
})

# (`factor()`'s third argument in R is `labels`, which is not one here.)
model_named_only <- list(factor = "ordered")

# Functions of packages that R does not look in by itself are written with
# their package, as mieco's own models have them; mieco finds mgcv's.
model_packages <- list(ns = "splines", bs = "splines")
model_prefixed <- list(ns = "splines", bs = "splines", s = "mgcv", te = "mgcv", ti = "mgcv", t2 = "mgcv")

# The operators between terms, and those between values.
model_operators <- list(
  terms  = c("+", "-", ":", "*", "/", "^", "%in%"),
  values = c("+", "-", "*", "/", "^") )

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
  paste0("A model can use the project's columns, + - : * / ^ %in%, random effects such as (1 | subject), and these functions: ",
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
#' column alone is that column, as mieco has it.
#' @noRd
model_parse <- function (text, columns = NULL) {

  if (!is_scalar_character(text) || is.na(text)) model_refuse("A model is one line of text, such as ~ treatment + age", rules = FALSE)
  text <- enc2utf8(text)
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
#' @param columns  The names of the columns a model may use, or `NULL` when
#'                 they are not known, and then any name passes for one.
#' @return The expression, built again from the parts that were checked.
#' @noRd
model_checked <- function (x, columns = NULL) {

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
    if (is.null(columns)) {
      if (column_unsafe(name)) model_refuse("The name of the column ", model_said(name), " cannot be used in a model: ", column_unsafe_why)
    } else if (!name %in% columns)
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
    text  <- function (e) if (is.character(e) && length(e) == 1 && !is.na(e)) as.character(e) else number(e)
    range <- function () sprintf("a whole number from %s to %s", spec[["min"]], spec[["max"]])
    enter(depth)
    if (is.call(e) && identical(e[[1]], quote(c))) nodes <<- nodes + length(e)
    switch(spec[["kind"]],
      value   = value(e, depth),
      column  = column(e, depth),
      terms   = terms(e, depth, bars = FALSE)[["e"]],
      flag    = if (isTRUE(e)) TRUE else if (isFALSE(e)) FALSE else bad("TRUE or FALSE"),
      number  = number(e) %||% bad("a number"),
      numbers = constants(e, number, TRUE) %||% bad("numbers"),
      count   = whole(e) %||% bad(range()),
      counts  = constants(e, whole, TRUE) %||% bad(range()),
      words   = constants(e, word, TRUE) %||% bad(paste("one of", paste(spec[["of"]], collapse = ", "))),
      values  = constants(e, text, TRUE) %||% bad("text or numbers"),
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
    if (any(nzchar(given))) names(out) <- given
    if (!any(!nzchar(given)) && !any(given %in% c("x", "object"))) model_refuse("`", fn, "()` has no column in it", rules = FALSE)
    fun <- if (is.null(model_packages[[fn]])) as.name(fn) else call("::", as.name(model_packages[[fn]]), as.name(fn))
    as.call(c(list(fun), out))
  }

  # Values, as inside a function: what R works out.
  value <- function (e, depth) {
    enter(depth)
    if (is_gap(e)) model_refuse("The model has an empty place in a function", rules = FALSE)
    if (is.symbol(e)) return (column(e, depth))
    if (is.numeric(e)) return (number(e) %||% model_refuse("'", model_said(e), "' is not a number a model can use", rules = FALSE, code = TRUE))
    if (!is.call(e)) model_refuse("'", model_said(e), "' stands where a model here takes a column or a number")
    fn <- head_of(e)
    if (is.null(fn)) refuse_call(e)
    if (!is.null(names(e)) && !fn %in% names(model_functions)) refuse_call(e)
    if (identical(fn, "(") && length(e) == 2) return (call("(", value(e[[2]], depth + 1L)))
    if (fn %in% model_operators[["values"]]) {
      if (length(e) == 3) return (call(fn, value(e[[2]], depth + 1L), value(e[[3]], depth + 1L)))
      if (length(e) == 2 && fn %in% c("+", "-")) return (call(fn, value(e[[2]], depth + 1L)))
    }
    if (fn %in% setdiff(names(model_functions), c("Condition", "offset", "s", "te", "ti", "t2"))) return (fcall(e, fn, depth))
    refuse_call(e)
  }

  # Terms: `list(e, n)`, with at most how many terms they are written out.
  # `bars`, whether a random effect may be among them.
  many <- function (n) {
    if (n > model_most[["terms"]]) model_refuse("The model has more than ", format(model_most[["terms"]], big.mark = ","), " terms when it is written out", rules = FALSE, code = TRUE)
    n
  }
  terms <- function (e, depth, bars = TRUE) {
    enter(depth)
    if (is_gap(e)) model_refuse("The model has an empty place in a function", rules = FALSE)
    if (is.symbol(e)) {
      if (identical(e, quote(.)) && !"." %in% columns) return (list(e = quote(.), n = max(1, length(columns))))
      return (list(e = column(e, depth), n = 1))
    }
    # 1 and 0: with the intercept, and without.
    if (is.numeric(e) && length(e) == 1 && !is.na(e) && e %in% c(0, 1)) return (list(e = if (e == 1) 1 else 0, n = 0))
    if (!is.call(e)) model_refuse("'", model_said(e), "' stands where a model here takes a term: a column, or 1 or 0 for the intercept")
    fn <- head_of(e)
    if (is.null(fn)) refuse_call(e)
    if (fn %in% names(model_functions)) return (list(e = fcall(e, fn, depth), n = 1))
    if (!is.null(names(e))) refuse_call(e)

    if (identical(fn, "(") && length(e) == 2) {
      if (is.call(e[[2]]) && length(e[[2]]) == 3 && is.symbol(e[[2]][[1]]) && as.character(e[[2]][[1]]) %in% c("|", "||")) {
        if (!bars) model_refuse("A random effect, ", model_said(e), ", stands where a model cannot have one")
        enter(depth)
        b <- e[[2]]
        return (list(e = call("(", call(as.character(b[[1]]), terms(b[[2]], depth + 2L, bars = FALSE)[["e"]], grouping(b[[3]], depth + 2L))), n = 1))
      }
      x <- terms(e[[2]], depth + 1L, bars)
      return (list(e = call("(", x[["e"]]), n = x[["n"]]))
    }
    if (fn %in% c("|", "||")) model_refuse("A random effect is written in brackets, such as (1 | subject), and not as ", model_said(e), rules = FALSE)

    if (fn == "^" && length(e) == 3) {
      a <- terms(e[[2]], depth + 1L, bars = FALSE)
      p <- e[[3]]
      if (!is.numeric(p) || length(p) != 1 || !p %in% 1:10) model_refuse("Terms are raised to a whole number from 1 to 10, and not to ", model_said(p), rules = FALSE, code = is.language(p))
      m <- a[["n"]]
      return (list(e = call("^", a[["e"]], as.numeric(p)), n = many(sum(choose(m, seq_len(min(max(m, 1), p)))))))
    }
    if (fn %in% c("+", "-") && length(e) == 2) {
      a <- terms(e[[2]], depth + 1L, bars)
      return (list(e = call(fn, a[["e"]]), n = a[["n"]]))
    }
    # A sum, however long, is read from its right end, not one inside the other.
    if (fn %in% c("+", "-") && length(e) == 3) {
      parts <- list()
      while (is.call(e) && length(e) == 3 && is.null(names(e)) && (identical(e[[1]], quote(`+`)) || identical(e[[1]], quote(`-`)))) {
        parts[[length(parts) + 1L]] <- list(op = as.character(e[[1]]), e = e[[3]])
        e <- e[[2]]
        if (length(parts) > model_most[["terms"]]) many(length(parts))
      }
      out <- terms(e, depth + 1L, bars)
      for (p in rev(parts)) {
        b   <- terms(p[["e"]], depth + 1L, bars)
        out <- list(e = call(p[["op"]], out[["e"]], b[["e"]]), n = many(out[["n"]] + if (p[["op"]] == "+") b[["n"]] else 0))
      }
      return (out)
    }
    if (fn %in% model_operators[["terms"]] && fn != "^" && length(e) == 3) {
      a <- terms(e[[2]], depth + 1L, bars = FALSE)
      b <- terms(e[[3]], depth + 1L, bars = FALSE)
      if (is.numeric(e[[2]]) || is.numeric(e[[3]])) model_refuse("A number cannot be part of a term: ", model_said(e), ". Inside I() it can", rules = FALSE)
      n <- if (fn %in% c(":", "%in%")) a[["n"]] * b[["n"]] else a[["n"]] + b[["n"]] + a[["n"]] * b[["n"]]
      return (list(e = call(fn, a[["e"]], b[["e"]]), n = many(n)))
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
  right <- terms(x[[length(x)]], 1L)[["e"]]
  if (length(x) == 2) return (call("~", right))
  left <- if (is.symbol(x[[2]])) as.character(x[[2]]) else ""
  if (!left %in% model_left)
    model_refuse("Leave out what comes before the ~ in the model (", model_said(x[[2]]), "): what is modelled is chosen by the page", rules = FALSE, code = !is.symbol(x[[2]]))
  call("~", as.name(left), right)
}


#______________________________________________________________________________
#' A checked expression as text, for mieco and for the R code: written from
#' the expression, and read back to be sure that it is the same one.
#' @param like  The text the user gave. mieco writes the models it makes
#'              from columns `"~ a"`, and R writes one `"~a"`: of the two,
#'              the one that was given stays as it was.
#' @noRd
model_written <- function (x, like = NULL) {
  control <- c("keepNA", "keepInteger")
  for (digits in list(NULL, "digits17")) {
    write <- function (e) paste(deparse(e, width.cutoff = 500L, backtick = TRUE, control = c(control, digits)), collapse = " ")
    both  <- c(write(x), if (length(x) == 2) paste("~", write(x[[2]])))
    same  <- vapply(both, function (t) identical(tryCatch(str2lang(t), error = function (e) NULL), x), logical(1), USE.NAMES = FALSE)
    if (same[[1]]) return (if (length(both) == 2 && same[[2]] && identical(like, both[[2]])) both[[2]] else both[[1]])
  }
  model_refuse("This model cannot be written out", rules = FALSE, code = TRUE)
}


#' A model given as text, checked, as text for mieco.
#' @param columns  As `model_checked()` takes them.
#' @noRd
model_text <- function (text, columns = NULL) {
  model_written(model_checked(model_parse(text, columns), columns), like = text)
}


#______________________________________________________________________________
#' Is a column's name one that no analysis can be given? mieco writes models
#' and reads arguments as text, and takes text with a `~` for a model and a
#' backtick for the end of a name. A column whose name has one of them, or
#' a backslash, is left out of the analyses, as one to ignore is
#' (`state_effective()`, `columns_kept()`): it can be renamed.
#' @noRd
column_unsafe <- function (name) {
  name <- as.character(name)
  is.na(name) | !validUTF8(name) | grepl("[`\\\\~]", name, useBytes = TRUE)
}

column_unsafe_why <- "a column whose name has a backtick (`), a backslash (\\) or a ~ cannot be used in an analysis; rename it in the metadata table and upload that again"


#' For the preparation to say which columns it left out for their names.
#' @noRd
columns_unsafe_note <- function (names) {
  bad <- names[column_unsafe(names)]
  if (length(bad) == 0) return (character(0))
  sprintf("Left out %s: %s.", paste0("'", vapply(bad, log_truncate, "", max = 60L), "'", collapse = ", "), column_unsafe_why)
}
