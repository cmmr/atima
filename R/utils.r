#______________________________________________________________________________
#' Allow-list check: is `x` a single string that appears in `choices`?
#' 
#' Unlike `rlang::is_string(x, string)`, a `NULL` or empty `choices` matches
#' nothing, so a missing allow-list can never let a value through.
#' @return TRUE or FALSE
#' @noRd
is_one_of <- function (x, choices) {
  if (!is.character(x) || length(x) != 1 || is.na(x)) return (FALSE)
  if (!is.character(choices))                         return (FALSE)
  return (x %in% choices)
}





#______________________________________________________________________________
#' Shorthand for replacing NAs with something else.
#' @noRd
if.na <- function (x, replacement) {
  if (!is.na(x))                 return (x)
  if (!is.function(replacement)) return (replacement)
  return (replacement())
}

#______________________________________________________________________________
#' Shorthand for replacing empty character strings with something else.
#' @noRd
if.blank <- function (x, replacement) {
  if (identical(nzchar(x), TRUE)) return (x)
  if (!is.function(replacement))  return (replacement)
  return (replacement())
}

#______________________________________________________________________________
#' Convert (x, y = 4) to list(x = x, y = 4)
#' @noRd
named_dots <- function (...) {
  
  values <- list(...)
  if (length(values) == 0) return (list())
  
  if (is.null(names(values)) || any(names(values) == ""))
    names(values) <- names(exprs_auto_name(substitute(list(...))))[-1]
  
  return (values)
}


#______________________________________________________________________________
#' Generate a random key of lower-case letters and digits, each equally
#' likely, from the operating system's secure random source.
#' @noRd
random_key <- function (len) {

  symbols <- c(letters, 0:9)
  out     <- character(0)

  while (length(out) < len) {
    bytes <- as.integer(rand_bytes(len * 2L))
    # 252 is the largest multiple of 36 that a byte can reach; larger bytes
    # are thrown away so that no symbol is favoured.
    out   <- c(out, symbols[bytes[bytes < 252L] %% 36L + 1L])
  }

  paste(out[seq_len(len)], collapse = "")
}


#______________________________________________________________________________
#' Generate a random alphanumeric string.
#' 
#' First character is a-zA-Z
#' Remaining characters are a-zA-Z0-9
#' @noRd
random_string <- function (len) {
  
  rnd_i <- ceiling(c(
    rand_num(1)       * 52,
    rand_num(len - 1) * 62 ))
  rnd_i <- ifelse(rnd_i == 0, 1, rnd_i) # Very small chance of 0
  
  paste(collapse = "", c(letters, LETTERS, 0:9)[rnd_i])
}


#______________________________________________________________________________
#' Bytes as base64url without padding (RFC 4648, section 5).
#' @noRd
base64url <- function (bytes) {
  chartr("+/", "-_", sub("=+$", "", openssl::base64_encode(bytes)))
}


#' Is an R package installed where this process can load it?
#' @noRd
has_package <- function (pkg) {
  all(nzchar(vapply(as.character(unlist(pkg)), function (p) system.file(package = p), character(1))))
}


#______________________________________________________________________________
#' Read JSON text. The one way atima reads any.
#'
#' `jsonlite::fromJSON()` is not for text that came from somebody else: text
#' that is an address, it fetches; text that is the path of a file, it reads.
#' A request's body, an app's metadata document and what an uploaded file
#' holds are all such text. This parses, and nothing more.
#'
#' It also leaves an array of arrays a list, not a matrix, and an array of
#' objects a list, not a data frame, so that what a value is does not depend
#' on whether its parts are as long as each other.
#' @param vectors  Make an array of strings, numbers or booleans a vector?
#' @noRd
json_read <- function (text, vectors = TRUE) {
  if (!is_scalar_character(text)) stop("This is not one string of JSON.")
  jsonlite::parse_json(text, simplifyVector = vectors, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
}


#' A name that an object has twice, anywhere in what `json_read()` read.
#' @return The first one there is, or `NULL`.
#' @noRd
json_twice <- function (x) {
  if (!is.list(x)) return (NULL)
  if (anyDuplicated(names(x))) return (names(x)[[anyDuplicated(names(x))]])
  for (part in x) if (!is.null(twice <- json_twice(part))) return (twice)
  NULL
}
