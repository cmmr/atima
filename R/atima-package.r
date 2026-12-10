# Imports for the whole package. Roxygen writes NAMESPACE from these tags.
# mieco does the analyses; rbiom only reads and writes files.
# h5lite is imported for rbiom, which reads and writes atima's stored files
# (HDF5) with it but only suggests it; atima itself only reads and writes
# the attribute that holds a project's group colors (`R/colors.R`).
#' @noRd
#' @importFrom DBI dbConnect dbDisconnect dbExecute dbGetQuery dbListTables
#' @importFrom grDevices col2rgb colors
#' @importFrom h5lite h5_attr_names h5_exists h5_read h5_write
#' @importFrom httpuv runServer staticPath staticPathOptions
#' @importFrom jsonlite base64_dec base64_enc fromJSON toJSON unbox
#' @importFrom methods formalArgs is
#' @importFrom openssl rand_bytes rand_num sha256
#' @importFrom pandoc pandoc_convert
#' @importFrom parallelly availableCores
#' @importFrom mieco count_rollup feature_rank methods_text mieco_data mieco_resolve mieco_schema
#'   object_parts rarefy
#' @importFrom rbiom as_rbiom write_biom write_mothur
#'   write_qiime2 write_tree write_xlsx
#' @importFrom rlang %||% exprs_auto_name
#'   is_scalar_character is_scalar_integer is_scalar_integerish is_string
#' @importFrom RSQLite SQLite
#' @importFrom stats median
#' @importFrom tools R_user_dir
#' @importFrom utils adist browseURL hasName head
#'   object.size packageVersion tail write.csv
#' @importFrom webutils parse_http parse_query
NULL
