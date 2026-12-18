# Build the BIOM files of atima's bundled public projects.
#
#   Rscript data-raw/public_projects.r
#
# Writes one HDF5 BIOM file per project to inst/projects/. When atima
# starts, it adds every file there that is not yet a project as a public
# project, under the file's name without `.biom` as its public key:
# inst/projects/hmp50.biom is <atima_base_url>/hmp50 (`db_seed()` in
# R/db.R). A key is 4 to 24 lower-case letters, digits and inner hyphens.
# A file in a folder is listed in the public collection of the folder's
# name, with spaces for underscores (R CMD check counts a space in a file
# path as not portable); its key is still its file's name:
# inst/projects/Human/Body_Sites/moving-pictures.biom is listed in "Body
# Sites", inside "Human", and is <atima_base_url>/moving-pictures.
#
# Each file holds a study's count table, metadata, taxonomy and tree (where
# the authors published them). Its `id` becomes the project's title and its
# `comment` the project's description. atima reads the comment as Markdown
# (pandoc) and keeps paragraphs, lists, bold, italics, code and http(s)
# links (`sanitize_html()` in R/html.R), so every comment here is a short
# paragraph on the data, then a list that credits the publication, says
# where the data and the raw reads are, and links the mieco article.
#
# The studies are in data-raw/public_projects/, a file per group of them:
# rbiom's two example datasets (examples.r), the studies of mieco's case
# study articles (mieco_case_studies.r), and published studies whose
# authors released their tables under a licence that allows passing them
# on. To build the projects of one file alone:
#
#   Rscript data-raw/public_projects.r soil
#
# Only hmp50.biom is in the package that goes to CRAN (.Rbuildignore). A
# server started with `public_projects = TRUE` downloads the others from
# atima's GitHub repository, which it finds in inst/projects/index.tsv:
# this script writes that file last, from the .biom files that are there.
# Needs rbiom and an internet connection.

stopifnot(dir.exists('R'), file.exists('DESCRIPTION'))
source(file.path('data-raw', 'public_projects', '_helpers.r'))

parts <- commandArgs(trailingOnly = TRUE)
files <- list.files(file.path('data-raw', 'public_projects'), pattern = '^[^_].*\\.r$', full.names = TRUE)
if (length(parts) > 0) files <- files[tools::file_path_sans_ext(basename(files)) %in% parts]

for (file in files) {
  message('-- ', basename(file))
  source(file, encoding = 'UTF-8')
}

write_index()
