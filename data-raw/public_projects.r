# Build the BIOM files of atima's bundled public projects.
#
#   Rscript data-raw/public_projects.r
#
# Writes one HDF5 BIOM file per project to inst/projects/. When atima
# starts, it adds every file there that is not yet a project as a public
# project, under the file's name without `.biom` as its public key:
# inst/projects/hmp50.biom is <atima_base_url>/hmp50 (`db_seed()` in
# R/db.R). A key is 4 to 20 lower-case letters, digits and inner hyphens.
# A file in a folder is listed in the public collection of the folder's
# name, with spaces for underscores (R CMD check counts a space in a file
# path as not portable); its key is still its file's name:
# inst/projects/Panama_Soil/panama-soil-16s.biom is listed in "Panama Soil"
# and is <atima_base_url>/panama-soil-16s.
#
# Each file holds a study's count table, metadata, taxonomy and tree (where
# the authors published them). Its `id` becomes the project's title and its
# `comment` the project's description. atima reads the comment as Markdown
# (pandoc) and keeps paragraphs, lists, bold, italics, code and http(s)
# links (`sanitize_html()` in R/html.R), so every comment here is a short
# paragraph on the data, then a list that credits the publication, says
# where the data and the raw reads are, and links the mieco article.
#
# Besides rbiom's two example datasets, the projects are the studies of
# mieco's case study articles (mieco/vignettes/articles/case_*.Rmd), read
# from the same files, pinned to the same versions, as the articles read
# them. Needs rbiom and an internet connection.

library(rbiom)

out_dir <- file.path('inst', 'projects')
stopifnot(dir.exists('R'), file.exists('DESCRIPTION'))
dir.create(out_dir, showWarnings = FALSE)

cc_by <- '[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)'
doi   <- function (x) sprintf('[doi:%s](https://doi.org/%s)', x, x)
bioproject <- function (x)
  sprintf('NCBI SRA BioProject [%s](https://www.ncbi.nlm.nih.gov/bioproject/%s)', x, x)
mieco_case <- function (name, title) sprintf(
  'the mieco case study [%s](https://cmmr.github.io/mieco/articles/%s.html) repeats the paper\'s analyses step by step',
  title, name )


# A project's description, in Markdown: what the data are, then the credits.
# Each argument is one piece of text; NULL leaves its line out.
describe <- function (about, publication = NULL, data = NULL, reads = NULL, reproduced = NULL) {
  item <- function (label, text)
    if (!is.null(text)) sprintf('- **%s:** %s', label, paste(text, collapse = ' '))
  paste(
    paste(about, collapse = ' '),
    paste(c(
      item('Publication', publication),
      item('Data',        data),
      item('Raw reads',   reads),
      item('Reproduced',  reproduced) ), collapse = '\n'),
    sep = '\n\n' )
}


# Download a file, check it, and return its local path. figshare sends
# its downloads on to Amazon S3, which now and then refuses a connection.
fetch <- function (url, md5 = NULL) {
  path <- tempfile()
  for (try in 1:3) {
    ok <- tryCatch(download.file(url, path, mode = 'wb', quiet = TRUE) == 0, error = function (e) FALSE)
    if (ok) break
    if (try == 3) stop('Could not download ', url)
    Sys.sleep(5)
  }
  if (!is.null(md5)) stopifnot(identical(unname(tools::md5sum(path)), md5))
  path
}


# Write a project's file. `counts` has features in rows and samples in
# columns; `metadata` has the sample names as row names. Features with no
# reads in the samples kept are left out. `folder` is the public collection
# to list it in.
save_project <- function (key, counts, metadata, id, comment, taxonomy = NULL, tree = NULL, folder = NULL) {

  stopifnot(grepl('^[a-z0-9][a-z0-9\\-]{2,18}[a-z0-9]$', key), nchar(id) <= 100)
  stopifnot(setequal(colnames(counts), rownames(metadata)))

  counts <- counts[rowSums(counts) > 0, , drop = FALSE]
  if (!is.null(taxonomy)) taxonomy <- taxonomy[rownames(counts), , drop = FALSE]

  metadata <- data.frame(
    .sample = rownames(metadata), metadata,
    check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL )

  biom <- as_rbiom(list(
    counts   = counts,
    metadata = metadata,
    taxonomy = if (!is.null(taxonomy)) cbind(.otu = rownames(taxonomy), taxonomy),
    tree     = tree,
    id       = id,
    comment  = comment ))

  # rbiom drops the tips of features that are not in the table.
  if (!is.null(tree)) stopifnot(!is.null(biom$tree))

  write_project(key, biom, folder)
}

write_project <- function (key, biom, folder = NULL) {
  dir  <- if (is.null(folder)) out_dir else file.path(out_dir, folder)
  dir.create(dir, showWarnings = FALSE)
  file <- file.path(dir, paste0(key, '.biom'))
  write_biom(biom, file, format = 'hdf5', overwrite = TRUE)
  message(sprintf('%-18s %4d samples %6d features%s  %5.0f KB',
    key, biom$n_samples, biom$n_otus, if (is.null(biom$tree)) '' else ' + tree',
    file.size(file) / 1024 ))
  invisible(biom)
}


#______________________________________________________________________________
# rbiom's example datasets, with their descriptions in the same form.
#______________________________________________________________________________

local({

  hmp50 <- rbiom::hmp50$clone()
  hmp50$comment <- describe(
    about = c(
      '16S rRNA gene amplicons of 50 oral, nasal, vaginal and fecal samples from healthy',
      'volunteers of the Human Microbiome Project, with a phylogenetic tree: a small example',
      'to explore.'),
    data       = 'the [Human Microbiome Project](https://hmpdacc.org), as rbiom\'s example dataset `hmp50`.' )
  write_project('hmp50', hmp50)

  gems <- rbiom::gems$clone()
  gems$comment <- describe(
    about = c(
      'Stool samples of 1006 children under the age of 5 in Bangladesh, Gambia, Kenya and Mali,',
      'from the Global Enteric Multicenter Study (GEMS): 492 healthy controls and 514 cases of',
      'moderate-to-severe diarrhea (MSD).'),
    publication = c(
      'Pop M, et al. (2014). Diarrhea in young children from low-income countries leads to',
      'large-scale alterations in intestinal microbiota composition. *Genome Biology* 15, R76.',
      doi('10.1186/gb-2014-15-6-r76')),
    data = c(
      'from MicrobiomeDB (Oliveira FS, et al. (2018). *Nucleic Acids Research* 46, D684-D691.',
      paste0(doi('10.1093/nar/gkx1027'), '),'), 'as rbiom\'s example dataset `gems`.') )
  write_project('gems', gems)
})


#______________________________________________________________________________
# Elephant gut microbiomes in North American zoos (case_animal_elephants).
#______________________________________________________________________________

local({

  figshare <- 'https://ndownloader.figshare.com/files/'
  counts <- as.matrix(read.csv(fetch(paste0(figshare, 28081704)), row.names = 1, check.names = FALSE))
  taxa   <- read.csv(fetch(paste0(figshare, 28081734)), row.names = 1)
  tree   <- read_tree(fetch(paste0(figshare, 28081770)))
  meta   <- read.csv(fetch(paste0(figshare, 28119000)), row.names = 1, encoding = 'UTF-8')

  # The two micro signs, which read.csv() spells differently in different
  # locales; and the extraction controls and standards, which have no counts.
  names(meta) <- sub('µg', 'ug', names(meta), fixed = TRUE)
  meta <- meta[colnames(counts), ]

  save_project(
    key      = 'zoo-elephants',
    counts   = counts,
    metadata = meta,
    taxonomy = taxa[, c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus')],
    tree     = tree,
    id       = 'Elephant gut microbiomes in North American zoos',
    comment  = describe(
      about = c(
        'Fecal 16S rRNA gene (V4) amplicon sequence variants of 69 African and 48 Asian elephants',
        '(`Species`), all adult females, in 50 North American zoos. With each elephant\'s zoo and',
        'its location, health records, and reproductive and metabolic hormone levels.'),
      publication = c(
        'Keady MM, Prado N, Lim HC, Brown J, Paris S, Muletz-Wolz CR (2021). Clinical health',
        'issues, reproductive hormones, and metabolic hormones associated with gut microbiome',
        'structure in African and Asian elephants. *Animal Microbiome* 3, 85.',
        doi('10.1186/s42523-021-00146-9')),
      data = c(
        'the authors\' ASV table, taxonomy, tree and metadata, from figshare',
        paste0(doi('10.6084/m9.figshare.c.5433837.v3'), ','), 'under', paste0(cc_by, '.')),
      reads      = paste0(bioproject('PRJNA731172'), '.'),
      reproduced = paste0(mieco_case('case_animal_elephants', 'Elephant Gut Microbiomes in North American Zoos'), '.') ))
})


#______________________________________________________________________________
# Salt composition and lake bacterioplankton (case_aquatic_saline_lakes).
#______________________________________________________________________________

local({

  repo <- paste0('https://raw.githubusercontent.com/attiszabo/MatterOfSalt/',
                 'd53b46648f191dc1abd308e41afc7d10a68be8a1/data/')

  shared <- read.table(
    fetch(paste0(repo, 'V4_otutable99.shared'), '7a9d54506a25418b52eca0c593e1e0c2'),
    header = TRUE, sep = '\t', row.names = 2, check.names = FALSE )
  meta <- read.csv(
    fetch(paste0(repo, 'V4_meta.csv'), 'eccc5f7aef2331ac7ed2a5c28bea47af'),
    na.strings = '?', row.names = 1, encoding = 'latin1', check.names = FALSE )
  taxa <- read.delim(fetch(paste0(repo, 'V4_otus.98.80.80.taxonomy')), row.names = 2)

  counts <- t(as.matrix(shared[rownames(meta), -(1:2)]))   # drop `label` and `numOtus`

  # mothur's classification, without its confidences: "Bacteria(100)".
  taxa <- taxa[, c('kingdom', 'phylum', 'class', 'order', 'lineage', 'clade', 'tribe')]
  taxa[] <- lapply(taxa, function (x) {
    x <- sub('\\([0-9]+\\)$', '', x)
    ifelse(grepl('unclassified$', x, ignore.case = TRUE), NA, x) })
  names(taxa) <- tools::toTitleCase(names(taxa))

  save_project(
    key      = 'saline-lakes',
    counts   = counts,
    metadata = meta,
    taxonomy = taxa,
    id       = 'Salt composition and lake bacterioplankton',
    comment  = describe(
      about = c(
        '16S rRNA gene (V4) amplicons of 375 surface water samples from 130 inland lakes on four',
        'continents, from freshwater to hypersaline (up to 248 g/L), clustered into 99% OTUs and',
        'rarefied to an even depth. Each lake is classed by its dominant salt (`type`: freshwater,',
        'saline, soda or soda-saline), with its ion concentrations, other water chemistry and',
        'location.'),
      publication = c(
        'Szabó A, Székely AJ, Boros E, Márton Z, Csitári B, Barteneva N, Anda D,',
        'Dobosy P, Eiler A, Bertilsson S, Felföldi T (2025). A matter of salt: Global assessment',
        'of the effect of salt ionic composition as a driver of aquatic bacterial diversity.',
        '*Limnology and Oceanography Letters* 11, e70088.', doi('10.1002/lol2.70088')),
      data = c(
        'the authors\' OTU table, taxonomy and metadata, from their GitHub repository',
        '[attiszabo/MatterOfSalt](https://github.com/attiszabo/MatterOfSalt) at commit',
        '`d53b466`, under the MIT licence.'),
      reads      = 'NCBI SRA, under the accessions in the paper\'s Table S1.',
      reproduced = paste0(mieco_case('case_aquatic_saline_lakes', 'Salt composition and lake bacterioplankton'), '.') ))
})


#______________________________________________________________________________
# Sexual behavior, HIV-1 and the gut microbiome (case_human_macs_hiv).
#______________________________________________________________________________

local({

  repo <- paste0('https://raw.githubusercontent.com/FrederickHuangLin/',
                 'Gut-Microbiome-and-Sexual-Behavior/',
                 '4c3c6343c9e8cd2850a0e3e175204805590f6210/data/')

  otu  <- as.matrix(read.delim(fetch(paste0(repo, 'otu-table.tsv')), row.names = 1, check.names = FALSE))
  tax  <- read.delim(fetch(paste0(repo, 'taxonomy.tsv')), row.names = 1)
  meta <- read.csv(fetch(paste0(repo, 'df_v1.csv')), row.names = 1)
  tree <- read_tree(fetch(paste0(repo, 'tree.nwk')))

  # df_v1.csv describes the men's first visits, one sample each; the table
  # also holds later visits of some of the men.
  counts <- otu[, rownames(meta)]

  # Greengenes 13_8: "k__Bacteria; p__Firmicutes; ...; g__; s__". A species
  # is named with its genus, and only where the genus is known.
  ranks <- c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species')
  lineage <- t(vapply(strsplit(tax[rownames(counts), 'Taxon'], ';', fixed = TRUE), function (p) {
    p <- trimws(c(p, rep(NA, 7))[1:7])
    v <- ifelse(grepl('__', p, fixed = TRUE), sub('^[^_]*__', '', p), NA)
    v[!is.na(v) & v == ''] <- NA
    v }, character(7)))
  dimnames(lineage) <- list(rownames(counts), ranks)
  lineage[, 'Species'] <- ifelse(
    is.na(lineage[, 'Genus']) | is.na(lineage[, 'Species']), NA,
    paste(lineage[, 'Genus'], lineage[, 'Species']) )

  save_project(
    key      = 'macs-hiv',
    counts   = counts,
    metadata = meta,
    taxonomy = as.data.frame(lineage),
    tree     = tree,
    id       = 'Sexual behavior, HIV-1 and the gut microbiome of men who have sex with men',
    comment  = describe(
      about = c(
        'Stool 16S rRNA gene (V4) amplicon sequence variants of 243 men who have sex with men in',
        'the Multicenter AIDS Cohort Study (MACS), collected in 1984 and 1985. 87 of the men',
        'became infected with HIV-1 (`status` sc, for seroconverter) and 156 did not (nc).',
        '`group1` orders them by their number of receptive anal intercourse partners in the',
        'previous two years: none (g1), one (g2), two to five (g3), and six or more (g4). With',
        'antibiotic use, inflammation markers and short-chain fatty acids.'),
      publication = c(
        'Lin H, Chen Y, Abror-Lacks G, Price M, Morris A, Sun J, Palella F, Chew KW, Brown TT,',
        'Rinaldo CR, Peddada SD (2024). Sexual behavior is linked to changes in gut microbiome',
        'and systemic inflammation that lead to HIV-1 infection in men who have sex with men.',
        '*Communications Biology* 7, 1145.', doi('10.1038/s42003-024-06816-z')),
      data = c(
        'the authors\' ASV table, taxonomy (Greengenes 13_8), tree and metadata of the first',
        'visits, from their GitHub repository',
        '[FrederickHuangLin/Gut-Microbiome-and-Sexual-Behavior](https://github.com/FrederickHuangLin/Gut-Microbiome-and-Sexual-Behavior)',
        'at commit `4c3c634`, under the MIT licence.'),
      reads = c(
        'not public; available on request under the policy of the',
        '[MACS/WIHS Combined Cohort Study](https://statepi.jhsph.edu/mwccs/).'),
      reproduced = paste0(mieco_case('case_human_macs_hiv', 'Sexual Behavior, HIV-1 and the Gut Microbiome'), '.') ))
})


#______________________________________________________________________________
# Soil microbes across tropical forest succession (case_soil_succession):
# three communities, three projects, in the public collection Panama Soil
# (folder Panama_Soil).
#______________________________________________________________________________

local({

  figshare <- 'https://ndownloader.figshare.com/files/'
  keys     <- c('panama-soil-16s', 'panama-soil-its', 'panama-soil-amf')

  studies <- list(
    list(key = keys[[1]], title = 'bacteria', what = 'Bacterial 16S rRNA gene (V4)',
         tab = c(50896389, 'afe758a35fd05ef9c7db266fb17865f5'),
         meta = c(50896320, 'b5c30e1e3e09d4062ca138c4f2f5885e')),
    list(key = keys[[2]], title = 'fungi', what = 'Fungal ITS1',
         tab = c(50896383, '08400991a9221d5af832b2a755f5ae69'),
         meta = c(50896323, '174fae1be7e02278b450beeb7d6a59a5')),
    list(key = keys[[3]], title = 'AM fungi', what = 'Arbuscular mycorrhizal fungal (AMF) 18S rRNA gene',
         tab = c(50896386, '4c65787d412d340b67350deb8fba4f97'),
         meta = c(50896317, '0cd6785b947ddf2b553267e51bdd5323')) )

  for (s in studies) {

    counts <- as.matrix(read.delim(fetch(paste0(figshare, s$tab[[1]]), s$tab[[2]]), row.names = 1, check.names = FALSE))
    meta   <- read.csv(fetch(paste0(figshare, s$meta[[1]]), s$meta[[2]]), check.names = FALSE)
    rownames(meta) <- meta$Sample_ID
    meta <- meta[colnames(counts), setdiff(names(meta), 'Sample_ID')]

    save_project(
      key      = s$key,
      folder   = 'Panama_Soil',
      counts   = counts,
      metadata = meta,
      id       = sprintf('Soil %s across tropical forest succession in Panama', s$title),
      comment  = describe(
        about = c(
          s$what, 'amplicon sequence variants of surface soil in two Panamanian landscapes,',
          'a moist forest (Agua Salud, `Site` AS) and a dry forest (Los Santos, LS). Each has',
          'three successional stages (`Treatment`): active cattle pasture, young secondary',
          'forest (YSF, 15-20 years) and old secondary forest (OSF, more than 80 years), with',
          'four plots per stage and three cores per plot, and ten soil properties measured in',
          'every core. The other communities of the same cores are the public projects',
          paste0(paste0('`', setdiff(keys, s$key), '`', collapse = ' and '), '.')),
        publication = c(
          'Saltonstall K, van Breugel M, Navia W, Castillo H, Hall JS (2025). Soil microbial',
          'communities in dry and moist tropical forests exhibit distinct shifts in community',
          'composition but not diversity with succession. *Microbiology Spectrum* 13(3),',
          'e01931-24.', doi('10.1128/spectrum.01931-24')),
        data = c(
          'the authors\' ASV table and metadata, from Smithsonian figshare',
          paste0(doi('10.25573/data.27934533.v1'), ','), 'under', paste0(cc_by, '.')),
        reads      = paste0(bioproject('PRJNA1159263'), '.'),
        reproduced = paste0(mieco_case('case_soil_succession', 'Soil microbes across tropical forest succession'), '.') ))
  }
})
