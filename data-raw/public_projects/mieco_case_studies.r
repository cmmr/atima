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
    folder   = 'Animal/Mammals',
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
    folder   = 'Aquatic/Freshwater',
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
    folder   = 'Human/Gut',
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
# three communities, three projects, in the public collection Soil > Panama
# (folder Soil/Panama).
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
      folder   = 'Soil/Panama',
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
