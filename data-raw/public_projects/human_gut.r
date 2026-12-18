# Human gut studies, 16S rRNA gene amplicons, in the public collection
# Human > Gut (folder Human/Gut).
#
# Four of them come from Qiita (https://qiita.ucsd.edu), whose FAQ says that
# "all data downloaded from qiita.ucsd.edu ..., including raw and processed
# data and metadata, are distributed under the BSD 3-Clause License". From
# Qiita we take a study's sample information and its Deblur artifacts: the
# tables of the V4 sequence variants that SEPP placed in the Greengenes 13_8
# tree, and that tree with the variants inserted. Qiita has no taxonomy for
# these variants, so they are named from Greengenes2 2022.10 (BSD 3-Clause),
# whose taxonomy covers the Deblur variants of Qiita's public studies.
# Qiita builds each download afresh, so its zip files have no fixed MD5;
# the files taken out of them are checked instead.

qiita     <- 'https://qiita.ucsd.edu/'
qiita_bsd <- '[BSD 3-Clause](https://qiita.ucsd.edu/static/doc/html/faq.html#software-and-data-licensing)'
gg2_cite  <- c(
  'Taxonomy from Greengenes2 2022.10 (McDonald D et al. 2024, *Nature Biotechnology* 42, 715-718,',
  paste0(doi('10.1038/s41587-023-01845-1'), '),'), 'under the BSD 3-Clause licence.' )

# The files of a Qiita artifact, by name, after checking their MD5s.
qiita_artifact <- function (artifact, md5) {
  zip <- fetch(paste0(qiita, 'public_artifact_download/?artifact_id=', artifact))
  dir <- tempfile()
  inside <- sprintf('BIOM/%s/%s', artifact, names(md5))
  unzip(zip, files = inside, exdir = dir, junkpaths = TRUE)
  paths <- setNames(file.path(dir, names(md5)), names(md5))
  stopifnot(identical(unname(tools::md5sum(paths)), unname(md5)))
  paths
}

# A Qiita study's sample information, with the study's prefix taken off the
# sample names and Qiita's words for missing values as NA.
qiita_samples <- function (study) {
  zip <- fetch(sprintf('%spublic_download/?data=sample_information&study_id=%s', qiita, study))
  dir <- tempfile()
  unzip(zip, exdir = dir)
  file <- list.files(file.path(dir, 'templates'), full.names = TRUE)[[1]]
  meta <- read.delim(file, colClasses = 'character', check.names = FALSE, na.strings = c(
    '', 'not provided', 'not collected', 'not applicable', 'missing', 'restricted access' ))
  rownames(meta) <- sub(paste0('^', study, '\\.'), '', meta$sample_name)
  meta
}

# Greengenes2 2022.10 lineages of sequence variants, one row per variant
# (NA where Greengenes2 has none), with the d__/p__/... prefixes taken off.
# The file is 190 MB with 21 million lines; it is read in pieces.
gg2_taxonomy <- function (seqs) {
  file <- fetch(
    'http://ftp.microbio.me/greengenes_release/2022.10/2022.10.taxonomy.asv.tsv.gz',
    '902962b8f0241a588c7494e49d83814d' )
  con  <- gzfile(file, 'r')
  on.exit(close(con))
  hits <- character(0)
  keys <- paste0(seqs, '\t')
  lens <- unique(nchar(keys))
  repeat {
    x <- readLines(con, n = 1e6)
    if (length(x) == 0) break
    for (n in lens) hits <- c(hits, x[substr(x, 1, n) %in% keys])
  }
  hits    <- strsplit(hits, '\t', fixed = TRUE)
  lineage <- setNames(vapply(hits, `[[`, '', 2), vapply(hits, `[[`, '', 1))[seqs]
  ranks   <- c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species')
  taxa    <- t(vapply(strsplit(ifelse(is.na(lineage), '', lineage), ';', fixed = TRUE), function (p) {
    p <- sub('^[a-z]__', '', trimws(c(p, rep('', 7))[1:7]))
    ifelse(p == '', NA_character_, p) }, character(7)))
  dimnames(taxa) <- list(seqs, ranks)
  as.data.frame(taxa, stringsAsFactors = FALSE)
}

# Sequence variants as ASV1, ASV2, ... by abundance, in the table, the
# taxonomy and the tree alike.
rename_asvs <- function (counts, taxonomy, tree) {
  ord    <- order(-rowSums(counts))
  counts <- counts[ord, , drop = FALSE]
  ids    <- setNames(paste0('ASV', seq_len(nrow(counts))), rownames(counts))
  taxonomy <- taxonomy[rownames(counts), , drop = FALSE]
  tree     <- ape::keep.tip(tree, rownames(counts))
  tree$tip.label <- unname(ids[tree$tip.label])
  rownames(counts) <- rownames(taxonomy) <- unname(ids)
  list(counts = counts, taxonomy = taxonomy, tree = tree)
}


#______________________________________________________________________________
# Global Gut: human gut microbiomes across cultures, ages and families.
#______________________________________________________________________________

local({

  # Deblur, 100 nt, reference hits (Qiita study 850, artifact 134451).
  files  <- qiita_artifact(134451, c(
    'reference-hit.biom'            = '2afa232e751afc52375a4194d7439f44',
    'insertion_tree.relabelled.tre' = 'cda85e7cdf91c3b4c6f8d9b4cea6afb1' ))
  counts <- as.matrix(read_biom(files[['reference-hit.biom']])$counts)
  tree   <- read_tree(files[['insertion_tree.relabelled.tre']])
  colnames(counts) <- sub('^850\\.', '', colnames(counts))
  meta   <- qiita_samples(850)[colnames(counts), ]

  # Variants seen in fewer than three of the 528 samples (0.6% of the reads)
  # are left out, to keep the file small.
  counts <- counts[rowSums(counts > 0) >= 3, ]
  asvs   <- rename_asvs(counts, gg2_taxonomy(rownames(counts)), tree)

  age  <- as.numeric(meta$host_age)
  role <- meta$family_relationship
  role <- ifelse(role %in% c('mother', 'father', 'fatheradlt'), sub('adlt$', '', role),
          ifelse(grepl('^twin', role), 'twin',
          ifelse(role %in% c('son', 'daughter', 'child', 'daughteradlt'), 'child',
          ifelse(grepl('^(brother|sister|sibling|adoptedsister)', role), 'sibling',
          ifelse(is.na(role), NA, 'other relative') ))))

  md <- data.frame(
    row.names   = rownames(meta),
    country     = c(`United States of America` = 'USA', Malawi = 'Malawi', Venezuela = 'Venezuela')[meta$country],
    age_years   = age,
    age_group   = as.character(cut(age, c(-Inf, 3, 18, Inf), right = FALSE,
                                   labels = c('under 3', '3 to 17', '18 and over'))),
    sex         = meta$sex,
    family_role = role,
    stringsAsFactors = FALSE )

  save_project(
    key      = 'global-gut',
    folder   = 'Human/Gut',
    counts   = asvs$counts,
    metadata = md,
    taxonomy = asvs$taxonomy,
    tree     = asvs$tree,
    id       = 'Global Gut: human gut microbiomes across cultures, ages and families',
    comment  = describe(
      about = c(
        'Fecal 16S rRNA gene (V4) sequence variants (Deblur, 100 nt) of', nrow(md), 'healthy people',
        'in the United States, rural Malawi and the Amazonas of Venezuela (`country`), from infants',
        'to the elderly (`age_years`, and `age_group`: under 3, 3 to 17, 18 and over). Many are',
        'families: mothers, fathers, twins (mono- and dizygotic), siblings and other children',
        '(`family_role`). With `sex`. Variants seen in fewer than three samples are left out.'),
      publication = c(
        'Yatsunenko T, Rey FE, Manary MJ, Trehan I, Dominguez-Bello MG, Contreras M, Magris M,',
        'Hidalgo G, Baldassano RN, Anokhin AP, Heath AC, Warner B, Reeder J, Kuczynski J,',
        'Caporaso JG, Lozupone CA, Lauber C, Clemente JC, Knights D, Knight R, Gordon JI (2012).',
        'Human gut microbiome viewed across age and geography. *Nature* 486, 222-227.',
        doi('10.1038/nature11053')),
      data = c(
        'sample information and the Deblur table with its SEPP insertion tree (Greengenes 13_8),',
        sprintf('from [Qiita study 850](%spublic/?study_id=850) (artifact 134451),', qiita),
        'under the Qiita', paste0(qiita_bsd, '.'), gg2_cite),
      reads = 'EBI ENA [PRJEB3079](https://www.ebi.ac.uk/ena/browser/view/PRJEB3079).' ))
})


#______________________________________________________________________________
# RISK: the treatment-naive microbiome in new-onset pediatric Crohn's disease.
#______________________________________________________________________________

local({

  # Deblur, 150 nt, reference hits (Qiita study 1939, artifact 128431).
  files  <- qiita_artifact(128431, c(
    'reference-hit.biom'            = '876d3152f257c95f88d3dead3a4723e1',
    'insertion_tree.relabelled.tre' = '07e44d8b78e85593107e89ee0cd52ff8' ))
  counts <- as.matrix(read_biom(files[['reference-hit.biom']])$counts)
  tree   <- read_tree(files[['insertion_tree.relabelled.tre']])
  colnames(counts) <- sub('^1939\\.', '', colnames(counts))
  meta   <- qiita_samples(1939)

  # The RISK cohort's ileal and rectal biopsies. The study also holds
  # stool and biopsies of two adult cohorts (PRISM, OSCCAR).
  site <- sub('Terminalileum', 'Terminal ileum', meta$biopsy_location)
  meta <- meta[meta$collection %in% 'RISK' & site %in% c('Terminal ileum', 'Rectum'), ]
  meta <- meta[rownames(meta) %in% colnames(counts), ]
  counts <- counts[, rownames(meta)]

  counts <- counts[rowSums(counts > 0) >= 3, ]
  asvs   <- rename_asvs(counts, gg2_taxonomy(rownames(counts)), tree)

  md <- data.frame(
    row.names   = rownames(meta),
    subject     = meta$host_subject_id,
    diagnosis   = c(CD = 'CD', UC = 'UC', IC = 'IC', no = 'control')[meta$diagnosis],
    cd_type     = c(iCD = 'ileal', cCD = 'colonic', CD = 'unknown')[meta$diseasesubtype],
    site        = c(`Terminal ileum` = 'ileum', Rectum = 'rectum')[sub('Terminalileum', 'Terminal ileum', meta$biopsy_location)],
    inflamed    = c(inflamed = 'yes', `non-inflamed` = 'no')[meta$disease_stat],
    antibiotics = c(`TRUE` = 'yes', `FALSE` = 'no')[meta$antibiotics],
    age_years   = round(as.numeric(meta$host_age), 1),
    sex         = meta$sex,
    stringsAsFactors = FALSE )

  save_project(
    key      = 'risk-crohns',
    folder   = 'Human/Gut',
    counts   = asvs$counts,
    metadata = md,
    taxonomy = asvs$taxonomy,
    tree     = asvs$tree,
    id       = 'Treatment-naive gut mucosal microbiome in new-onset pediatric Crohn\'s disease',
    comment  = describe(
      about = c(
        '16S rRNA gene (V4) sequence variants (Deblur, 150 nt) of', nrow(md), 'ileal and rectal',
        'biopsies (`site`) from', length(unique(md$subject)), 'children (`subject`) of the RISK cohort,',
        'taken at diagnosis, before any treatment. `diagnosis` is CD (Crohn\'s disease), UC',
        '(ulcerative colitis), IC (indeterminate colitis) or control (no inflammatory bowel disease);',
        '`cd_type` says whether a CD patient\'s disease involved the ileum, `inflamed` whether the biopsy',
        'was, and `antibiotics` whether the child had recently taken antibiotics. With age and sex.',
        'Variants seen in fewer than three samples are left out.'),
      publication = c(
        'Gevers D, Kugathasan S, Denson LA, Vázquez-Baeza Y, Van Treuren W, Ren B, Schwager E,',
        'Knights D, Song SJ, Yassour M, Morgan XC, Kostic AD, Luo C, González A, McDonald D, Haberman Y,',
        'Walters T, Baker S, Rosh J, Stephens M, Heyman M, Markowitz J, Baldassano R, Griffiths A,',
        'Sylvester F, Mack D, Kim S, Crandall W, Hyams J, Huttenhower C, Knight R, Xavier RJ (2014).',
        'The treatment-naive microbiome in new-onset Crohn\'s disease. *Cell Host & Microbe* 15(3),',
        '382-392.', doi('10.1016/j.chom.2014.02.005')),
      data = c(
        'sample information and the Deblur table with its SEPP insertion tree (Greengenes 13_8),',
        sprintf('from [Qiita study 1939](%spublic/?study_id=1939) (artifact 128431),', qiita),
        'under the Qiita', paste0(qiita_bsd, '.'), gg2_cite),
      reads = 'EBI ENA [ERP015241](https://www.ebi.ac.uk/ena/browser/view/ERP015241).' ))
})


#______________________________________________________________________________
# Seasonal cycling in the gut microbiome of the Hadza hunter-gatherers.
#______________________________________________________________________________

local({

  # Deblur, 100 nt, reference hits (Qiita study 11358, artifact 134021).
  files  <- qiita_artifact(134021, c(
    'reference-hit.biom'            = '920309cb0c3f9e09f93f993fa5ae29de',
    'insertion_tree.relabelled.tre' = '82e9ae1581b4b69e545f9b66569a9633' ))
  counts <- as.matrix(read_biom(files[['reference-hit.biom']])$counts)
  tree   <- read_tree(files[['insertion_tree.relabelled.tre']])
  colnames(counts) <- sub('^11358\\.', '', colnames(counts))

  # The people's stool, without their hands, the animals, honey and water.
  meta <- qiita_samples(11358)
  meta <- meta[meta$host_common_name %in% 'human' & meta$sample_type %in% 'feces', ]
  meta <- meta[rownames(meta) %in% colnames(counts), ]
  counts <- counts[, rownames(meta)]
  counts <- counts[rowSums(counts > 0) >= 5, ]
  asvs   <- rename_asvs(counts, gg2_taxonomy(rownames(counts)), tree)

  seasons <- c(ED = 'early dry', LD = 'late dry', EW = 'early wet', LW = 'late wet')
  md <- data.frame(
    row.names   = rownames(meta),
    subject     = meta$host_subject_id,
    season      = unname(seasons[sub('^.*-', '', meta$season)]),
    year        = sub('-.*$', '', meta$season),
    season_year = paste(sub('-.*$', '', meta$season), seasons[sub('^.*-', '', meta$season)]),
    seasonal_cohort = c(`1` = 'yes', `0` = 'no')[meta$seasonality],
    age_years   = as.numeric(meta$host_age),
    life_stage  = meta$host_life_stage,
    sex         = meta$sex,
    camp        = meta$bush_camp,
    water       = sub('dry_river_bed|riverbed', 'river bed', meta$water_source),
    stringsAsFactors = FALSE )

  save_project(
    key      = 'hadza-seasons',
    folder   = 'Human/Gut',
    counts   = asvs$counts,
    metadata = md,
    taxonomy = asvs$taxonomy,
    tree     = asvs$tree,
    id       = 'Seasonal cycling in the gut microbiome of the Hadza hunter-gatherers of Tanzania',
    comment  = describe(
      about = c(
        'Stool 16S rRNA gene (V4) sequence variants (Deblur, 100 nt) of', nrow(md), 'samples from',
        length(unique(md$subject)), 'Hadza hunter-gatherers (`subject`) in 2013 and 2014, through',
        'five seasons (`season_year`; `season`: early dry, late dry, early wet, late wet; `year`).',
        'The', sum(md$seasonal_cohort == 'yes', na.rm = TRUE), 'samples of the paper\'s seasonal analysis',
        'are marked by `seasonal_cohort`. With age (`age_years`, `life_stage`: infant, child, adult),',
        '`sex`, bush `camp` and drinking `water` source. The study\'s hand swabs, animal, honey and',
        'water samples are left out, as are variants seen in fewer than five samples.'),
      publication = c(
        'Smits SA, Leach J, Sonnenburg ED, Gonzalez CG, Lichtman JS, Reid G, Knight R, Manjurano A,',
        'Changalucha J, Elias JE, Dominguez-Bello MG, Sonnenburg JL (2017). Seasonal cycling in the',
        'gut microbiome of the Hadza hunter-gatherers of Tanzania. *Science* 357(6353), 802-806.',
        doi('10.1126/science.aan4834')),
      data = c(
        'sample information and the Deblur table with its SEPP insertion tree (Greengenes 13_8),',
        sprintf('from [Qiita study 11358](%spublic/?study_id=11358) (artifact 134021),', qiita),
        'under the Qiita', paste0(qiita_bsd, '.'), gg2_cite),
      reads = 'EBI ENA [ERP109605](https://www.ebi.ac.uk/ena/browser/view/ERP109605).' ))
})


#______________________________________________________________________________
# ECAM: antibiotics, birth mode and diet in the infant gut's first two years.
#______________________________________________________________________________

local({

  # Deblur, 150 nt, reference hits of the study's five sequencing preps
  # (Qiita study 10249), which hold different samples. Each prep has its
  # own SEPP insertion tree, so the merged table has no tree.
  arts <- list(
    `127541` = '752542751b9967783c5697dc0c5ff2b1',
    `127876` = 'c73f7e73c44035844c234a585c31f77c',
    `129071` = '0021871177bca8784dbabb4aff88ec8e',
    `130613` = '8935a2800ea71874aaf61d0bbaaaede6',
    `131104` = '9bdc45e757af2eda188c674ebbcd4b87' )
  tabs <- lapply(names(arts), function (a) {
    file <- qiita_artifact(a, c('reference-hit.biom' = arts[[a]]))
    as.matrix(read_biom(file)$counts) })
  seqs   <- unique(unlist(lapply(tabs, rownames)))
  counts <- do.call(cbind, lapply(tabs, function (x) {
    y <- matrix(0, length(seqs), ncol(x), dimnames = list(seqs, colnames(x)))
    y[rownames(x), ] <- x
    y }))
  colnames(counts) <- sub('^10249\\.', '', colnames(counts))

  # The infants' stool, without the mothers' samples, the repeats and the
  # samples that lack the study's diet and antibiotic records ('na').
  meta <- qiita_samples(10249)
  meta <- meta[meta$mom_child %in% 'C' & meta$sample_type %in% 'feces' &
               meta$sampletype %in% c('Stool_Stabilizer', 'Dry_Stool') &
               meta$diet %in% c('bd', 'fd'), ]
  meta <- meta[rownames(meta) %in% colnames(counts), ]
  counts <- counts[, rownames(meta)]
  counts <- counts[rowSums(counts > 0) >= 3, ]

  taxa <- gg2_taxonomy(rownames(counts))
  ord  <- order(-rowSums(counts))
  counts <- counts[ord, ]
  taxa   <- taxa[ord, ]
  rownames(counts) <- rownames(taxa) <- paste0('ASV', seq_len(nrow(counts)))

  # `antiexposedall` is recorded per sample and comes and goes within an
  # infant; an infant with any exposed sample counts as exposed.
  exposed <- tapply(meta$antiexposedall %in% 'y', meta$studyid, any)

  md <- data.frame(
    row.names   = rownames(meta),
    infant      = meta$studyid,
    month       = suppressWarnings(as.integer(meta$month)),
    age_months  = suppressWarnings(as.numeric(meta$month_of_life)),
    delivery    = c(Vaginal = 'vaginal', Cesarean = 'cesarean')[meta$delivery],
    diet        = c(bd = 'breast milk', fd = 'formula')[meta$diet],
    antibiotics = ifelse(exposed[meta$studyid], 'yes', 'no'),
    sex         = c(female = 'female', male = 'male')[meta$baby_sex],
    stool       = c(Stool_Stabilizer = 'in stabilizer', Dry_Stool = 'dry')[meta$sampletype],
    stringsAsFactors = FALSE )

  save_project(
    key      = 'ecam-infants',
    folder   = 'Human/Gut',
    counts   = counts,
    metadata = md,
    taxonomy = taxa,
    id       = 'ECAM: antibiotics, birth mode and diet in the infant gut\'s first two years',
    comment  = describe(
      about = c(
        'Stool 16S rRNA gene (V4) sequence variants (Deblur, 150 nt) of', nrow(md), 'samples from',
        length(unique(md$infant)), 'US infants (`infant`), collected about monthly from birth',
        'through two years of age (`month` of life, and the exact `age_months`). The infants were',
        'born vaginally or by cesarean section (`delivery`) and were mainly fed breast milk or',
        'formula in their first three months (`diet`); `antibiotics` says whether any of an',
        'infant\'s samples was recorded as exposed to antibiotics. With `sex`, and whether the stool',
        'was kept dry or in a stabilizer (`stool`). The mothers\' samples, repeats and samples',
        'without diet and antibiotic records are left out, as are variants seen in fewer than three',
        'samples.'),
      publication = c(
        'Bokulich NA, Chung J, Battaglia T, Henderson N, Jay M, Li H, Lieber AD, Wu F,',
        'Perez-Perez GI, Chen Y, Schweizer W, Zheng X, Contreras M, Dominguez-Bello MG, Blaser MJ',
        '(2016). Antibiotics, birth mode, and diet shape microbiome maturation during early life.',
        '*Science Translational Medicine* 8(343), 343ra82.', doi('10.1126/scitranslmed.aad7121')),
      data = c(
        'sample information and the Deblur tables of its five preparations',
        sprintf('from [Qiita study 10249](%spublic/?study_id=10249),', qiita),
        'under the Qiita', paste0(qiita_bsd, '.'), gg2_cite),
      reads = 'EBI ENA [ERP016173](https://www.ebi.ac.uk/ena/browser/view/ERP016173).' ))
})


#______________________________________________________________________________
# Infant gut microbiome and malaria in the Democratic Republic of Congo.
#______________________________________________________________________________

local({

  zenodo <- 'https://zenodo.org/records/19634459/files/'
  ps   <- readRDS(fetch(paste0(zenodo, 'psCombinedCongo_V5.rds?download=1'), 'a46c9d2d5de52496df2e1ab0b3c5a52f'))
  risk <- read.csv(fetch(paste0(zenodo, 'working_malaria_risk_score.csv?download=1'), 'c5019979d60cc71f2803a42a617f18c3'))

  # A phyloseq object, read without phyloseq: its slots are attributes.
  otu    <- attr(ps, 'otu_table')
  counts <- t(matrix(as.numeric(unclass(otu)), nrow = dim(otu)[[1]], dimnames = dimnames(otu)))
  sam    <- attr(ps, 'sam_data')
  meta   <- as.data.frame(
    setNames(lapply(seq_along(attr(sam, 'names')), function (i) sam[[i]]), attr(sam, 'names')),
    row.names = attr(sam, 'row.names'), check.names = FALSE )
  taxa   <- as.data.frame(unclass(attr(ps, 'tax_table')), stringsAsFactors = FALSE)

  # The infants' samples, without the mock communities and the extraction,
  # sequencing and sample replicates; and, as the authors did, only
  # bacteria and archaea, without mitochondria and chloroplasts.
  meta <- meta[meta$Type == 'sample', ]
  taxa[] <- lapply(taxa, function (x) ifelse(is.na(x) | x == '', NA, x))
  keep <- taxa$Kingdom %in% c('Bacteria', 'Archaea') &
    !grepl('mitochondria|chloroplast', paste(taxa$Order, taxa$Family, taxa$Genus), ignore.case = TRUE)
  counts <- counts[keep, rownames(meta)]
  taxa   <- taxa[keep, ]
  taxa$Species <- ifelse(is.na(taxa$Genus) | is.na(taxa$Species), NA, paste(taxa$Genus, taxa$Species))

  # The features are full-length 16S sequences: ASV1, ASV2, ... by abundance.
  ord    <- order(-rowSums(counts))
  counts <- counts[ord, ]
  taxa   <- taxa[ord, ]
  rownames(counts) <- rownames(taxa) <- paste0('ASV', seq_len(nrow(counts)))

  # Visits: the routine ones at 2 or 6 weeks, 3, 6 and 12 months, the sick
  # visits with malaria (MV) and the visits after its treatment (PT).
  time <- meta$Time
  visit_type <- ifelse(grepl('PT', time), 'post-treatment', ifelse(grepl('MV', time), 'malaria', 'routine'))
  yesno <- function (x, yes, no) ifelse(x %in% yes, 'yes', ifelse(x %in% no, 'no', NA))
  status <- with(meta, ifelse(
    Malaria == 'No', 'never',
    ifelse(DuringMalaria %in% 'Yes', 'during',
      ifelse(BeforeMalaria %in% 'Yes', 'before', 'after') )))

  md <- data.frame(
    row.names     = rownames(meta),
    infant        = meta$Individual,
    timepoint     = ifelse(visit_type == 'routine', time, NA),
    visit_type    = visit_type,
    age_weeks     = as.numeric(meta$CalculatedWeeks),
    malaria       = tolower(meta$Malaria),
    malaria_stage = status,
    sex           = c(F = 'female', M = 'male')[meta$Baby.sex.x],
    bednet        = c(`Siku zote` = 'always', `Busiku tu` = 'nights only',
                      `Mara fulani` = 'sometimes', `Halalake kamwe` = 'never')[meta$X27_Bednet.y],
    antibiotics   = c(`0` = 'no', `1` = 'yes')[as.character(meta$Med_Antibiotic)],
    breastfed     = yesno(meta$X28a_StillBreastfed.y, 'Ndio', 'Apana'),
    risk_score    = as.numeric(risk$malaria_risk_score[match(meta$Individual, risk$Individual)]),
    seq_round     = as.character(meta$SeqRound),
    stringsAsFactors = FALSE )

  save_project(
    key      = 'congo-malaria',
    folder   = 'Human/Gut',
    counts   = counts,
    metadata = md,
    taxonomy = taxa[, c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species')],
    id       = 'Infant gut microbiome and malaria in the Democratic Republic of Congo',
    comment  = describe(
      about = c(
        'Full-length 16S rRNA gene amplicon sequence variants (PacBio) of', nrow(md), 'stool samples',
        'from', length(unique(md$infant)), 'infants (`infant`) followed from birth through their first',
        'year in malaria-endemic eastern DR Congo. Routine visits (`timepoint`: 6W, 3M, 6M, 1Y) are joined',
        'by sick visits with malaria and visits after its treatment (`visit_type`). `malaria` says',
        'whether the infant had malaria in its first year, and `malaria_stage` places each sample:',
        'never (infant stayed free of malaria), before, during or after its first episode. With',
        'sex, bed net use (`bednet`), antibiotics, breastfeeding, a household malaria',
        '`risk_score` (0 to 6) and the sequencing round. Mock communities and replicates are left out.'),
      publication = c(
        'Dutton CL, Follis M, Munaweera J, Maisha FM, Mulligan CJ, Moore JM (2026). The gut',
        'microbiome in early life predicts malaria susceptibility. *Frontiers in Cellular and',
        'Infection Microbiology* 16, 1769376.', doi('10.3389/fcimb.2026.1769376')),
      data = c(
        'the authors\' phyloseq object (ASV table, SILVA 138.1 taxonomy, metadata) and risk scores,',
        'from Zenodo', paste0(doi('10.5281/zenodo.19634459'), ','), 'under', paste0(cc_by, '.')),
      reads = paste0(bioproject('PRJNA903474'), '.') ))
})
