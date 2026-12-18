#______________________________________________________________________________
# Tara Oceans: 16S rRNA gene fragments (miTAGs) from shotgun metagenomes of
# the sunlit and twilight ocean (Sunagawa et al. 2015).
#______________________________________________________________________________

local({

  zenodo <- 'https://zenodo.org/api/records/24029786/files/%s/content'

  mitag <- read.delim(
    gzfile(fetch(sprintf(zenodo, 'miTAG.taxonomic.profiles.release.tsv.gz'), '6d3356650ce26f13ebb500b12c9c541f')),
    check.names = FALSE )
  tables <- fetch(sprintf(zenodo, 'OM.CompanionTables.xlsx'), '80ed8e50faf2ba77402bd000ff4927e3')
  w1 <- as.data.frame(readxl::read_excel(tables, 'Table W1'))   # samples
  w8 <- as.data.frame(readxl::read_excel(tables, 'Table W8', na = c('', 'NA')))   # environment

  # Counts of miTAGs per SILVA 115 97% OTU, named by its reference sequence.
  # The first row holds the miTAGs that matched no OTU.
  counts <- as.matrix(mitag[, -(1:7)])
  rownames(counts) <- mitag$OTU.rep
  counts <- counts[rownames(counts) != 'unclassified', ]

  # 35,650 OTUs is too many for a small file: keep those seen in at least
  # 10 of the 139 samples, which hold 98.8% of the miTAGs.
  counts <- counts[rowSums(counts > 0) >= 10, ]

  taxa <- mitag[match(rownames(counts), mitag$OTU.rep), c('Domain', 'Phylum', 'Class', 'Order', 'Family', 'Genus')]
  rownames(taxa) <- rownames(counts)
  taxa[] <- lapply(taxa, function (x)
    ifelse(x %in% c('undef', '') | grepl('^(uncultured|unidentified|Incertae Sedis)', x), NA, x))

  # Sample descriptions (W1) and their environment (W8, by PANGAEA id).
  names(w1) <- c('sample', 'biosample', 'run', 'ena', 'pangaea', 'pangaea_url', 'Station', 'date',
                 'Latitude', 'Longitude', 'Depth_m', 'feature', 'size_lo', 'size_hi', 'Biome',
                 'Ocean_region', 'biome_mrgid')
  w1 <- w1[match(colnames(counts), w1$sample), ]
  env <- w8[match(w1$pangaea, w8[['PANGAEA Sample ID']]), -(1:2)]
  env[] <- lapply(env, as.numeric)   # in case W8's footnotes, in its last rows, make a column text

  # "(SRF) surface water layer (ENVO:00002042)": the code in brackets.
  # "(NAO) North Atlantic Ocean [MRGID:1912]": the name.
  layer <- sub('^\\((\\w+)\\).*$', '\\1', w1$feature)

  meta <- data.frame(
    row.names     = w1$sample,
    Station       = sub('^TARA_0*', '', w1$Station),
    Layer         = layer,
    Oxygen_minimum_zone = ifelse(grepl('oxygen minimum zone', w1$feature), 'yes', 'no'),
    Size_fraction = paste0(w1$size_lo, '-', w1$size_hi, ' um'),
    Ocean_region  = trimws(sub('^\\(\\w+\\) ([^[]+).*$', '\\1', w1$Ocean_region)),
    Biome         = sub(' Biome$', '', w1$Biome),
    Latitude      = as.numeric(w1$Latitude),
    Longitude     = as.numeric(w1$Longitude),
    Depth_m       = as.numeric(w1$Depth_m),
    Temperature_C       = env[['Mean_Temperature [deg C]*']],
    Salinity_PSU        = env[['Mean_Salinity [PSU]*']],
    Oxygen_umol_kg      = env[['Mean_Oxygen [umol/kg]*']],
    Nitrate_umol_L      = env[['Mean_Nitrates[umol/L]*']],
    Nitrite_umol_L      = env[['NO2 [umol/L]**']],
    Phosphate_umol_L    = env[['PO4 [umol/L]**']],
    Silicate_umol_L     = env[['SI [umol/L]**']],
    Mixed_layer_depth_m = env[['Mean Depth MLD Sigma [m]*']],
    Max_chlorophyll_depth_m = env[['Mean Depth Max Fluo [m]*']],
    Bacteria_cells_mL   = env[['FC - bacteria [cells/mL]']],
    check.names = FALSE, stringsAsFactors = FALSE )

  save_project(
    key      = 'tara-oceans',
    folder   = 'Aquatic/Marine',
    counts   = counts,
    metadata = meta,
    taxonomy = taxa,
    id       = 'Tara Oceans: prokaryotes of the global ocean, 16S fragments from shotgun metagenomes',
    comment  = describe(
      about = c(
        'Shotgun metagenomes of 139 prokaryote-enriched seawater samples (0.22 to 1.6 or 3 um,',
        '`Size_fraction`) from 67 stations of the *Tara* Oceans expedition (`Station`), in eight',
        'oceans and seas (`Ocean_region`). The counts are miTAGs: metagenomic reads that carry part',
        'of the 16S rRNA gene, assigned to SILVA 115 97% OTUs (named by their reference sequence)',
        'with SILVA\'s taxonomy. `Layer` is the depth: surface water (SRF, 5 m), deep chlorophyll',
        'maximum (DCM), the mixed layer (MIX) or the mesopelagic zone (MES, 250 to 1000 m); the',
        'paper found that temperature (`Temperature_C`) and depth drive the communities. With',
        'the Longhurst biome, position, and the water\'s oxygen, nutrients and bacterial cell',
        'counts. Of the 35,650 OTUs, the 10,830 seen in at least 10 samples are kept (98.8% of',
        'the miTAGs).'),
      publication = c(
        'Sunagawa S, Coelho LP, Chaffron S, Kultima JR, Labadie K, Salazar G, et al. (2015).',
        'Structure and function of the global ocean microbiome. *Science* 348, 1261359.',
        doi('10.1126/science.1261359')),
      data = c(
        'the miTAG OTU table and companion tables W1 and W8 released with the paper, deposited',
        'by the Sunagawa lab on Zenodo',
        paste0(doi('10.5281/zenodo.24029786'), ','), 'under', paste0(cc_by, '.')),
      reads = 'ENA, under the sample and run accessions of companion table W1.' ))
})


#______________________________________________________________________________
# Colorectal cancer: mOTUs profiles of the fecal shotgun metagenomes of nine
# case-control cohorts (Wirbel et al. 2019).
#______________________________________________________________________________

local({

  zenodo <- 'https://zenodo.org/api/records/%s/files/%s/content'

  meta <- read.delim(fetch(sprintf(zenodo, 3517209, 'meta_all.tsv'), 'da18b10fdabae6308329e80b73991f84'))
  motus <- read.delim(
    fetch(sprintf(zenodo, 3517209, 'species_profiles_g2_l75_motus2.0.0.tsv'), '7c754ad66c39d4f13da4d0df1549bd76'),
    row.names = 1, check.names = FALSE )

  # The mOTUs 2.0.0 database (954 MB), for the lineages of the mOTUs: of the
  # reference mOTUs (ref_mOTU_*), each a species, and of the mOTUs known only
  # from metagenomes (meta_mOTU_*), classified down to the lowest rank known.
  db <- fetch(sprintf(zenodo, 1287293, 'db_mOTU_v2.0.0.tar.gz'), 'bb1eeb6025eece5f2f7ac23497637317')
  tmp <- tempfile()
  files <- c(ref = 'db_mOTU/prok-refdb-v11.0.0_specI-v2_taxonomy_v1.map', meta = 'db_mOTU/mOTULG.taxonomy')
  untar(db, files = files, exdir = tmp)
  lineages <- lapply(file.path(tmp, files), read.delim, check.names = FALSE, colClasses = 'character')
  unlink(tmp, recursive = TRUE)

  # meta_all.tsv also lists cohorts of other diseases (type 2 diabetes,
  # Parkinson's, IBD) that the paper used as negative controls: only the
  # colorectal cancer cohorts here.
  meta <- meta[grepl('CRC', meta$Study), ]
  rownames(meta) <- meta$Sample_ID
  counts <- as.matrix(motus[, rownames(meta)])
  counts <- counts[rownames(counts) != '-1', ]   # reads of no mOTU
  counts <- counts[, colSums(counts) > 0]        # one sample of US-CRC-2
  meta   <- meta[colnames(counts), ]

  # "Kandleria vitulina [ref_mOTU_v2_0001]": the mOTU's id in brackets.
  ranks <- c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species')
  lin <- rbind(
    setNames(lineages[[1]][, c('ref-mOTU_v2_ID', 'kingdom', 'phylum', 'class', 'order', 'family', 'genus', 'mOTU')], c('id', ranks)),
    setNames(lineages[[2]][, c('meta-mOTU_v2_ID', 'kingdom', 'phylum', 'class', 'order', 'family', 'genus', 'mOTU')], c('id', ranks)) )
  id <- sub('^.*\\[(.+)\\]$', '\\1', rownames(counts))
  stopifnot(all(id %in% lin$id))
  taxa <- lin[match(id, lin$id), ranks]
  rownames(taxa) <- rownames(counts)
  # "1224 Proteobacteria" (an NCBI taxid, then the name), "NA unknown
  # Alphaproteobacteria" or "NA Clostridiales incertae sedis" where the
  # rank is not known.
  taxa[] <- lapply(taxa, function (x) {
    x <- sub('^\\S+ ', '', x)
    ifelse(grepl('^unknown |incertae sedis', x, ignore.case = TRUE), NA, x) })

  # Diabetes and vegetarian diet are 0 or 1. External_ID repeats the sample
  # names of the original studies; Library_Size and TNM_stage repeat what
  # the counts and AJCC_stage say; Smoking's codes are not documented.
  yes_no <- function (x) ifelse(is.na(x), NA, ifelse(x == 1, 'yes', 'no'))
  country <- c(AUS = 'Austria', CAN = 'Canada', CHI = 'China', FRA = 'France', GER = 'Germany',
               ITA = 'Italy', JP = 'Japan', USA = 'USA')
  meta <- data.frame(
    row.names    = rownames(meta),
    Study        = meta$Study,
    Group        = meta$Group,
    Country      = unname(country[meta$Country]),
    Age          = meta$Age,
    Gender       = meta$Gender,
    BMI          = meta$BMI,
    AJCC_stage   = meta$AJCC_stage,
    Localization = ifelse(meta$Localization %in% 'TODO', NA, meta$Localization),
    Sampling_rel_to_colonoscopy = tolower(meta$Sampling_rel_to_colonoscopy),
    FOBT         = meta$FOBT,
    Diabetes     = yes_no(meta$Diabetes),
    Vegetarian   = yes_no(meta$Vegetarian),
    stringsAsFactors = FALSE )
  stopifnot(!anyNA(meta$Country))

  save_project(
    key      = 'crc-shotgun',
    folder   = 'Human/Gut',
    counts   = counts,
    metadata = meta,
    taxonomy = taxa,
    id       = 'Colorectal cancer: shotgun metagenomes of stool in nine case-control studies',
    comment  = describe(
      about = c(
        'Species-level mOTUs 2.0 profiles (counts of reads on single-copy marker genes) of the',
        'stool shotgun metagenomes of 967 people in nine colorectal cancer case-control studies',
        '(`Study`) from eight countries, as the paper\'s authors released them. `Group` is',
        'CRC (colorectal cancer), CTR (tumour-free control), ADA (adenoma; in',
        'FR-CRC, a large one) or NAA (a small, non-advanced adenoma, FR-CRC only). With age,',
        'gender, BMI, the tumour\'s stage (`AJCC_stage`) and site (`Localization`: left or right',
        'colon, rectum), whether the stool was taken before or after colonoscopy, and, for some',
        'studies, the fecal occult blood test, diabetes and a vegetarian diet. The paper\'s other',
        'cohorts, of other diseases, the reads that matched no mOTU, and one sample that had no',
        'other reads are left out. Taxonomy',
        'from the mOTUs 2.0.0 database; mOTUs known only from metagenomes (`meta_mOTU`) are',
        'named "unknown" and the lowest rank they are known at.'),
      publication = c(
        'Wirbel J, Pyl PT, Kartal E, Zych K, Kashani A, Milanese A, et al. (2019). Meta-analysis',
        'of fecal metagenomes reveals global microbial signatures that are specific for colorectal',
        'cancer. *Nature Medicine* 25, 679-689.', doi('10.1038/s41591-019-0406-6')),
      data = c(
        'the authors\' mOTUs profiles and metadata, from Zenodo', paste0(doi('10.5281/zenodo.3517209'), ','),
        'and the taxonomy of the mOTUs 2.0.0 database (Milanese et al. 2019), from Zenodo',
        paste0(doi('10.5281/zenodo.1287293'), ','), 'both under', paste0(cc_by, '.')),
      reads = 'ENA and NCBI SRA, under the accessions of the original studies listed in the paper.' ))
})


#______________________________________________________________________________
# Baltic Sea sediments: mOTUs profiles of the shotgun metagenomes of surface
# sediment along the salinity gradient (Serrana et al. 2025). The authors
# published relative abundances only.
#______________________________________________________________________________

local({

  xlsx <- fetch('https://ndownloader.figshare.com/files/53454161', 'c750cb1e8a7f20dc77fb7e5615d3229d')
  s1 <- as.data.frame(readxl::read_excel(xlsx, 'S1', skip = 2))   # samples and environment
  s3 <- as.data.frame(readxl::read_excel(xlsx, 'S3', skip = 2))   # mOTUs, relative abundances

  s1 <- s1[!is.na(s1$Site), ]
  rownames(s3) <- s3[['#mOTU']]
  ranks  <- c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species')
  counts <- as.matrix(s3[, s1$Site])

  # "g__Comamonadaceae gen. incertae sedis", "s__Unassigned": not known.
  # The row "unassigned" is the share of the marker gene reads that matched
  # no mOTU; it is kept, so that each sample sums to 1.
  taxa <- s3[, ranks]
  taxa[] <- lapply(taxa, function (x) {
    x <- sub('^[a-z]__', '', x)
    ifelse(grepl('incertae sedis|^Unassigned$', x), NA, x) })

  # TN and TC are given twice; the columns marked (%) are kept. Distance
  # is not explained.
  meta <- data.frame(
    row.names     = s1$Site,
    Region        = s1$Region,
    Station       = s1$Station,
    Latitude      = s1$Latitude,
    Longitude     = s1$Longitude,
    Depth_m       = s1$Depth,
    Salinity      = s1$Salinity,
    Temperature_C = s1$Temperature,
    O2_mg_L       = s1$O2,
    TN_percent    = s1[['TN (%)']],
    TC_percent    = s1[['TC (%)']],
    CN_ratio      = s1[['C/N Ratio']],
    d15N          = s1[['Delta 15N']],
    d13C          = s1[['Delta 13C']],
    stringsAsFactors = FALSE )

  save_project(
    key      = 'baltic-sediment',
    folder   = 'Aquatic/Sediment',
    counts   = counts,
    metadata = meta,
    taxonomy = taxa,
    id       = 'Baltic Sea sediments along the salinity gradient: shotgun metagenomes (relative abundances)',
    comment  = describe(
      about = c(
        'mOTUs 3 profiles of the shotgun metagenomes of the top 2 cm of soft-bottom sediment at 59',
        'stations along about 1,150 km of the Baltic Sea, sampled in May and June 2019, from the',
        'nearly fresh Bothnian Bay in the north to the Southern Baltic. **The values are relative',
        'abundances** (each sample sums to 1), as the authors published them, not counts; the',
        'feature `unassigned` is the share that matched no mOTU. `Region` groups the stations',
        '(eight regions, two of them hypoxic "dead zones"); `Salinity` is the main gradient, with',
        'water depth, bottom water temperature and oxygen, and the sediment\'s total nitrogen and',
        'carbon and their isotopes. The paper found that salinity shaped the communities.'),
      publication = c(
        'Serrana JM, Nascimento FJA, Dessirier B, Broman E, Posselt M (2025). Environmental',
        'drivers of the resistome across the Baltic Sea. *Microbiome* 13, 92.',
        doi('10.1186/s40168-025-02086-x')),
      data = c(
        'Supplementary Tables S1 (metadata) and S3 (mOTUs profiles) of the paper, from figshare',
        paste0(doi('10.6084/m9.figshare.28738859.v1'), ','), 'under', paste0(cc_by, '.')),
      reads = 'ENA project [PRJEB41834](https://www.ebi.ac.uk/ena/browser/view/PRJEB41834).' ))
})


#______________________________________________________________________________
# Food metagenomes: MetaPhlAn 4 profiles of the shotgun metagenomes of the
# curatedFoodMetagenomicData (cFMD) release of Carlino et al. 2024. The
# authors published relative abundances (percent) only.
#______________________________________________________________________________

local({

  zip  <- fetch('https://zenodo.org/api/records/13312754/files/SegataLab/cFMD-v1.1.0.zip/content',
                'dc3957e28d91c383245d069a7d2fd84e')
  dir  <- tempfile()
  unzip(zip, exdir = dir)
  root <- list.dirs(dir, recursive = FALSE)
  prof <- read.delim(file.path(root, 'cFMD_taxonomic_profiles.tsv'), row.names = 1,
                     check.names = FALSE, colClasses = 'character')
  meta <- read.delim(file.path(root, 'cFMD_metadata.tsv'), na.strings = '', encoding = 'UTF-8')
  unlink(dir, recursive = TRUE)

  # The profile's first rows are metadata; then one row per species-level
  # genome bin (SGB), named by its full lineage ending in "|t__SGB223".
  sgb    <- grepl('|t__', rownames(prof), fixed = TRUE)
  counts <- apply(as.matrix(prof[sgb, ]), 2, as.numeric)
  rownames(counts) <- sub('^.*\\|t__', '', rownames(prof)[sgb])

  rownames(meta) <- paste0(meta$dataset_name, '__', meta$sample_id)
  meta <- meta[colnames(counts), ]

  # 2,482 samples is too many: at most 200 of each food `type`, drawn at
  # random. This thins cheese (1,000+), water kefir and kefir only.
  set.seed(1)
  keep <- unlist(lapply(split(seq_len(nrow(meta)), meta$type), function (i)
    if (length(i) > 200) sort(sample(i, 200)) else i ))
  keep   <- sort(keep)
  meta   <- meta[keep, ]
  counts <- counts[, keep]

  # "k__Bacteria|...|g__Lactococcus|s__Lactococcus_lactis|t__SGB7985". The
  # bins of species, genera, families... without a name are "GGB1234",
  # "FGB567" and so on, and species "GGB1234_SGB5678".
  ranks <- c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species')
  lineage <- strsplit(sub('\\|t__.*$', '', rownames(prof)[sgb]), '|', fixed = TRUE)
  taxa <- as.data.frame(t(vapply(lineage, function (p) {
    p <- gsub('_', ' ', sub('^[a-z]__', '', p))
    ifelse(grepl('^[A-Z]*GB[0-9]|\\bSGB[0-9]|unclassified', p), NA, p) }, character(7))))
  dimnames(taxa) <- list(rownames(counts), ranks)

  meta <- data.frame(
    row.names = rownames(meta),
    Category  = meta$category,
    Type      = meta$type,
    Subtype   = meta$subtype,
    Fermented = ifelse(meta$fermented.non.fermented == 'F', 'yes', 'no'),
    Country   = meta$country,
    Dataset   = meta$dataset_name,
    stringsAsFactors = FALSE )

  save_project(
    key      = 'cfmd-food',
    folder   = 'Food',
    counts   = counts,
    metadata = meta,
    taxonomy = taxa,
    id       = 'Food microbiomes: shotgun metagenomes of cheese, kefir, meat and other foods (relative abundances)',
    comment  = describe(
      about = c(
        'MetaPhlAn 4 profiles of shotgun metagenomes of foods: species-level genome bins (SGBs) of',
        'bacteria, archaea and fungi. **The values are relative abundances in percent** (each',
        'sample sums to 100), as the authors published them, not counts. `Category` is the kind',
        'of food (dairy, fermented beverages, fermented meat, meat, fermented grains, fish, ...),',
        '`Type` and `Subtype` say more (cheese, water kefir, salami, sourdough, ...), `Fermented`',
        'whether it is, `Dataset` the study it came from (published ones, and new ones of the EU',
        'MASTER project), and `Country` where (ISO 3166 codes). Of the 2,482 profiled samples, at most',
        '200 of each `Type` were drawn at random, which leaves fewer of the cheeses, water kefirs',
        'and kefirs.'),
      publication = c(
        'Carlino N, Blanco-Miguez A, Puncochar M, Mengoni C, Pinto F, Tatti A, et al. (2024).',
        'Unexplored microbial diversity from 2,500 food metagenomes and links with the human',
        'microbiome. *Cell* 187, 5775-5795.', doi('10.1016/j.cell.2024.07.039')),
      data = c(
        'the taxonomic profiles and metadata of curatedFoodMetagenomicData (cFMD) v1.1.0, the',
        'release of the paper, from Zenodo', paste0(doi('10.5281/zenodo.13312754'), ','),
        'under', paste0(cc_by, '.')),
      reads = 'NCBI SRA and ENA, under the run accessions in cFMD\'s `cFMD_metadata.tsv`.' ))
})
