#______________________________________________________________________________
# Plant-associated and soil microbiomes (amplicons), in the public
# collections Plant and Soil.
#______________________________________________________________________________


# A lineage per feature, from strings such as "k__Bacteria; p__Firmicutes"
# or "D_0__Bacteria; D_1__Firmicutes", or from a data frame of ranks.
# Prefixes are dropped, and names that say nothing ("uncultured bacterium",
# "unidentified", "Unknown", "Ambiguous_taxa") are NA.
ps_taxa <- function (x, ranks, ids = names(x)) {
  force(ids)
  if (is.character(x) && is.null(dim(x))) {
    x <- t(vapply(strsplit(x, ';', fixed = TRUE), function (p)
      trimws(c(p, rep(NA, length(ranks)))[seq_along(ranks)]), character(length(ranks)) ))
  }
  x <- as.matrix(x)
  x[] <- sub('^([a-z]|D_[0-9]+)__', '', x)
  x[] <- gsub('_', ' ', x, fixed = TRUE)
  x[] <- trimws(x)
  junk <- '^$|^(uncultured|unidentified|unknown|unclassified|metagenome|ambiguous taxa|incertae sedis)|^[A-Za-z]+ sp$'
  x[grepl(junk, x, ignore.case = TRUE)] <- NA
  dimnames(x) <- list(ids, ranks)
  as.data.frame(x, stringsAsFactors = FALSE)
}

# One file out of a zip archive, unpacked into a temporary directory.
ps_unzip <- function (zip, file) {
  dir <- tempfile()
  utils::unzip(zip, files = file, exdir = dir, junkpaths = TRUE)
  file.path(dir, basename(file))
}

# A phyloseq object read without phyloseq: its slots are attributes.
ps_slot <- function (ps, slot) {
  x <- attr(ps, slot)
  if (slot == 'phy_tree') return(x)
  taxa_rows <- isTRUE(attr(x, 'taxa_are_rows'))
  x <- unclass(x)
  attributes(x) <- attributes(x)[c('dim', 'dimnames')]
  if (slot == 'otu_table' && !taxa_rows) x <- t(x)
  x
}


#______________________________________________________________________________
# Common bean rhizosphere across four US growing regions (Stopnisek & Shade
# 2021): bacteria (16S) and fungi (ITS) of the same samples, two projects in
# the public collection Plant > Common bean (folder Plant/Common_bean).
#______________________________________________________________________________

local({

  repo <- paste0('https://raw.githubusercontent.com/ShadeLab/PAPER_Stopnisek_2019_BeanBiogeography/',
                 '0d22737dc6640e114d2a403878b44984432fca82/Data/')
  keys <- c('bean-rhizo-16s', 'bean-rhizo-its')

  # The samples' metadata. A sample's `site` gives its place: the authors'
  # `location` column names the wrong place for two of the bulk soils, and
  # their weather columns are empty for all but one site.
  tidy_map <- function (file) {
    map <- read.delim(file, row.names = 1, check.names = FALSE)
    places <- c(SVREC = 'Saginaw, MI', MRF = 'Montcalm, MI', CO = 'Fort Collins, CO',
                NE = 'Scottsbluff, NE', WA = 'Othello, WA')
    data.frame(
      row.names     = rownames(map),
      Site          = unname(places[map$site]),
      State         = sub('.*, ', '', unname(places[map$site])),
      Compartment   = map$soil,
      Genotype      = map$bean,
      Plot          = map$plot,
      Fertilization = map$fertilization,
      Rotation      = ifelse(map$rotation == '', NA, map$rotation),
      Irrigation    = ifelse(map$irrigation == 'irrigation', 'yes', 'no'),
      Seq_run       = map$seq_run,
      Latitude      = map$Lat,
      Longitude     = map$Long,
      pH            = map$pH,
      OM_percent    = map$OM,
      P_ppm         = map$P,
      K_ppm         = map$K,
      Ca_ppm        = map$Ca,
      Mg_ppm        = map$Mg,
      NO3_ppm       = map$NO3,
      NH4_ppm       = map$NH4,
      N_percent     = map$Nitrogen,
      stringsAsFactors = FALSE )
  }

  about <- function (what, n, key) c(
    what, 'of the rhizosphere of two common bean (*Phaseolus vulgaris*) genotypes',
    '(`Genotype`: CELRK, a kidney bean of the Andean gene pool, and Eclipse, a black bean of',
    'the Mesoamerican pool), grown in 2017 at five research farms in four major US growing',
    'regions (`Site`, `State`: Michigan, Nebraska, Colorado and Washington), with bulk soil of',
    sprintf('each field (`Compartment`). %d samples, with each field\'s management', n),
    '(fertilization, rotation, irrigation) and soil chemistry.',
    'The study asked which microbes are found in the bean rhizosphere wherever the plant grows. The',
    'other kingdom of the same samples is the public project',
    paste0('`', setdiff(keys, key), '`.') )
  publication <- c(
    'Stopnisek N, Shade A (2021). Persistent microbiome members in the common bean rhizosphere:',
    'an integrated analysis of space, time, and plant genotype. *The ISME Journal* 15(9),',
    '2708-2722.', doi('10.1038/s41396-021-00955-5'))
  data <- function (what) c(
    'the authors\'', what, 'from their GitHub repository',
    '[ShadeLab/PAPER_Stopnisek_2019_BeanBiogeography](https://github.com/ShadeLab/PAPER_Stopnisek_2019_BeanBiogeography)',
    'at commit `0d22737`, under the MIT licence.')
  reads <- paste0(bioproject('PRJNA524532'), '.')


  # Bacteria and archaea: 16S rRNA gene (V4) OTUs, SILVA 132 taxonomy and
  # the authors' tree. As the authors did, leave out mitochondria and
  # chloroplasts, and SVERCc1, a sample with few reads that was sequenced
  # again (SVERCc1c16S).
  otu  <- read.delim(fetch(paste0(repo, 'OTU_table_US.txt'), 'e8b1e3f4797e531d35dc4c56599e5510'),
                     row.names = 1, check.names = FALSE)
  otu  <- otu[!grepl('Mitochondria|Chloroplast', otu$taxonomy), ]
  meta <- tidy_map(fetch(paste0(repo, 'map.txt'), '925b929c99cf51e641839d95bdc75ade'))
  meta <- meta[setdiff(rownames(meta), 'SVERCc1'), ]
  counts <- as.matrix(otu[, rownames(meta)])

  # To keep the file small: the OTUs with fewer than 10 reads in all the
  # samples together (12,875 of 28,928 OTUs, 1% of the reads).
  counts <- counts[rowSums(counts) >= 10, ]
  taxa   <- ps_taxa(stats::setNames(otu$taxonomy, rownames(otu)),
                    c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species'))
  taxa$Species <- NULL   # SILVA's level 7 names no species here, only "uncultured bacterium".

  # The tree spells the de novo OTUs in capitals: OTU_DN_11145 for OTU_dn_11145.
  tree <- read_tree(fetch(paste0(repo, 'tree.nwk'), '073eb77fd3b5904fac2f70ff10ce4685'))
  tips <- gsub("'", '', tree$tip.label, fixed = TRUE)
  tree$tip.label <- rownames(otu)[match(toupper(tips), toupper(rownames(otu)))]
  stopifnot(!anyNA(tree$tip.label))

  save_project(
    key      = keys[[1]],
    folder   = 'Plant/Common_bean',
    counts   = counts,
    metadata = meta,
    taxonomy = taxa,
    tree     = tree,
    id       = 'Bacteria of the common bean rhizosphere across four US growing regions',
    comment  = describe(
      about = c(about('Bacterial and archaeal 16S rRNA gene (V4) OTUs', nrow(meta), keys[[1]]),
        'Three of the Saginaw rhizosphere samples were sequenced twice (`Seq_run`); as in the',
        'paper, both runs are here, except the first run of SVERC_1, which had few reads.',
        'To keep the file small, the OTUs with fewer than 10 reads in all the samples together',
        '(12,875 of 28,928, with 1% of the reads) are left out.'),
      publication = publication,
      data        = data('OTU table (97% OTUs, SILVA 132 taxonomy), tree and sample map'),
      reads       = reads ))


  # Fungi: ITS OTUs with the authors' consensus taxonomy (no tree).
  otu  <- as.matrix(read.delim(fetch(paste0(repo, 'OTU_table_ITS.txt'), '35c1f3d2367dece4c6d57d7a5dec9df7'),
                               row.names = 1, check.names = FALSE))
  meta <- tidy_map(fetch(paste0(repo, 'map_ITS.txt'), 'b7b032ab03e5bf4d4e9d6901b99d11e4'))
  tax  <- read.csv(fetch(paste0(repo, 'consensus_taxonomy_latest.csv'), '0f1d341c58097f6de2b5d4705cf71580'),
                   row.names = 1, check.names = FALSE, encoding = 'UTF-8')
  taxa <- ps_taxa(tax[rownames(otu), ], names(tax), rownames(otu))

  save_project(
    key      = keys[[2]],
    folder   = 'Plant/Common_bean',
    counts   = otu[, rownames(meta)],
    metadata = meta,
    taxonomy = taxa,
    id       = 'Fungi of the common bean rhizosphere across four US growing regions',
    comment  = describe(
      about = c(about('Fungal ITS OTUs', nrow(meta), keys[[2]]),
        'Three of the Saginaw rhizosphere samples were sequenced twice (`Seq_run`).'),
      publication = publication,
      data        = data('ITS OTU table, consensus taxonomy and sample map'),
      reads       = reads ))
})


#______________________________________________________________________________
# Eastern hemlock needles with and without the insecticide dinotefuran (Burke
# et al. 2024): bacteria (16S) and fungi (ITS), two projects in the public
# collection Plant > Hemlock (folder Plant/Hemlock).
#______________________________________________________________________________

local({

  zenodo <- 'https://zenodo.org/records/10480607/files/'
  keys   <- c('hemlock-leaf-16s', 'hemlock-leaf-its')

  # Each tree's photosynthesis and water status, from the authors' file of
  # tree means: tree C-A is the control tree a, X-A the treated tree g.
  phys <- read.csv(fetch(paste0(zenodo, 'Hemlock%20Dinotefuran%20Plant%20Means.csv'),
                         '1ff64afb6108572950026159fb7025f9'))
  phys$Tree <- letters[match(phys$PlantID, c(paste0('C-', LETTERS[1:6]), paste0('X-', LETTERS[1:6])))]

  studies <- list(
    list(key = keys[[1]], what = 'Bacterial 16S rRNA gene', title = 'Bacteria',
         tab  = c('Hemlock_Dinotefuran_zotu_table_BAC_noplastid_verified.csv', '190692101ab1f718d047a3a6aa7fe7ce'),
         tax  = c('Hemlock_Dinotefuran_zOTU_taxa_BAC_sintax_noplastid_verified_organized.csv', '0074f5ad66e78b07bac2bcf777667a19'),
         meta = c('Hemlock_Dinotefuran_BAC_metadata.csv', '0c98769ea1098968a7c82b7160014660'),
         note = 'Chloroplast and mitochondrial sequences were removed by the authors.'),
    list(key = keys[[2]], what = 'Fungal ITS', title = 'Fungi',
         tab  = c('Hemlock_Dinotefuran_FUN_zotu_table_verified.csv', 'c0b45c4a4ac63e76b6e584c60c59efb2'),
         tax  = c('Hemlock_DInotefuran_FUN_zotu_taxa_sintax_organized_verified.csv', '354693688dd4e896916bfa8533bb652a'),
         meta = c('Hemlock_Dinotefuran_FUN_metadata.csv', '8634a56b6eb37d6fc125483eeb601f7f'),
         note = NULL) )

  for (s in studies) {

    counts <- as.matrix(read.csv(fetch(paste0(zenodo, s$tab[[1]]), s$tab[[2]]),
                                 row.names = 1, check.names = FALSE))
    tax    <- read.csv(fetch(paste0(zenodo, s$tax[[1]]), s$tax[[2]]), row.names = 1, check.names = FALSE)
    meta   <- read.csv(fetch(paste0(zenodo, s$meta[[1]]), s$meta[[2]]), row.names = 1)

    names(tax)[names(tax) == 'Domain'] <- 'Kingdom'
    taxa <- ps_taxa(tax[rownames(counts), ], names(tax), rownames(counts))

    meta <- data.frame(meta, phys[match(meta$Tree, phys$Tree), c('Amax', 'Emax', 'PredawnPSI', 'MiddayPSI', 'WUE')],
                       row.names = rownames(meta))

    save_project(
      key      = s$key,
      folder   = 'Plant/Hemlock',
      counts   = counts[, rownames(meta)],
      metadata = meta,
      taxonomy = taxa,
      id       = sprintf('%s of eastern hemlock needles with and without the insecticide dinotefuran', s$title),
      comment  = describe(
        about = c(
          s$what, 'zOTUs (UNOISE3, SINTAX taxonomy) of the needles (phyllosphere) of twelve eastern',
          'hemlock (*Tsuga canadensis*) trees, six untreated (`Treatment` Control) and six treated',
          'with dinotefuran, a systemic neonicotinoid used against the hemlock woolly adelgid',
          '(Dinotefuran). Four samples of each tree (`Tree` a to l), 48 in all, each with its',
          'tree\'s maximum photosynthesis (`Amax`) and transpiration (`Emax`), predawn and midday',
          'water potential (`PredawnPSI`, `MiddayPSI`, MPa) and water-use efficiency (`WUE`).',
          s$note, 'The other kingdom of the same needles is the public project',
          paste0('`', setdiff(keys, s$key), '`.')),
        publication = c(
          'Burke DJ, Lumsden C, Carrino-Kyker SR, Medeiros J, Danielson S (2024). The phyllosphere',
          'microbiome in *Tsuga canadensis*: relationships with resistance to the insect *Adelges',
          'tsugae* and effects of the pesticide dinotefuran. *Phytobiomes Journal* 8(4), 578-589.',
          doi('10.1094/PBIOMES-01-24-0011-R')),
        data = c(
          'the authors\' zOTU tables, taxonomy, sample metadata and tree physiology, from Zenodo',
          paste0(doi('10.5281/zenodo.10480607'), ','), 'under', paste0(cc_by, '.')),
        reads = paste0(bioproject('PRJNA1052676'), '.') ))
  }
})


#______________________________________________________________________________
# Soil microbes along five glacier forefields in the Arctic and Antarctica
# (Sugden et al. 2026): bacteria (16S) and microbial eukaryotes (18S), two
# projects in the public collection Soil > Glacier forefields (folder
# Soil/Glacier_forefields).
#______________________________________________________________________________

local({

  zip <- fetch('https://zenodo.org/records/20160005/files/02_clean_data_objects.zip',
               'eabc1dcacd7f9567bae4408e2e1101e2')
  pseq <- readRDS(ps_unzip(zip, 'ALL.pseq.rarefied.rds'))
  soil <- readRDS(ps_unzip(zip, 'master_sample_data.rds'))
  keys <- c('forefield-16s', 'forefield-18s')

  # A grouped tibble: as a plain data frame, factors as text.
  soil <- as.list(soil)
  soil <- data.frame(lapply(soil, function (x) if (is.factor(x)) as.character(x) else x),
                     row.names = soil$sampleID, check.names = FALSE, stringsAsFactors = FALSE)
  meta <- data.frame(
    row.names     = rownames(soil),
    Pole          = tools::toTitleCase(soil$pole),
    Glacier       = soil$glacier,
    Transect      = soil$transect,
    Depth         = soil$depth,
    Age_years     = soil$age_yr,
    pH            = soil$pH,
    Moisture_pct  = soil$SMC,
    WHC_pct       = soil$WHC,
    DOC_mg_kg     = soil$DOC.mg.kg,
    TDN_mg_kg     = soil$TDN.mg.kg,
    C_pct         = soil$C.percent,
    N_pct         = soil$N.percent,
    NH4_mg_kg     = soil$NH4.mg.kg,
    NO3_mg_kg     = soil$NO3.mg.kg,
    Copies_16S_g  = soil$qty_16S_copies,
    Copies_18S_g  = soil$qty_18S_copies )

  studies <- list(
    list(key = keys[[1]], ps = pseq$X16S$ALL, title = 'Bacteria',
         what = 'Bacterial 16S rRNA gene (V4-V5, 515F/926R) OTUs (DADA2 ASVs clustered at 97%)'),
    list(key = keys[[2]], ps = pseq$X18S$ALL, title = 'Microbial eukaryotes',
         what = c('Eukaryotic 18S rRNA gene (V4, E527F/E1009R) OTUs (DADA2 ASVs clustered at 97%):',
                  'protists, fungi, algae, animals and plants, the authors\' broad groups, which stand',
                  'here in the taxonomy\'s first rank, `Kingdom`,')) )

  for (s in studies) {

    counts <- ps_slot(s$ps, 'otu_table')
    tax    <- ps_slot(s$ps, 'tax_table')

    # The 18S taxonomy has a rank `Group` (Protist, Fungi, Algae, Animal,
    # Plant) between Kingdom (always Eukaryota) and Phylum. A BIOM file keeps
    # no rank names, and rbiom names seven ranks Kingdom to Species, so the
    # groups take the place of the kingdom.
    if ('Group' %in% colnames(tax)) {
      tax[, 'Kingdom'] <- tax[, 'Group']
      tax <- tax[, colnames(tax) != 'Group']
    }
    taxa <- ps_taxa(tax, colnames(tax), rownames(counts))

    save_project(
      key      = s$key,
      folder   = 'Soil/Glacier_forefields',
      counts   = counts,
      metadata = meta[colnames(counts), ],
      taxonomy = taxa,
      tree     = ps_slot(s$ps, 'phy_tree'),
      id       = sprintf('%s of soils along five glacier forefields in the Arctic and Antarctica', s$title),
      comment  = describe(
        about = c(
          s$what, sprintf('of %d soil samples', ncol(counts)), 'along chronosequences of five',
          'retreating glaciers (`Glacier`): White and Crown in the Canadian High Arctic, and',
          'Argentinas, Las Palmas and Sally Rocks on the Antarctic Peninsula (`Pole`).',
          'Each sample is dated by when its ground was uncovered by the ice (`Age_years`, 0 to 200',
          'years) and comes from the surface or deeper soil (`Depth`) of a transect (`Transect`),',
          'with soil chemistry and qPCR gene copies per gram of soil. The authors\' table, rarefied',
          'to an even depth per sample. The other community of the same soils is the public',
          'project', paste0('`', setdiff(keys, s$key), '`.')),
        publication = c(
          'Sugden S, Kallenbach CM, Whyte LG (2026). Shared trajectories in soil microbial',
          'succession across five glacier forefields in the Arctic and Antarctica. *Global Change',
          'Biology* 32(11), e71217.', doi('10.1111/gcb.71217')),
        data = c(
          'the authors\' rarefied phyloseq object (OTU table, taxonomy, tree) and soil data, from',
          'Zenodo', paste0(doi('10.5281/zenodo.20160005'), ','), 'under', paste0(cc_by, '.')),
        reads = paste0(bioproject('PRJNA1465939'), '.') ))
  }
})


#______________________________________________________________________________
# Soils over the Centralia coal mine fire (Lee et al. 2017), in the public
# collection Soil.
#______________________________________________________________________________

local({

  repo <- paste0('https://raw.githubusercontent.com/ShadeLab/PAPER_LeeSorensen_ISMEJ_2017/',
                 '46cdfe085a3373d81bcfecd782bfd18a47c1a3d3/R_analysis/InputFiles/')

  otu <- read.delim(
    fetch(paste0(repo, 'MASTER_OTU_hdf5_filteredfailedalignments_rdp_rmCM_collapse_even321000.txt'),
          '86f340cdeee66eea83147e8491f81708'),
    skip = 1, row.names = 1, check.names = FALSE )
  map <- read.delim(fetch(paste0(repo, 'Centralia_Collapsed_Map_forR.txt'), 'd0c8dd898e502cb1b9fe4e36e8fad071'),
                    row.names = 1, check.names = FALSE)
  tree <- read_tree(fetch(paste0(repo, 'MASTER_RepSeqs_aligned_clean.tre'), 'e0858720cb36c236bfea54ace8a1b8df'))

  counts <- as.matrix(otu[, rownames(map)])
  taxa   <- ps_taxa(stats::setNames(otu$ConsensusLineage, rownames(otu)),
                    c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species'))
  taxa$Species <- ifelse(is.na(taxa$Genus) | is.na(taxa$Species), NA, paste(taxa$Genus, taxa$Species))

  # Degrees and decimal minutes ("40 47.926", "076 20.357"), west.
  dm <- function (x) vapply(strsplit(x, ' '), function (p) as.numeric(p[[1]]) + as.numeric(p[[2]]) / 60, 0)

  meta <- data.frame(
    row.names        = rownames(map),
    Classification   = map$Classification,
    FireFront        = map$FireFront,
    SoilTemp_C       = map$SoilTemperature_to10cm,
    AirTemp_C        = map$AirTemperature_C,
    Fire_year        = ifelse(map$DateFire_Elick2011 == 0, NA, map$DateFire_Elick2011),
    Latitude         = round(dm(map$latitude), 6),
    Longitude        = round(-dm(map$longitude), 6),
    pH               = map$pH,
    OM_pct           = map$OrganicMatter_500,
    Moisture_pct     = map$SoilMoisture_Per,
    NO3_ppm          = map$NO3N_ppm,
    NH4_ppm          = map$NH4N_ppm,
    Sulfate_ppm      = map$SulfateSulfur_ppm,
    K_ppm            = map$K_ppm,
    Ca_ppm           = map$Ca_ppm,
    Mg_ppm           = map$Mg_ppm,
    Fe_ppm           = map$Fe_ppm,
    P_ppm            = map$P_ppm,
    As_ppm           = map$As_ppm,
    rRNA_copies_g    = map$rRNA_gene_copies_per_g_dry_soil,
    Cells_g          = map$CellCounts_per_g_dry_soil )

  save_project(
    key      = 'centralia-fire',
    folder   = 'Soil',
    counts   = counts,
    metadata = meta,
    taxonomy = taxa,
    tree     = tree,
    id       = 'Soils over the Centralia coal mine fire: heated, recovered and reference',
    comment  = describe(
      about = c(
        'Bacterial and archaeal 16S rRNA gene (V4) OTUs of surface soils at 18 sites over the',
        'underground coal mine fire that has burned beneath Centralia, Pennsylvania, since 1962.',
        'Each site is classed by the fire (`Classification`): FireAffected (soil still heated, up',
        'to 57 C), Recovered (the fire front has passed and the soil cooled) or Reference (never',
        'affected), along two active fire fronts (`FireFront`). With soil temperature',
        '(`SoilTemp_C`), the year the fire reached the site (`Fire_year`) and soil chemistry.',
        'The authors summed each site\'s three DNA extractions and rarefied them to 321,000',
        'reads; 97% OTUs, picked against Greengenes 13_8 and then de novo (`OTU_dn_`).'),
      publication = c(
        'Lee SH, Sorensen JW, Grady KL, Tobin TC, Shade A (2017). Divergent extremes but',
        'convergent recovery of bacterial and archaeal soil communities to an ongoing subterranean',
        'coal mine fire. *The ISME Journal* 11(6), 1447-1459.', doi('10.1038/ismej.2017.1')),
      data = c(
        'the authors\' OTU table, tree and sample map, from their GitHub repository',
        '[ShadeLab/PAPER_LeeSorensen_ISMEJ_2017](https://github.com/ShadeLab/PAPER_LeeSorensen_ISMEJ_2017)',
        'at commit `46cdfe0`, under the MIT licence.'),
      reads = 'NCBI SRA study [SRP082686](https://www.ncbi.nlm.nih.gov/sra/?term=SRP082686).' ))
})


#______________________________________________________________________________
# Peat across the thaw gradient of Stordalen Mire (EMERGE survey, 2015), in
# the public collection Soil.
#______________________________________________________________________________

local({

  asvs <- read.delim(fetch('https://zenodo.org/records/15047596/files/mire-wide_ASV_table.tsv',
                           '9d28278caae5dddb0f9b4f0446ad25c3'), row.names = 1, check.names = FALSE)
  tax  <- read.delim(fetch('https://zenodo.org/records/15047596/files/mire-wide_taxonomy.tsv',
                           '4097b3c0e3d7b620ecd783d0fd757dd0'), row.names = 1, check.names = FALSE)
  map  <- read.delim(fetch('https://zenodo.org/records/15047156/files/sample_metadata_mirewide_scaling.tsv',
                           '1fc7014643b9155ba937349855ebe8f5'), check.names = FALSE)

  # The 2015 survey: its plots across the mire and the cores of the three
  # autochamber sites. Left out: the 2014 cores of the autochamber sites,
  # which were sequenced to test dilutions and are named twice.
  map <- map[map$Origin == 'Mire-wide' & map$Description %in% colnames(asvs), ]
  rownames(map) <- map$Description

  meta <- data.frame(
    row.names = rownames(map),
    Habitat   = factor(map$Habitat, c('palsa', 'bog', 'fen')),
    Depth     = factor(map$Depth, c('Shallow', 'Mid', 'Deep')),
    Depth_cm  = ifelse(is.na(map$`DepthAvg (cm)`), (map$`DepthMin (cm)` + map$`DepthMax (cm)`) / 2, map$`DepthAvg (cm)`),
    Survey    = ifelse(map$Source == 'Autochamber', 'Autochamber site', 'Mire-wide plot'),
    Plot      = ifelse(map$Source == 'Autochamber', map$`Full Site Name`, sprintf('Plot %02d', map$Site)),
    Core      = map$`Core #`,
    Latitude  = map$Latitude,
    Longitude = map$Longitude,
    pH        = map$pH_porewater,
    stringsAsFactors = FALSE )
  meta$Habitat <- as.character(meta$Habitat)
  meta$Depth   <- as.character(meta$Depth)

  counts <- as.matrix(asvs[, rownames(meta)])
  stopifnot(all(counts == round(counts)))
  storage.mode(counts) <- 'integer'

  ranks <- c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species')
  taxa  <- ps_taxa(tax[rownames(counts), ranks], ranks, rownames(counts))

  save_project(
    key      = 'stordalen-mire',
    folder   = 'Soil',
    counts   = counts,
    metadata = meta,
    taxonomy = taxa,
    id       = 'Peat microbes across the permafrost thaw gradient of Stordalen Mire, Sweden',
    comment  = describe(
      about = c(
        sprintf('Bacterial and archaeal 16S rRNA gene amplicon sequence variants of %d peat', ncol(counts)),
        'samples from Stordalen Mire, a subarctic peatland in northern Sweden where permafrost is',
        'thawing. Collected in July 2015 along the thaw gradient (`Habitat`): palsa (dry,',
        'permafrost), bog (*Sphagnum*, partly thawed) and fen (fully thawed, wet), at three depths',
        'of each core (`Depth`: Shallow, Mid, Deep; `Depth_cm`). Most cores come from survey plots',
        'across the mire; 27 come from three long-term autochamber sites, one per habitat',
        '(`Survey`). With porewater pH where measured. The 2014 dilution tests of the deposit are',
        'left out. The data are a deposit of the EMERGE Biology Integration Institute, with no',
        'article yet.'),
      data = c(
        'the ASV table and SILVA taxonomy, Zenodo', paste0(doi('10.5281/zenodo.15047596'), ','),
        'and the sample metadata, Zenodo', paste0(doi('10.5281/zenodo.15047156'), ','),
        'by Hodgkins SB, Cronin D, McClure A, Li YF and Rich VI (2025), under', paste0(cc_by, '.')),
      reads = paste0(bioproject('PRJNA1236848'), '.') ))
})
