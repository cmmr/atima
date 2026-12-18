#______________________________________________________________________________
# The Earth Microbiome Project, release 1: its 2,000-sample subset, and the
# Global Patterns study (Caporaso 2011) as the EMP processed it. Both take
# their taxonomy from the EMP's Deblur tables and their tree from the EMP's
# phylogeny of the Deblur sequences; public collection Global.
#______________________________________________________________________________

local({

  zenodo <- 'https://zenodo.org/records/890000/files/'
  emp    <- 'https://ftp.microbio.me/emp/release1/'

  # The Deblur sequences (90 nt) inserted into a reference phylogeny. Its
  # tips are the sequences, and the Greengenes ids of the reference.
  untar(
    fetch(paste0(zenodo, 'emp_observation_info_deblur.tar.gz?download=1'), 'e7fffc9cf4c8c299851c85e17ca031eb'),
    files = 'emp90.5000_1000_rxbl_placement_pruned75.tog.tre', exdir = tmp <- tempfile() )
  emp_tree <- read_tree(file.path(tmp, 'emp90.5000_1000_rxbl_placement_pruned75.tog.tre'))

  # Greengenes 13_8 (RDP classifier): "k__Bacteria", ..., "s__"; a species
  # is named with its genus, and only where the genus is known.
  lineage <- function (tax) {
    ranks <- c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species')
    tax   <- as.data.frame(tax)
    rownames(tax) <- tax$.otu
    tax   <- tax[, ranks]
    tax[] <- lapply(tax, function (x) {
      x <- sub('^[a-z]__', '', as.character(x))
      ifelse(x %in% c('', 'Unclassified'), NA, x) })
    tax$Species <- ifelse(is.na(tax$Genus) | is.na(tax$Species), NA, paste(tax$Genus, tax$Species))
    tax
  }

  # Short ids for the sequences, by total count, the same in the counts,
  # taxonomy and tree. The few sequences without a tip are left out.
  emp_project <- function (counts, taxonomy, metadata, ...) {
    counts <- counts[rowSums(counts) > 0 & rownames(counts) %in% emp_tree$tip.label, , drop = FALSE]
    counts <- counts[order(-rowSums(counts)), , drop = FALSE]
    ids    <- setNames(paste0('ASV', seq_len(nrow(counts))), rownames(counts))
    tree   <- ape::keep.tip(emp_tree, rownames(counts))
    tree$tip.label <- unname(ids[tree$tip.label])
    taxonomy <- lineage(taxonomy)[rownames(counts), , drop = FALSE]
    rownames(counts) <- rownames(taxonomy) <- unname(ids)
    save_project(counts = counts, taxonomy = taxonomy, tree = tree, metadata = metadata, ...)
  }

  # NA for the mapping files' empty strings and "not applicable".
  clean <- function (df) {
    df[] <- lapply(df, function (x) {
      if (is.character(x)) x[trimws(x) %in% c('', 'NA', 'not applicable', 'not provided')] <- NA
      x })
    df
  }


  #____________________________________________________________________________
  # The 2,000-sample subset: rarefied to 5,000 reads by the authors, with the
  # sequences seen in at least 10 of the samples or common in one (1%).
  #____________________________________________________________________________

  biom <- read_biom(fetch(
    paste0(emp, 'otu_tables/deblur/emp_deblur_90bp.subset_2k.rare_5000.biom'),
    'd75fd0f66a4e41cb4ba050795d752d84' ))
  map  <- read.delim(
    fetch(paste0(zenodo, 'emp_qiime_mapping_subset_2k_20170912.tsv?download=1'), '25cf231f596e9d0543f61b2985baed82'),
    check.names = FALSE, comment.char = '', na.strings = c('', 'NA'), encoding = 'UTF-8' )
  rownames(map) <- map[['#SampleID']]

  counts <- biom$counts[, rownames(map)]
  keep   <- Matrix::rowSums(counts > 0) >= 10 | Matrix::rowSums(counts >= 50) > 0
  reads  <- sum(counts[keep, ]) / sum(counts)
  n_all  <- nrow(counts)
  counts <- as.matrix(counts[keep, ])

  meta <- data.frame(
    row.names           = rownames(map),
    study_id            = as.character(map$study_id),
    study               = map$title,
    empo_1              = map$empo_1,
    empo_2              = map$empo_2,
    empo_3              = map$empo_3,
    biome               = map$envo_biome_2,
    env_biome           = map$env_biome,
    env_feature         = map$env_feature,
    env_material        = map$env_material,
    host                = map$host_scientific_name,
    country             = sub('^GAZ:', '', map$country),
    latitude            = map$latitude_deg,
    longitude           = map$longitude_deg,
    depth_m             = map$depth_m,
    elevation_m         = map$elevation_m,
    temperature_c       = map$temperature_deg_c,
    ph                  = map$ph,
    salinity_psu        = map$salinity_psu,
    oxygen_mg_l         = map$oxygen_mg_per_l,
    phosphate_umol_l    = map$phosphate_umol_per_l,
    ammonium_umol_l     = map$ammonium_umol_per_l,
    nitrate_umol_l      = map$nitrate_umol_per_l,
    sulfate_umol_l      = map$sulfate_umol_per_l,
    stringsAsFactors    = FALSE )

  emp_project(
    key      = 'emp-2k',
    folder   = 'Global',
    counts   = counts,
    taxonomy = biom$taxonomy,
    metadata = clean(meta),
    id       = 'Earth Microbiome Project: 2,000 samples across the planet\'s environments',
    comment  = describe(
      about = c(
        'Bacterial and archaeal 16S rRNA gene (V4) sequences, denoised with Deblur and trimmed',
        sprintf('to 90 nt, of 2,000 samples from %d studies of the Earth Microbiome Project (EMP),', length(unique(meta$study_id))),
        'chosen by the authors to spread evenly over the EMP\'s sample types and studies, and',
        'rarefied by them to 5,000 reads each. Each sample is classed by the EMP Ontology:',
        '`empo_1` (free-living or host-associated), `empo_2` (saline, non-saline, animal,',
        sprintf('plant) and `empo_3` (%d types, from animal distal gut to hypersaline water). With', length(unique(meta$empo_3))),
        'the study it comes from (`study`), its ENVO biome, feature and material, host,',
        'location, and where measured temperature, pH, salinity and nutrients. To keep the',
        'file small, only the sequences seen in at least 10 samples or with at least 50 reads',
        sprintf('in one are kept: %s of %s, holding %.0f%% of the reads.',
                format(nrow(counts), big.mark = ','), format(n_all, big.mark = ','), 100 * reads)),
      publication = c(
        'Thompson LR, Sanders JG, McDonald D, Amir A, Ladau J, Locey KJ, Prill RJ, Tripathi A,',
        'Gibbons SM, Ackermann G, et al., and the Earth Microbiome Project Consortium',
        '(2017). A communal catalogue reveals Earth\'s multiscale microbial',
        'diversity. *Nature* 551, 457-463.', doi('10.1038/nature24621')),
      data = c(
        'the EMP release 1 Deblur 90-nt table of the 2k subset, rarefied to 5,000 reads',
        '(`emp_deblur_90bp.subset_2k.rare_5000.biom`, from the',
        '[EMP release site](https://ftp.microbio.me/emp/release1/)), with its taxonomy; the',
        'mapping file and the phylogeny of the Deblur sequences from Zenodo',
        paste0(doi('10.5281/zenodo.890000'), ','), 'under', paste0(cc_by, '.')),
      reads = 'EBI ENA, under the accessions of each study in the EMP\'s `emp_studies.csv`.' ))


  #____________________________________________________________________________
  # Global Patterns: the 28 samples were each sequenced in seven lanes; the
  # lanes of a sample are added up.
  #____________________________________________________________________________

  biom <- read_biom(fetch(
    paste0(zenodo, 'emp_deblur_90bp.release1.biom?download=1'),
    'aee0179faa5b3f8a4499dcd1122e9213' ))
  map  <- read.delim(
    fetch(paste0(zenodo, 'emp_qiime_mapping_release1_20170912.tsv?download=1'), '66ffe99e81c619e9a6056b72c1e6661d'),
    check.names = FALSE, comment.char = '', na.strings = c('', 'NA'), encoding = 'UTF-8' )
  map  <- map[map$study_id == 722, ]

  # "722.AQC1cm.1.s.1.1.sequence" is lane 1 of sample AQC1cm.
  sample <- sub('^722\\.(.+)\\.[0-9]\\.s\\.[0-9]\\.1\\.sequence$', '\\1', map[['#SampleID']])
  stopifnot(!grepl('sequence', sample), all(table(sample) == 7))

  counts <- biom$counts[, map[['#SampleID']]]
  counts <- as.matrix(counts[Matrix::rowSums(counts) > 0, ])
  counts <- t(rowsum(t(counts), sample))

  types <- c(
    AQC1cm = 'Freshwater (creek)', AQC4cm = 'Freshwater (creek)', AQC7cm = 'Freshwater (creek)',
    LMEpi24M = 'Freshwater', SLEpi20M = 'Freshwater',
    NP2 = 'Ocean', NP3 = 'Ocean', NP5 = 'Ocean',
    TRRsed1 = 'Sediment (estuary)', TRRsed2 = 'Sediment (estuary)', TRRsed3 = 'Sediment (estuary)',
    CC1 = 'Soil', CL3 = 'Soil', SV1 = 'Soil',
    F11Fcsw = 'Feces', M11Fcsw = 'Feces', M31Fcsw = 'Feces', TS28 = 'Feces', TS29 = 'Feces',
    F11Plmr = 'Skin', M11Plmr = 'Skin', M31Plmr = 'Skin',
    F11Tong = 'Tongue', M11Tong = 'Tongue', M31Tong = 'Tongue',
    Even1 = 'Mock', Even2 = 'Mock', Even3 = 'Mock' )
  stopifnot(setequal(names(types), colnames(counts)))

  map  <- map[!duplicated(sample), ]
  rownames(map) <- sample[!duplicated(sample)]
  map  <- map[colnames(counts), ]
  meta <- data.frame(
    row.names     = rownames(map),
    sample_type   = unname(types[rownames(map)]),
    empo_1        = map$empo_1,
    empo_2        = map$empo_2,
    empo_3        = map$empo_3,
    env_biome     = map$env_biome,
    env_material  = map$env_material,
    description   = trimws(gsub(' +', ' ', map$Description)),
    host          = map$host_scientific_name,
    latitude      = map$latitude_deg,
    longitude     = map$longitude_deg,
    depth_m       = map$depth_m,
    ph            = map$ph,
    stringsAsFactors = FALSE )

  emp_project(
    key      = 'global-patterns',
    folder   = 'Global',
    counts   = counts,
    taxonomy = biom$taxonomy,
    metadata = clean(meta),
    id       = 'Global patterns of 16S rRNA diversity across nine environment types',
    comment  = describe(
      about = c(
        '16S rRNA gene (V4) sequences of 25 environmental samples and 3 mock communities,',
        'sequenced on Illumina at a depth of millions of reads per sample: the study behind',
        'phyloseq\'s `GlobalPatterns`. `sample_type` has nine levels: feces, skin and tongue of',
        'three people (and two more fecal samples), freshwater lakes, a creek, ocean, estuary',
        'sediment, soil and the mock communities; `empo_3` groups them by the EMP Ontology.',
        'Here the sequences are the Earth Microbiome Project\'s reprocessing (Deblur, 90 nt),',
        'and each sample\'s seven sequencing lanes are added together.'),
      publication = c(
        'Caporaso JG, Lauber CL, Walters WA, Berg-Lyons D, Lozupone CA, Turnbaugh PJ, Fierer N,',
        'Knight R (2011). Global patterns of 16S rRNA diversity at a depth of millions of',
        'sequences per sample. *PNAS* 108 (Suppl 1), 4516-4522.', doi('10.1073/pnas.1000080107')),
      data = c(
        'the Earth Microbiome Project release 1 Deblur 90-nt table, taxonomy, mapping file',
        'and phylogeny (study 722), from Zenodo', paste0(doi('10.5281/zenodo.890000'), ','),
        'under', paste0(cc_by, '; see Thompson et al. (2017)'), paste0(doi('10.1038/nature24621'), '.')),
      reads = 'EBI ENA study ERP020884, as the EMP lists it.' ))
})


#______________________________________________________________________________
# Fecal sample preservation and storage (Song 2016); public collection
# Methods. Counts and taxonomy as microbiomeDataSets (Bioconductor) took them
# from Qiita study 10394; the metadata from Qiita itself. Without a tree: the
# one in microbiomeDataSets is the Greengenes 13_8 reference tree (CC BY-SA).
#______________________________________________________________________________

local({

  hub    <- 'https://mghp.osn.xsede.org/bir190004-bucket01/ExperimentHub/microbiomeDataSets/3.13/song-qa/'
  counts <- readRDS(fetch(paste0(hub, 'counts.rds'), 'a840550264642be560c14be99455026c'))
  rows   <- readRDS(fetch(paste0(hub, 'rowdata.rds'), '1077f095bb15e29f93f296e931699024'))

  # An S4Vectors DataFrame, read without S4Vectors: its columns are in the
  # slot `listData`.
  taxa <- as.data.frame(lapply(attr(rows, 'listData'), as.character), stringsAsFactors = FALSE)
  rownames(taxa) <- attr(rows, 'rownames')
  taxa$Species <- ifelse(is.na(taxa$Genus) | is.na(taxa$Species), NA, paste(taxa$Genus, taxa$Species))

  # Qiita builds the zip when asked, so check the file inside it.
  unzip(
    fetch('https://qiita.ucsd.edu/public_download/?data=sample_information&study_id=10394'),
    files = 'templates/10394_20230201-070649.txt', exdir = tmp <- tempfile(), junkpaths = TRUE )
  file <- file.path(tmp, '10394_20230201-070649.txt')
  stopifnot(identical(unname(tools::md5sum(file)), '10c15385b8c8008af46db3f0d412cce3'))
  info <- read.delim(file, colClasses = 'character', row.names = 'sample_name')

  # Stool only: no extraction blanks, unused FTA cards or the mislabelled
  # tube; and not the hundred or so samples whose sequencing failed (fewer
  # than 1,000 reads; most have fewer than 100).
  info <- info[info$sample_type == 'feces' & info$host_subject_id != 'mistake' & rownames(info) %in% colnames(counts), ]
  info <- info[colSums(counts[, rownames(info)]) >= 1000, ]
  name <- rownames(info)

  # "10394.H1.95etoh.20C.A.4weeks.II" was kept at ambient temperature for a
  # week, then at -20C; "10394.H1.rep3.amb.fresh.II" is a technical replicate.
  storage <- c('20c' = '-20C', '4c' = '4C', amb = 'ambient', freezethaw = 'freeze-thaw', heat = 'heat')
  storage <- unname(storage[info$sample_storage_temp_treatment])
  storage[grepl('\\.20C\\.A\\.', name)] <- 'ambient, then -20C'
  method  <- c(none = 'none', '95etoh' = '95% ethanol', '70etoh' = '70% ethanol', rna = 'RNAlater',
               omni = 'OMNIgene.GUT', fta = 'FTA card')
  weeks   <- c(fresh = 0, '1week' = 1, '4weeks' = 4, '8weeks' = 8)

  meta <- data.frame(
    row.names    = name,
    host         = info$host_common_name,
    subject      = info$host_subject_id,
    preservation = unname(method[info$sample_preservation_method]),
    storage      = storage,
    weeks        = unname(weeks[info$duration_of_storage]),
    replicate    = ifelse(grepl('\\.rep[0-9]\\.', name), sub('^.*\\.(rep[0-9])\\..*$', '\\1', name), NA),
    stringsAsFactors = FALSE )
  stopifnot(!anyNA(meta[, 1:5]))

  save_project(
    key      = 'fecal-preservation',
    folder   = 'Methods',
    counts   = counts[, name],
    metadata = meta,
    taxonomy = taxa[, c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species')],
    id       = 'Preservation methods and fecal microbiome stability',
    comment  = describe(
      about = c(
        'Fecal 16S rRNA gene (V4) closed-reference OTUs (Greengenes 13_8, 97%) of stool from',
        sprintf('10 humans and 5 dogs (`host`, `subject`): %s samples.', format(length(name), big.mark = ',')),
        'Aliquots were kept with no preservative or in 95% or 70% ethanol, RNAlater,',
        'OMNIgene.GUT or on FTA cards (`preservation`), at -20C, 4C, ambient temperature,',
        'ambient then -20C, through freeze-thaw cycles or heat fluctuations (`storage`), for',
        '0 (fresh), 1, 4 or 8 `weeks`. `replicate` marks the technical replicates of fresh and',
        '8-week ambient samples. The extraction blanks, the FTA card controls and the samples',
        'with fewer than 1,000 reads (failed sequencing) are left out.'),
      publication = c(
        'Song SJ, Amir A, Metcalf JL, Amato KR, Xu ZZ, Humphrey G, Knight R (2016). Preservation',
        'methods differ in fecal microbiome stability, affecting suitability for field studies.',
        '*mSystems* 1(3), e00021-16.', doi('10.1128/mSystems.00021-16')),
      data = c(
        'the OTU table and taxonomy of [Qiita](https://qiita.ucsd.edu) study 10394, as the',
        'Bioconductor package [microbiomeDataSets](https://bioconductor.org/packages/microbiomeDataSets/)',
        '(`SongQAData()`, CC0) packaged them, and the study\'s sample information from Qiita,',
        'whose data are under the',
        '[BSD 3-Clause licence](https://qiita.ucsd.edu/static/doc/html/faq.html).'),
      reads = 'EBI ENA study [PRJEB13595](https://www.ebi.ac.uk/ena/browser/view/PRJEB13595).' ))
})


#______________________________________________________________________________
# Spike-in bacteria and microbial load (Stammler 2016); public collection
# Methods. From MicrobiomeBenchmarkData.
#______________________________________________________________________________

local({

  zenodo <- 'https://zenodo.org/records/6911027/files/'
  counts <- as.matrix(read.delim(
    fetch(paste0(zenodo, 'Stammler_2016_16S_spikein_count_matrix.tsv?download=1'), '1d29f8d91d91616264f32c60ac4a84ce'),
    row.names = 1, check.names = FALSE ))
  meta <- read.delim(
    fetch(paste0(zenodo, 'Stammler_2016_16S_spikein_sample_metadata.tsv?download=1'), '6f7e990a02856841897544ed0a5f1131'),
    row.names = 1 )
  tax  <- read.delim(
    fetch(paste0(zenodo, 'Stammler_2016_16S_spikein_taxonomy_table.tsv?download=1'), '270622f226d6d99bf1e840b6f08f10dd'),
    row.names = 1 )

  # SILVA paths, "Bacteria; __Firmicutes; ...; __Blautia; __uncultured_bacterium",
  # whose last element names the reference sequence's organism, not a rank.
  # Seven or eight elements give kingdom to genus; shorter ones skip a rank,
  # so only their kingdom, phylum and (with six) genus are certain.
  ranks <- c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus')
  taxa  <- t(vapply(strsplit(tax[rownames(counts), 'taxonomy'], '; ', fixed = TRUE), function (p) {
    p <- sub('^__', '', p)
    n <- length(p)
    v <- if (n >= 7) p[1:6] else c(p[1:2], NA, NA, NA, if (n == 6) p[5] else NA)
    v[grepl('^(uncultured|Incertae_Sedis)', v)] <- NA
    v }, character(6)))
  dimnames(taxa) <- list(rownames(counts), ranks)

  stopifnot(meta$study_condition %in% c('preASCT', 'd0', 'd7', 'd14'))
  meta <- data.frame(
    row.names = rownames(meta),
    patient   = meta$subject_id,
    time      = meta$study_condition,
    day       = as.numeric(sub('^d', '', ifelse(meta$study_condition == 'preASCT', NA, meta$study_condition))),
    stringsAsFactors = FALSE )

  save_project(
    key      = 'stammler-spikein',
    folder   = 'Methods',
    counts   = counts,
    metadata = meta[colnames(counts), ],
    taxonomy = as.data.frame(taxa),
    id       = 'Spike-in bacteria and microbial load in stool after stem cell transplantation',
    comment  = describe(
      about = c(
        '16S rRNA gene (V3-V6, Roche 454) OTUs of 17 stool samples from 5 patients undergoing',
        'allogeneic stem cell transplantation (`patient`), taken before it (`time` preASCT, with',
        '`day` missing) and on `day` 0, 7 and 14, through antibiotic treatment and',
        'radio-chemotherapeutic conditioning. A fixed amount of three bacteria foreign to the',
        'human gut, *Salinibacter ruber*, *Rhizobium radiobacter* and *Alicyclobacillus',
        'acidiphilus*, was added to every specimen, so that the counts can be scaled to the',
        'total microbial load and changes in absolute abundance estimated. Taxonomy is SILVA;',
        'lineages that skip a rank keep only their kingdom, phylum and genus.'),
      publication = c(
        'Stämmler F, Gläsner J, Hiergeist A, Holler E, Weber D, Oefner PJ, Gessner A, Spang R',
        '(2016). Adjusting microbiome profiles for differences in microbial load by spike-in',
        'bacteria. *Microbiome* 4, 28.', doi('10.1186/s40168-016-0175-0')),
      data = c(
        'the count matrix, taxonomy and sample metadata of',
        '[MicrobiomeBenchmarkData](https://bioconductor.org/packages/MicrobiomeBenchmarkData/)',
        '(Gamboa-Tuz et al.), from Zenodo', paste0(doi('10.5281/zenodo.6911027'), ','),
        'under', paste0(cc_by, '.')),
      reads = 'EBI ENA study [PRJEB11953](https://www.ebi.ac.uk/ena/browser/view/PRJEB11953).' ))
})
