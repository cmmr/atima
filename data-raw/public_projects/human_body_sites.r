#______________________________________________________________________________
# Sub- and supragingival plaque of the Human Microbiome Project (HMP 2012):
# the V1-V3 and V3-V5 16S tables of the same samples, two projects in the
# public collection Human > Oral > HMP Plaque (folder Human/Oral/HMP_Plaque).
#______________________________________________________________________________

local({

  zenodo <- 'https://zenodo.org/records/6911027/files/'
  keys   <- c(V13 = 'hmp-plaque-v13', V35 = 'hmp-plaque-v35')
  md5    <- list(
    V13 = c(count_matrix    = 'bd74012a3bff4a8351d22b8e65aa9819',
            sample_metadata = 'c15da5831846b63d5188229f67ccf15b',
            taxonomy_table  = 'b9d13c6e47ef2c8c7e0c03436ad51457',
            taxonomy_tree   = 'e9c9a394a8991e604b0534ed450d66e7'),
    V35 = c(count_matrix    = 'f310f8302cda07d4ec2dba2e6a928908',
            sample_metadata = 'bbd7600a5ec1ad647e9cad0bde34c2ee',
            taxonomy_table  = '6a99785cf2c42cb137e6c9ace245d4c5',
            taxonomy_tree   = '5033bb7ca4b7f8fd5d72e11186a0baa4') )

  for (v in names(keys)) {

    file <- function (what, ext = 'tsv') fetch(
      sprintf('%sHMP_2012_16S_gingival_%s_%s.%s?download=1', zenodo, v, what, ext),
      md5[[v]][[what]] )

    counts <- as.matrix(read.delim(file('count_matrix'), row.names = 1, check.names = FALSE))
    meta   <- read.delim(file('sample_metadata'), row.names = 1, colClasses = 'character')
    taxa   <- read.delim(file('taxonomy_table'), row.names = 1)
    tree   <- read_tree(file('taxonomy_tree', 'newick'))

    # Despite its file name, the tree is the HMP's phylogeny of the OTUs
    # (FastTree, with branch lengths), as HMP16SData distributes it. Newick
    # reads an underscore in a name as a space: "OTU_97.1" is "OTU 97.1".
    tree$tip.label <- gsub(' ', '_', tree$tip.label, fixed = TRUE)

    # 97% OTUs seen in fewer than 5 of the samples are left out, to keep the
    # file small.
    counts <- counts[rowSums(counts > 0) >= 5, rownames(meta)]

    meta <- data.frame(
      row.names  = rownames(meta),
      subject    = meta$subject_id,
      visit      = as.integer(meta$visit_number),
      sex        = meta$gender,
      plaque     = sub('_plaque$', '', meta$body_subsite),
      run_center = meta$run_center )

    taxa <- taxa[, c('superkingdom', 'phylum', 'class', 'order', 'family', 'genus')]
    names(taxa) <- c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus')
    taxa[] <- lapply(taxa, function (x) ifelse(is.na(x) | x == '', NA, x))

    region <- c(V13 = 'V1-V3', V35 = 'V3-V5')[[v]]
    other  <- c(V13 = 'V3-V5', V35 = 'V1-V3')[[v]]

    save_project(
      key      = keys[[v]],
      folder   = 'Human/Oral/HMP_Plaque',
      counts   = counts,
      metadata = meta,
      taxonomy = taxa,
      tree     = tree,
      id       = sprintf('Sub- and supragingival dental plaque in the Human Microbiome Project (16S %s)', region),
      comment  = describe(
        about = c(
          paste0('16S rRNA gene (', region, ')'), 'amplicons of dental plaque from healthy adults of the',
          'Human Microbiome Project, clustered into 97% OTUs: 311 samples from 132 people,',
          'plaque from below the gum line (`plaque` subgingival) and above it (supragingival),',
          'mostly taken from the same person at the same visit (`subject`, `visit` 1 to 3). The',
          'two plaques are a classic contrast of oxygen availability: anaerobes such as',
          '*Fusobacterium* and *Prevotella* are richer below the gum line, and *Streptococcus*',
          'and *Rothia* above it. With',
          'each person\'s `sex` and the sequencing center (`run_center`). OTUs seen in fewer',
          'than five samples are left out. The same samples sequenced over', other, 'are the',
          'public project', paste0('`', setdiff(keys, keys[[v]]), '`.')),
        publication = c(
          'The Human Microbiome Project Consortium (2012). Structure, function and diversity of',
          'the healthy human microbiome. *Nature* 486, 207-214.', paste0(doi('10.1038/nature11234'), '.'),
          'The two plaques are compared in Segata N, Haake SK, Mannon P, Lemon KP, Waldron L,',
          'Gevers D, Huttenhower C, Izard J (2012). Composition of the adult digestive tract',
          'bacterial microbiome based on seven mouth surfaces, tonsils, throat and stool samples.',
          '*Genome Biology* 13, R42.', doi('10.1186/gb-2012-13-6-r42')),
        data = c(
          'the HMP\'s OTU table, taxonomy (RDP classifier) and phylogenetic tree, from the',
          'MicrobiomeBenchmarkData collection of Gamboa-Tuz, Ramos and Waldron on Zenodo',
          paste0(doi('10.5281/zenodo.6911027'), ','), 'under', paste0(cc_by, '.')),
        reads = paste0(bioproject('PRJNA48333'), ' (HMP 16S, 454 production phase I).') ))
  }
})


#______________________________________________________________________________
# Vaginal microbiome of reproductive-age women (Ravel 2011).
#______________________________________________________________________________

local({

  zenodo <- 'https://zenodo.org/records/6911027/files/'

  counts <- as.matrix(read.delim(
    fetch(paste0(zenodo, 'Ravel_2011_16S_BV_count_matrix.tsv?download=1'), 'a88a3307ea73e168b17bb1dfe948cb00'),
    row.names = 1, check.names = FALSE ))
  meta <- read.delim(
    fetch(paste0(zenodo, 'Ravel_2011_16S_BV_sample_metadata.tsv?download=1'), 'd06880984922c7f4cf2494115a5448d4'),
    row.names = 1 )
  taxa <- read.delim(
    fetch(paste0(zenodo, 'Ravel_2011_16S_BV_taxonomy_table.tsv?download=1'), '203d351cf43feb115a140c11f470deaf'),
    row.names = 1 )

  # `study_condition` (healthy, intermediate, bacterial_vaginosis) is the
  # Nugent score category under other names.
  stopifnot(identical(
    unname(c(low = 'healthy', intermediate = 'intermediate', high = 'bacterial_vaginosis')[meta$nugent_score_category]),
    meta$study_condition ))

  meta <- data.frame(
    row.names       = rownames(meta),
    ethnicity       = meta$ethnicity,
    pH              = meta$ph,
    nugent_score    = meta$nugent_score,
    nugent_category = meta$nugent_score_category,
    cst             = meta$community_group )

  # The table has no phylum, and a BIOM file knows its ranks only by their
  # order: the phylum is filled in from the class, or from the name of a
  # phylotype known only to its phylum ("Bacteroidetes_3").
  phyla <- c(
    Actinomycetia = 'Actinobacteria', Coriobacteriia = 'Actinobacteria', Thermoleophilia = 'Actinobacteria',
    Bacteroidia = 'Bacteroidetes', Cytophagia = 'Bacteroidetes', Flavobacteriia = 'Bacteroidetes',
    Bacilli = 'Firmicutes', Clostridia = 'Firmicutes', Erysipelotrichia = 'Firmicutes',
    Negativicutes = 'Firmicutes', Tissierellia = 'Firmicutes', Fusobacteriia = 'Fusobacteria',
    Alphaproteobacteria = 'Proteobacteria', Betaproteobacteria = 'Proteobacteria',
    Deltaproteobacteria = 'Proteobacteria', Epsilonproteobacteria = 'Proteobacteria',
    Gammaproteobacteria = 'Proteobacteria', Mollicutes = 'Tenericutes', Synergistia = 'Synergistetes' )
  stopifnot(all(na.omit(taxa$class) %in% names(phyla)))
  phylum <- unname(phyla[taxa$class])
  named  <- sub('_[0-9]+$', '', rownames(taxa))
  phylum[is.na(phylum) & named %in% phyla] <- named[is.na(phylum) & named %in% phyla]

  taxa <- data.frame(
    row.names = rownames(taxa), Kingdom = taxa$kingdom, Phylum = phylum,
    taxa[, c('class', 'order', 'family', 'genus', 'species')] )
  names(taxa) <- c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species')
  taxa[] <- lapply(taxa, function (x) ifelse(is.na(x) | x == '', NA, x))

  save_project(
    key      = 'ravel-vaginal',
    folder   = 'Human/Vaginal',
    counts   = counts[, rownames(meta)],
    metadata = meta,
    taxonomy = taxa,
    id       = 'Vaginal microbiome of reproductive-age women',
    comment  = describe(
      about = c(
        '16S rRNA gene (V1-V2) amplicons of vaginal swabs from 394 asymptomatic women in North',
        'America, one sample each, in four equal groups by `ethnicity` (Asian, Black, Hispanic,',
        'White). The bacteria are counted by phylotype, most named to species. The women fall',
        'into five community state types (`cst`): I, II, III and V are dominated by *Lactobacillus',
        'crispatus*, *L. gasseri*, *L. iners* and *L. jensenii*, and IV has few lactobacilli and',
        'many strict anaerobes. With the vaginal `pH` and the Nugent score of a Gram stain',
        '(`nugent_score`, 0 to 10; `nugent_category` low, intermediate, or high for bacterial',
        'vaginosis). The published taxonomy has no phylum: it is filled in here from the',
        'class.'),
      publication = c(
        'Ravel J, Gajer P, Abdo Z, Schneider GM, Koenig SSK, McCulle SL, Karlebach S, Gorle R,',
        'Russell J, Tacket CO, Brotman RM, Davis CC, Ault K, Peralta L, Forney LJ (2011). Vaginal',
        'microbiome of reproductive-age women. *Proceedings of the National Academy of Sciences*',
        '108 (Suppl 1), 4680-4687.', doi('10.1073/pnas.1002611107')),
      data = c(
        'the counts, taxonomy and metadata of the paper\'s supplement, from the',
        'MicrobiomeBenchmarkData collection of Gamboa-Tuz, Ramos and Waldron on Zenodo',
        paste0(doi('10.5281/zenodo.6911027'), ','), 'under', paste0(cc_by, '.')),
      reads = 'NCBI SRA, study [SRP003167](https://www.ncbi.nlm.nih.gov/sra/?term=SRP003167).' ))
})


#______________________________________________________________________________
# Oral microbiome and oral mucositis in head and neck cancer (Zhang 2024).
#______________________________________________________________________________

local({

  zenodo <- 'https://zenodo.org/records/17179980/files/'

  counts <- as.matrix(read.csv(
    fetch(paste0(zenodo, 'OTU_table.csv?download=1'), 'd658a940e618c8712c064ca29ca41982'),
    row.names = 1, check.names = FALSE ))
  taxa <- read.csv(
    fetch(paste0(zenodo, 'taxonomy_table.csv?download=1'), '8462041e9af0c0db41d90fd51c9fb603'),
    row.names = 1 )
  tree <- read_tree(fetch(paste0(zenodo, 'FeatureTable.tre?download=1'), 'a418e9bbcccdd3edeefd30f8e8df61ce'))
  meta <- read.csv(
    fetch(paste0(zenodo, 'patientdata_3obs_allresponses.csv?download=1'), 'a433fd2003556b2214b3b3c079f7b18f'),
    row.names = 1 )

  # The table also holds visits without symptom scores; the metadata, one
  # visit without a sample. The visit dates (`date`, `time`) are left out:
  # `day` counts the days since the first visit.
  samples <- intersect(rownames(meta), colnames(counts))
  meta    <- meta[samples, ]
  symptoms <- setdiff(names(meta), c('id', 'redcap_event_name', 'date', 'new_event', 'time', 'timediff'))
  meta <- data.frame(
    row.names = samples,
    patient   = meta$id,
    visit     = as.integer(sub('^follow_up_', '', sub('^baseline$', '0', meta$redcap_event_name))),
    day       = meta$timediff,
    meta[, symptoms] )
  stopifnot(!anyNA(meta$visit))

  # SILVA; OTUs that were not classified are "Unmapped".
  names(taxa) <- tools::toTitleCase(names(taxa))
  taxa[] <- lapply(taxa, function (x) ifelse(is.na(x) | x %in% c('', 'Unmapped'), NA, x))

  save_project(
    key      = 'hnc-mucositis',
    folder   = 'Human/Oral',
    counts   = counts[, samples],
    metadata = meta,
    taxonomy = taxa,
    tree     = tree,
    id       = 'Oral microbiome and oral mucositis in head and neck cancer treatment',
    comment  = describe(
      about = c(
        '16S rRNA gene (V4) OTUs of', length(samples), 'buccal swabs from', length(unique(meta$patient)),
        'patients treated for squamous cell carcinoma of the head and neck, taken before treatment',
        '(`visit` 0), then about weekly during treatment and after its end (`visit` 1 to 14;',
        '`day` counts the days since the first visit). At each visit the patient rated 28',
        'symptoms of the MD Anderson Symptom Inventory, Head and Neck module, from 0 to 10, one',
        'column each: `mucositis` (mouth and throat sores) is the oral mucositis score whose',
        'course over treatment the paper relates to the oral microbiome; `pain`, `swallow`,',
        '`taste`, `drymouth` and `mucus` go with it. The counts are rarefied to 1,420 reads per',
        'sample, as the authors published them; the visit dates are left out.'),
      publication = c(
        'Zhang L, San Valentin EMD, John TM, Jenq RR, Do KA, Hanna EY, Peterson CB, Reyes-Gibby CC',
        '(2024). Influence of oral microbiome on longitudinal patterns of oral mucositis severity',
        'in patients with squamous cell carcinoma of the head and neck. *Cancer* 130(1), 150-161.',
        paste0(doi('10.1002/cncr.35001'), '.'), 'Reanalysed in Kodikara S, Mao J, San Valentin EMD,',
        'Do KA, Reyes-Gibby CC, Le Cao KA (2025). Oral microbial signatures of head and neck',
        'cancer patients with diverse longitudinal oral mucositis severity patterns. *bioRxiv*.',
        doi('10.1101/2025.07.15.665024')),
      data = c(
        'the authors\' OTU table, taxonomy, tree and patient data, from Zenodo',
        paste0(doi('10.5281/zenodo.17179980'), ','), 'under', paste0(cc_by, '.')) ))
})


#______________________________________________________________________________
# Moving pictures of the human microbiome (Caporaso 2011): gut, tongue and
# both palms of two people, almost daily for up to 15 months, from Qiita
# study 550.
#______________________________________________________________________________

local({

  qiita <- 'https://qiita.ucsd.edu/'

  # Qiita zips its downloads anew each time, so the MD5s are of the files
  # inside. Artifact 44966: closed-reference OTUs against Greengenes 13_8
  # (97%), with their taxonomy. Artifact 127152: the deblurred reads of the
  # same samples placed with SEPP into the Greengenes 13_8 reference tree,
  # whose tips include every one of those OTUs.
  unzipped <- function (url, file, md5) {
    dir <- tempfile()
    utils::unzip(fetch(url), files = file, exdir = dir)
    path <- file.path(dir, file)
    stopifnot(identical(unname(tools::md5sum(path)), md5))
    path
  }

  biom <- read_biom(unzipped(
    paste0(qiita, 'public_artifact_download/?artifact_id=44966'),
    'BIOM/44966/otu_table.biom', 'c811333bcbfc68642c0edc58b9b50d99' ))
  tree <- read_tree(unzipped(
    paste0(qiita, 'public_artifact_download/?artifact_id=127152'),
    'BIOM/127152/insertion_tree.relabelled.tre', '6192cdd2860bb214905acfa480d94142' ))
  meta <- read.delim(unzipped(
    paste0(qiita, 'public_download/?data=sample_information&study_id=550'),
    'templates/550_20230206-101822.txt', 'fc254647dc5f8375ff90af86c11e9e78' ),
    colClasses = 'character', check.names = FALSE )

  # Without the 13 samples the authors found to be mislabeled.
  meta    <- meta[meta$mislabeled == 'FALSE', ]
  counts  <- as.matrix(biom$counts)
  samples <- intersect(meta$sample_name, colnames(counts))
  meta    <- meta[match(samples, meta$sample_name), ]

  # The study's own sample names: "550.L1S8.s.1.sequence" is L1S8.
  ids <- sub('^550\\.([^.]+)\\..*$', '\\1', samples)
  stopifnot(!anyDuplicated(ids))

  # Without the calendar dates: `day` counts from the first sample.
  meta <- data.frame(
    row.names = ids,
    subject   = meta$host_subject_id,
    sex       = meta$sex,
    site      = c(feces = 'gut', L_palm = 'left palm', R_palm = 'right palm', Tongue = 'tongue')[meta$common_sample_site],
    day       = as.integer(meta$days_since_experiment_start) )
  stopifnot(!anyNA(meta))

  counts <- counts[, samples]
  colnames(counts) <- ids

  # OTUs seen in fewer than 5 samples are left out, to keep the file small.
  counts <- counts[rowSums(counts > 0) >= 5, ]

  # Greengenes 13_8: "k__Bacteria", ..., "g__", "s__". A species is named
  # with its genus, and only where the genus is known.
  ranks <- c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species')
  taxa  <- as.data.frame(biom$taxonomy)
  rownames(taxa) <- taxa$.otu
  taxa  <- taxa[rownames(counts), ranks]
  taxa[] <- lapply(taxa, function (x) {
    x <- sub('^[a-z]__', '', as.character(x))
    ifelse(is.na(x) | x == '', NA, x) })
  taxa$Species <- ifelse(is.na(taxa$Genus) | is.na(taxa$Species), NA, paste(taxa$Genus, taxa$Species))

  save_project(
    key      = 'moving-pictures',
    folder   = 'Human/Body_Sites',
    counts   = counts,
    metadata = meta,
    taxonomy = taxa,
    tree     = tree,
    id       = 'Moving pictures of the human microbiome: gut, tongue and palms of two people',
    comment  = describe(
      about = c(
        '16S rRNA gene (V4) amplicons of', ncol(counts), 'samples from two healthy adults (`subject`',
        'F4, a woman, and M3, a man), sampled at four body sites (`site`: gut, by stool; tongue;',
        'left palm; right palm) almost daily, for six months (F4) and fifteen months (M3). `day`',
        'counts the days since the first sample. The paper found the body sites and the two',
        'people consistently different, with a small core of taxa and large day-to-day changes',
        'at every site. Reads are counted in closed-reference 97% OTUs of Greengenes 13_8; OTUs',
        'seen in fewer than five samples, and the 13 samples the authors found mislabeled, are',
        'left out.'),
      publication = c(
        'Caporaso JG, Lauber CL, Costello EK, Berg-Lyons D, Gonzalez A, Stombaugh J, Knights D,',
        'Gajer P, Ravel J, Fierer N, Gordon JI, Knight R (2011). Moving pictures of the human',
        'microbiome. *Genome Biology* 12, R50.', doi('10.1186/gb-2011-12-5-r50')),
      data = c(
        'Qiita study [550](https://qiita.ucsd.edu/public/?study_id=550): the OTU table and its',
        'Greengenes taxonomy from artifact 44966, the Greengenes 13_8 tree from the SEPP',
        'insertion tree of artifact 127152, and the sample information, under the',
        '[BSD 3-Clause licence](https://qiita.ucsd.edu/static/doc/html/faq.html) of Qiita\'s data.'),
      reads = 'EBI ENA, study [ERP021896](https://www.ebi.ac.uk/ena/browser/view/ERP021896).' ))
})
