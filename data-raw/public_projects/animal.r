#______________________________________________________________________________
# Animal-associated microbiomes, 16S rRNA gene amplicons: wild mammals
# (Animal/Mammals), laboratory mice (Animal/Laboratory_Mice) and coral reef
# animals (Animal/Marine_Animals).
#
# Several of these studies were deposited in Dryad, whose files cannot be
# downloaded by script; Zenodo keeps a copy of each Dryad deposit, under the
# Dryad DOI and the same CC0 waiver, and these are downloaded from there.
#______________________________________________________________________________

cc0 <- '[CC0 1.0](https://creativecommons.org/publicdomain/zero/1.0/)'
zenodo_file <- function (record, file, md5 = NULL)
  fetch(sprintf('https://zenodo.org/records/%s/files/%s', record, file), md5)

# The tables of a phyloseq object read with readRDS() or load(), without
# needing phyloseq: its slots are attributes, and its otu_table, tax_table
# and sam_data are a matrix, a matrix and a list underneath. Without
# phyloseq installed, even dim() of a slot fails, so each is stripped to its
# plain vector or list first.
animal_phyloseq <- function (x) {
  plain <- function (m) {
    a <- attributes(m)
    attributes(m) <- NULL
    list(value = asS3(m, complete = FALSE), attr = a)
  }
  slot_matrix <- function (m) {
    m <- plain(m)
    structure(m$value, dim = m$attr$dim, dimnames = m$attr$dimnames)
  }
  otu  <- slot_matrix(attr(x, 'otu_table'))
  if (!isTRUE(attr(attr(x, 'otu_table'), 'taxa_are_rows'))) otu <- t(otu)
  sam  <- plain(attr(x, 'sam_data'))
  meta <- as.data.frame(
    lapply(sam$value, function (v) if (is.factor(v)) as.character(v) else v),
    col.names = sam$attr$names, check.names = FALSE, stringsAsFactors = FALSE )
  rownames(meta) <- sam$attr$row.names
  tree <- attr(x, 'phy_tree')
  list(
    counts   = otu,
    metadata = meta,
    taxonomy = as.data.frame(slot_matrix(attr(x, 'tax_table')), stringsAsFactors = FALSE),
    tree     = if (identical(class(tree), 'phylo')) tree )
}

# A taxonomy table from QIIME-style lineages ("k__Bacteria; p__Firmicutes;
# ..."), or the cleaning of one already split into ranks: rank prefixes
# ("k__", "D_6__") stripped, and empty, unclassified and uncultured names NA.
animal_taxonomy <- function (x, ranks = c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus'), ids = NULL) {
  if (is.character(x) && is.null(dim(x))) {
    x <- t(vapply(strsplit(x, ';', fixed = TRUE), function (p)
      trimws(c(p, rep(NA, length(ranks)))[seq_along(ranks)]), character(length(ranks))))
    rownames(x) <- ids
  }
  x <- as.data.frame(x, stringsAsFactors = FALSE)[, seq_along(ranks), drop = FALSE]
  x[] <- lapply(x, function (v) {
    v <- trimws(sub('^[A-Za-z]_[0-9]*_+', '', as.character(v)))
    v[grepl('^$|^n/a$|^NA$|unclassified|^uncultured|^unidentified|metagenome$|^Ambiguous_taxa|^Unknown', v, ignore.case = TRUE)] <- NA
    v })
  names(x) <- ranks
  x
}


#______________________________________________________________________________
# Wild meerkats, Kalahari: diurnal, seasonal and lifetime gut dynamics.
#______________________________________________________________________________

local({

  ps <- animal_phyloseq(readRDS(zenodo_file(
    5337076, 'processed_data_phyloseq.RDS', '17cf2181306afd547ff66c7483fbec14' )))

  # 26,122 ASVs, most seen in one or two samples; those in fewer than five
  # of the 1,109 samples are left out to keep the file small.
  counts <- ps$counts[rowSums(ps$counts > 0) >= 5, ]

  m    <- ps$metadata
  meta <- data.frame(
    row.names         = rownames(m),
    Individual        = m$IndividID,
    Group             = m$GroupAtSampling,
    Sex               = m$Sex,
    Age               = round(m$AgeAtSamplingYears, 2),
    AgeClass          = tolower(m$AgeCat),
    Status            = tolower(m$SocialStatus),
    Condition         = round(m$Condition_weight, 1),
    TimeOfDay         = tolower(m$SampleTimeCat),
    HoursAfterSunrise = round(m$HoursAfterSunrise, 2),
    HoursForaging     = round(m$HoursSinceForagingStart, 2),
    Season            = ifelse(m$Season == 'DRY WINTER', 'dry winter', 'wet summer'),
    Year              = as.integer(m$Year),
    Month             = as.integer(m$month),
    TempHour          = m$HourlyTemp,
    TempMax           = m$Temp_max,
    TempMin           = m$Temp_min,
    RainfallMonth     = m$sum_rainfall_month,
    Storage           = tolower(m$Storage),
    LoadFactor        = signif(m$scaling_factor, 4),
    stringsAsFactors  = FALSE )

  save_project(
    key      = 'meerkats',
    folder   = 'Animal/Mammals',
    counts   = counts,
    metadata = meta,
    taxonomy = animal_taxonomy(ps$taxonomy[rownames(counts), ]),
    tree     = ps$tree,
    id       = 'Diurnal, seasonal and lifetime gut microbiome dynamics in wild meerkats',
    comment  = describe(
      about = c(
        'Fecal 16S rRNA gene (V4) amplicon sequence variants of 1,109 samples from 235 wild meerkats',
        '(*Suricata suricatta*, `Individual`) in 42 social groups (`Group`) of the Kalahari Meerkat',
        'Project, South Africa, collected over 20 years (`Year`, `Month`). Samples were taken in the',
        'morning or afternoon (`TimeOfDay`, `HoursAfterSunrise`, `HoursForaging`), in the dry winter',
        'or wet summer (`Season`), from meerkats of known `Age` (years; `AgeClass` young,',
        'middleaged, old), `Sex` and social `Status` (dominant or subordinate), with air',
        'temperatures and monthly rainfall. A spike-in measured bacterial load: a sample\'s reads',
        'times its `LoadFactor` estimate its load (16S copies) relative to the other samples. The',
        'spike-in reads are removed; ASVs seen in fewer than five samples are left out here.'),
      publication = c(
        'Risely A, Wilhelm K, Clutton-Brock T, Manser MB, Sommer S (2021). Diurnal oscillations in',
        'gut bacterial load and composition eclipse seasonal and lifetime dynamics in wild meerkats.',
        '*Nature Communications* 12, 6017.', doi('10.1038/s41467-021-26298-5')),
      data = c(
        'the authors\' phyloseq object (ASV table, SILVA taxonomy, fragment-insertion tree and',
        'metadata), from Zenodo', paste0(doi('10.5281/zenodo.5337076'), ','), 'under', paste0(cc_by, '.')),
      reads = paste0(bioproject('PRJNA764180'), '.') ))
})


#______________________________________________________________________________
# Large herbivores of Etosha National Park, Namibia: host phylogeny.
#______________________________________________________________________________

local({

  qza <- function (file, md5, inner) {
    dir <- tempfile()
    unzip(zenodo_file(17382208, file, md5), exdir = dir)
    list.files(dir, paste0('^', inner, '$'), recursive = TRUE, full.names = TRUE)
  }
  biom <- read_biom(qza('herbivoretable-clean-unassigned-Unk-Euk.qza', '73392c65b40bbc1594115e8b80e05e7c', 'feature-table.biom'))
  taxa <- read.delim(qza('taxonomySILVA.qza', 'eb3d674fced3122697a1cbb5011c4e19', 'taxonomy.tsv'), row.names = 1)
  tree <- read_tree(qza('herbivorerooted-tree-filtered.qza', '8c35d9237c2c2e67437688f49cc3e095', 'tree.nwk'))
  meta <- read.delim(zenodo_file(17382208, 'HerbivoreMeta2.tsv', 'b65c2435eab28d227b5fd8b74ab4f560'), row.names = 1)

  # 27,340 ASVs; the 13,686 seen in only one sample are left out.
  counts <- as.matrix(biom$counts)
  counts <- counts[rowSums(counts > 0) >= 2, ]

  species <- c(
    BW = 'Blue wildebeest', BZ = 'Plains zebra', ED = 'Common eland', EL = 'African elephant',
    GB = 'Gemsbok', GI = 'Giraffe', HZ = 'Hartmann\'s mountain zebra', IM = 'Black-faced impala',
    KU = 'Greater kudu', RH = 'Red hartebeest', SB = 'Springbok' )
  stopifnot(all(meta$sample_Species %in% names(species)))
  meta <- data.frame(
    row.names = rownames(meta),
    Species   = unname(species[meta$sample_Species]),
    Family    = meta$Family,
    Gut       = tolower(meta$GutMorph),
    Diet      = tolower(meta$FeedStrat),
    Sex       = meta$Sex,
    Zone      = meta$Zone,
    Waterhole = meta$Waterhole,
    stringsAsFactors = FALSE )[colnames(counts), ]

  save_project(
    key      = 'etosha-herbivores',
    folder   = 'Animal/Mammals',
    counts   = counts,
    metadata = meta,
    taxonomy = animal_taxonomy(taxa[rownames(counts), 'Taxon'], ids = rownames(counts),
      ranks = c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus')),
    tree     = tree,
    id       = 'Gut microbiomes of the large herbivores of Etosha National Park, Namibia',
    comment  = describe(
      about = c(
        'Fecal 16S rRNA gene (V4) amplicon sequence variants of 312 wild herbivores of 11 species',
        '(`Species`) in four families (`Family`: Bovidae, Elephantidae, Equidae, Giraffidae),',
        'collected at 36 waterholes (`Waterhole`) in three zones (`Zone`) of Etosha National Park.',
        'Each species is classed by its gut (`Gut`: ruminant or nonruminant) and its diet',
        '(`Diet`: grazer, browser or mixed feeder). The study asks whether related hosts carry',
        'similar microbiomes (phylosymbiosis). ASVs seen in only one sample are left out here.'),
      publication = c(
        'Jensen R, McKenney EA, Beasley JC, Cloete CC, Melton M, Lafferty DJR (2025).',
        'Phylogenetic influence on gut microbiome diversity within an African herbivore',
        'community. *BMC Ecology and Evolution* 26, 8.', doi('10.1186/s12862-025-02489-2')),
      data = c(
        'the authors\' ASV table, SILVA taxonomy, rooted tree and metadata, from Zenodo',
        paste0(doi('10.5281/zenodo.17382208'), ','), 'under', paste0(cc_by, '.')),
      reads = 'in the same Zenodo deposit.' ))
})


#______________________________________________________________________________
# Antarctic fur seal skin: colony, mothers and pups.
#______________________________________________________________________________

local({

  si   <- function (name, md5) zenodo_file(4975170, paste0('AFSmicrobiome_SI_', name), md5)
  otu  <- read.delim(si('OTUtable_final_trimmed_allSamples_Rinput_DatasetS9.txt', '7de402f8c4527d577c3616fa07cac273'),
                     row.names = 1, check.names = FALSE)
  taxa <- read.delim(si('otuRDPclassification_phyloseqIn_Rinput_DatasetS8.txt', '97e4ddd072efa951ad0db14503db0942'),
                     row.names = 1)
  meta <- read.delim(si('Metadata_allSamples_Rinput_DatasetS11.txt', 'dd760565985d6aa1d4ce7f45f55bca87'),
                     row.names = 1)
  tree <- read_tree(si('outgroup_pynastAligned_filtered_Rinput_DatasetS14.tre', '5948281c2f40a78fe02d6ebae69aace0'))

  counts <- as.matrix(otu)
  meta   <- data.frame(
    row.names = rownames(meta),
    Colony    = ifelse(meta$Beach == 'Freshwater', 'Freshwater Beach', 'Special Study Beach'),
    Age       = ifelse(meta$Age == 'M', 'mother', 'pup'),
    Sex       = meta$Sex,
    Pair      = meta$PairID,
    stringsAsFactors = FALSE )[colnames(counts), ]

  save_project(
    key      = 'fur-seal-skin',
    folder   = 'Animal/Mammals',
    counts   = counts,
    metadata = meta,
    taxonomy = animal_taxonomy(taxa[rownames(counts), ],
      ranks = c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus')),
    tree     = tree,
    id       = 'Skin microbiomes of Antarctic fur seal mothers and pups in two colonies',
    comment  = describe(
      about = c(
        'Skin swab 16S rRNA gene OTUs of 48 Antarctic fur seal (*Arctocephalus gazella*)',
        'mother and pup pairs (`Pair`; `Age` mother or pup; `Sex`) at Bird Island, South',
        'Georgia, from two neighbouring breeding colonies (`Colony`): the crowded Special Study',
        'Beach and the sparser Freshwater Beach, which has a stream running through it. Colonies',
        'differ in their skin bacteria, and mothers and their own pups share theirs.'),
      publication = c(
        'Grosser S, Sauer J, Paijmans AJ, Caspers BA, Forcada J, Wolf JBW, Hoffman JI (2019). Fur',
        'seal microbiota are shaped by the social and physical environment, show mother-offspring',
        'similarities and are associated with host genetic quality. *Molecular Ecology* 28,',
        '2406-2422.', doi('10.1111/mec.15070')),
      data = c(
        'the authors\' OTU table, taxonomy, tree and metadata, from Dryad',
        paste0(doi('10.5061/dryad.cj05t65'), ' (copied from Zenodo),'), 'under', paste0(cc0, '.')),
      reads = '[ENA PRJEB28012](https://www.ebi.ac.uk/ena/browser/view/PRJEB28012).' ))
})


#______________________________________________________________________________
# Wild field voles, Kielder Forest: capture, captivity and cull.
#______________________________________________________________________________

local({

  xlsx <- zenodo_file(7616369, 'OTU_Read_Counts.xlsx', 'd23b7de6d4ea3fcd78a385fdccb8d5c3')
  tree <- read_tree(zenodo_file(7616369, 'vole_mb_phylo.tree', '98646bb18a5cde51c1cf506dcb2a3aaf'))
  otu  <- as.data.frame(readxl::read_excel(xlsx, 'OTU_Read_Counts'))
  taxa <- as.data.frame(readxl::read_excel(xlsx, 'OTU_Taxonomy'))
  m    <- as.data.frame(readxl::read_excel(xlsx, 'MetaData', na = 'n/a'))

  # The count sheet names a culled vole's caecum and faeces samples alike
  # ("V375"); the metadata sheet tells them apart ("V375.C", "V375.F").
  ids <- with(otu, ifelse(SAMPLE_TYPE == 'Caecum', paste0(SAMPLE_ID, '.C'),
                   ifelse(SAMPLE_TYPE == 'Faeces_Cross_Sectional', paste0(SAMPLE_ID, '.F'), SAMPLE_ID)))
  counts <- t(as.matrix(otu[, -(1:3)]))
  colnames(counts) <- ids
  rownames(taxa)   <- taxa$OTU

  type <- c(Faeces_Longitudinal = 'feces, trapped', Faeces_Cross_Sectional = 'feces, culled', Caecum = 'caecum, culled')
  meta <- data.frame(
    row.names  = m$SAMPLE_ID,
    Vole       = ifelse(is.na(m$PIT_TAG), NA, sprintf('%.0f', m$PIT_TAG)),
    SampleType = unname(type[m$SAMPLE_TYPE]),
    Session    = as.integer(m$Session),
    Day        = as.integer(m$Julian_date),
    Age        = tolower(m$Age),
    Sex        = ifelse(m$Sex %in% c('F', 'M'), m$Sex, NA),
    Mass       = as.numeric(m$`Mass(g)`),
    Length     = as.numeric(m$`Snout_to_Vent_Length(cm)`),
    SMI        = round(as.numeric(m$SMI), 2),
    LensWeight = round(as.numeric(m$`Lens_weight(g)`), 2),
    Pinworm    = as.character(as.logical(m$S.obvelata.Infection)),
    Tapeworm   = as.character(as.logical(m$Tapeworm.Infection)),
    stringsAsFactors = FALSE )[colnames(counts), ]

  save_project(
    key      = 'field-voles',
    folder   = 'Animal/Mammals',
    counts   = counts,
    metadata = meta,
    taxonomy = animal_taxonomy(taxa[rownames(counts), -1], ranks = c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus')),
    tree     = tree,
    id       = 'Gut microbiomes of wild field voles over a season of trapping, and after capture',
    comment  = describe(
      about = c(
        'Gut 16S rRNA gene (V4) OTUs (97% similarity) of 531 samples from wild field voles (*Microtus agrestis*,',
        '`Vole`) in Kielder Forest, UK, from March to August 2017. Feces were taken from voles',
        'live-trapped in twelve sessions (`Session`, `Day` of the year), and from voles culled after',
        'one or two days in captivity, with their caecum contents (`SampleType`). With each vole\'s',
        '`Age` class, `Sex`, body `Mass` (g), snout-to-vent `Length` (mm, though the authors\'',
        'readme says cm), scaled mass index (`SMI`), and for culled voles eye `LensWeight` (an age',
        'proxy) and `Pinworm` and `Tapeworm` infection.'),
      publication = c(
        'Fenn J, Taylor C, Goertz S, Wanelik KM, Paterson S, Begon M, Jackson J, Bradley J (2023).',
        'Discrete patterns of microbiome variability across timescales in a wild rodent population.',
        '*BMC Microbiology* 23, 87.', doi('10.1186/s12866-023-02824-x')),
      data = c(
        'the authors\' OTU counts, taxonomy, tree and metadata, from Dryad',
        paste0(doi('10.5061/dryad.08kprr559'), ' (its first version, copied to Zenodo),'),
        'under', paste0(cc0, '.')) ))
})


#______________________________________________________________________________
# Ovariectomy and the mouse gut microbiome.
#______________________________________________________________________________

local({

  biom <- read_biom(zenodo_file(4203456, 'table.sham.ovex.biom', 'e68a86c8ea7ba0a16e66fa2eabcdaeac'))
  tree <- read_tree(zenodo_file(4203456, 'tree.nwk', '6a31fb6723b54a8f55ae9a4b39736779'))
  taxa <- read.csv(zenodo_file(4203456, 'tax.sham.ovex.csv', '2c44d04e1a2c83f803e1be41a8bbcb39'), row.names = 1)
  m    <- read.delim(zenodo_file(4203456, 'ovex_mapping_sham_ovex_sample_removed.tsv', '27da5299c07cae6de80778a2f5e377df'),
                     row.names = 1)

  counts <- as.matrix(biom$counts)
  meta   <- data.frame(
    row.names = rownames(m),
    Mouse     = as.character(m$iden),
    Treatment = ifelse(m$Treatment == 'Ovex', 'OVX', 'sham'),
    Week      = as.integer(m$time),
    Cage      = m$Cage,
    stringsAsFactors = FALSE )[colnames(counts), ]

  save_project(
    key      = 'ovx-mice',
    folder   = 'Animal/Laboratory_Mice',
    counts   = counts,
    metadata = meta,
    taxonomy = animal_taxonomy(taxa[rownames(counts), 'taxonomy'], ids = rownames(counts),
      ranks = c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus')),
    tree     = tree,
    id       = 'Ovariectomy and the gut microbiome of adult female mice',
    comment  = describe(
      about = c(
        'Fecal 16S rRNA gene (V4) amplicon sequence variants of 20 female C57BL/6N mice (`Mouse`),',
        'ten ovariectomized and ten sham-operated at 8 weeks of age (`Treatment` OVX or sham),',
        'housed two to a cage (`Cage`) and sampled before surgery (`Week` 0) and weekly for five',
        'weeks after, 119 samples. Ovariectomized mice gained weight from week 2, and their gut',
        'communities shifted in composition but not in diversity.'),
      publication = c(
        'Sau L, Olmstead CM, Cui LJ, Chen A, Shah RS, Kelley ST, Thackray VG (2021). Alterations',
        'in gut microbiota do not play a causal role in diet-independent weight gain caused by',
        'ovariectomy. *Journal of the Endocrine Society* 5(1), bvaa173.', doi('10.1210/jendso/bvaa173')),
      data = c(
        'the authors\' ASV table, Greengenes taxonomy, tree and mapping file, from Zenodo',
        paste0(doi('10.5281/zenodo.4203456'), ','), 'under', paste0(cc_by, '.')),
      reads = '[ENA PRJEB40801](https://www.ebi.ac.uk/ena/browser/view/PRJEB40801).' ))
})


#______________________________________________________________________________
# Rapamycin and the oral microbiome of aged mice.
#______________________________________________________________________________

local({

  biom <- read_biom(zenodo_file(4977535, 'An_feature_table_w_taxonomy.biom', 'b61b1363a5ce4e84a2c9fc194f38ec36'))
  tree <- read_tree(zenodo_file(4977535, 'tree.nwk', '52674c95ef14517680b996ed3fafe419'))
  m    <- read.delim(zenodo_file(4977535, 'An_metadata.txt', '30a0d92830cc4106e1fbada6d91e25c5'), row.names = 1)

  counts <- as.matrix(biom$counts)
  taxa   <- as.data.frame(biom$taxonomy)
  rownames(taxa) <- taxa$.otu
  meta   <- data.frame(
    row.names = rownames(m),
    Group     = sub('_', ' + ', tolower(m$Designation)),
    Age       = ifelse(grepl('^Old', m$Designation), 'old', 'young'),
    Treatment = ifelse(m$Treatment_Only == 'Pos', 'rapamycin', 'control'),
    AgeMonths = m$Age_months,
    Site      = ifelse(m$Site_Location == 'JX', 'JAX', 'NIA-UW'),
    stringsAsFactors = FALSE )[colnames(counts), ]

  save_project(
    key      = 'rapamycin-oral',
    folder   = 'Animal/Laboratory_Mice',
    counts   = counts,
    metadata = meta,
    taxonomy = animal_taxonomy(taxa[rownames(counts), -1],
      ranks = c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species')),
    tree     = tree,
    id       = 'Rapamycin and the oral microbiome of aged mice',
    comment  = describe(
      about = c(
        '16S rRNA gene (V3-V4) amplicon sequence variants of the mandibles (teeth and gums) of 44',
        'C57BL/6 mice, young (6 months) or old (22 months) (`Age`, `AgeMonths`), fed rapamycin',
        '(42 ppm in food) or a control diet for 8 weeks (`Treatment`; both together in `Group`),',
        'from two colonies (`Site`: the Jackson Laboratory, JAX, and NIA mice aged at the University',
        'of Washington). Rapamycin shifted the oral microbiome of old mice toward that of young',
        'ones. Taxonomy is from the Human Oral Microbiome Database.'),
      publication = c(
        'An JY, Kerns KA, Ouellette A, Robinson L, Morris HD, Kaczorowski C, Park SI, Mekvanich T,',
        'Kang A, McLean JS, Cox TC, Kaeberlein M (2020). Rapamycin rejuvenates oral health in aging',
        'mice. *eLife* 9, e54318.', doi('10.7554/eLife.54318')),
      data = c(
        'the authors\' ASV table with taxonomy, tree and metadata, from Dryad',
        paste0(doi('10.5061/dryad.f4qrfj6sn'), ' (copied from Zenodo),'), 'under', paste0(cc0, '.')),
      reads = '[ENA PRJEB35672](https://www.ebi.ac.uk/ena/browser/view/PRJEB35672).' ))
})


#______________________________________________________________________________
# Surface microbiomes of coral reef animals, Mayotte.
#______________________________________________________________________________

local({

  env <- new.env()
  load(zenodo_file(5007114, 'SM3-ps_Chiarello_et_al2020.rData', 'b541731e2bf87f3dfcf62bffb450977d'), envir = env)
  stopifnot(identical(ls(env), 'ps_Chiarello_et_al2020'))
  ps <- animal_phyloseq(env$ps_Chiarello_et_al2020)

  m    <- ps$metadata
  host <- ifelse(is.na(m$Host_genus), NA, trimws(paste(m$Host_genus, ifelse(is.na(m$Host_species), 'sp.', m$Host_species))))
  meta <- data.frame(
    row.names  = rownames(m),
    Site       = tolower(m$Site),
    SampleType = m$Sample_type,
    HostType   = ifelse(m$Sample_type == 'water', 'seawater', tolower(m$Host_type)),
    HostGroup  = ifelse(m$Sample_type == 'water', 'seawater', m$Host_subtype),
    HostGenus  = m$Host_genus,
    Host       = host,
    stringsAsFactors = FALSE )

  save_project(
    key      = 'reef-animals',
    folder   = 'Animal/Marine_Animals',
    counts   = ps$counts,
    metadata = meta,
    taxonomy = animal_taxonomy(ps$taxonomy),
    id       = 'Surface microbiomes of coral reef animals and seawater in Mayotte',
    comment  = describe(
      about = c(
        '16S rRNA gene (V4) amplicon sequence variants from the surfaces of 263 reef animals and',
        '35 seawater samples on a barrier and a fringing reef (`Site`) of the Mayotte',
        'lagoon, Indian Ocean, in November 2015: fishes, hard and soft corals, crustaceans,',
        'echinoderms, molluscs and sponges (`HostGroup`; `HostType` vertebrate, invertebrate or',
        'seawater; `HostGenus`, `Host` species), sampled as mucus or with a swab (`SampleType`).',
        'Most of the animals\' bacterial diversity is not found in the plankton around them.'),
      publication = c(
        'Chiarello M, Auguet JC, Graham NAJ, Claverie T, Sucré E, Bouvier C, Rieuvilleneuve F,',
        'Restrepo-Ortiz CX, Bettarel Y, Villéger S, Bouvier T (2020). Exceptional but vulnerable',
        'microbial diversity in coral reef animal surface microbiomes. *Proceedings of the Royal',
        'Society B* 287, 20200642.', doi('10.1098/rspb.2020.0642')),
      data = c(
        'the authors\' phyloseq object (ASV table, SILVA taxonomy and metadata), from Dryad',
        paste0(doi('10.5061/dryad.wh70rxwjw'), ' (copied from Zenodo),'), 'under', paste0(cc0, '.')),
      reads = paste0(bioproject('PRJNA506563'), ' and ', bioproject('PRJNA419057'), '.') ))
})
