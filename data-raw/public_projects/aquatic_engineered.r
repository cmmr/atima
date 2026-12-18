# Aquatic and engineered (built environment) studies: amplicon tables whose
# authors released them under a licence that allows passing them on. See
# ../public_projects.r.


# A taxonomy table from lineage columns whose ranks carry prefixes ("p__",
# "D_1__") and whose unclassified ranks are empty, "uncultured", or repeat
# a higher rank ("k__Bacteria" in the Phylum column).
aquatic_lineage <- function (tax, ranks, prefixes = substr(tolower(ranks), 1, 1)) {
  tax <- as.matrix(tax)
  out <- vapply(seq_along(ranks), function (i) {
    x  <- trimws(tax[, i])
    ok <- !is.na(x) & startsWith(x, paste0(prefixes[[i]], '__'))
    x  <- sub('^[a-z]__', '', x)
    x[!ok | x == '' | grepl('^(uncultured|unidentified|unknown)', x, ignore.case = TRUE)] <- NA
    x }, character(nrow(tax)))
  dimnames(out) <- list(rownames(tax), ranks)
  as.data.frame(out, stringsAsFactors = FALSE)
}


#______________________________________________________________________________
# Prokaryotes across the Gulf of Mexico (GOMECC-4 cruise, 2021).
#______________________________________________________________________________

local({

  # The ASV counts, as published to GBIF/OBIS (one row per ASV and sample).
  dwca <- fetch('https://ipt-obis.gbif.us/archive.do?r=noaa-aoml-gomecc4&v=1.7', 'de2e9a6715f51016a4f6a368cc7406d0')
  dir  <- tempfile()
  unzip(dwca, 'occurrence.txt', exdir = dir)
  occ_file <- file.path(dir, 'occurrence.txt')
  hdr  <- strsplit(readLines(occ_file, n = 1), '\t', fixed = TRUE)[[1]]
  keep <- c('organismQuantity', 'eventID', 'parentEventID', 'verbatimIdentification', 'taxonID')
  cc   <- ifelse(hdr %in% keep, 'character', 'NULL')
  cc[hdr == 'organismQuantity'] <- 'numeric'
  occ  <- read.delim(occ_file, colClasses = cc, quote = '', comment.char = '', na.strings = '')
  unlink(dir, recursive = TRUE)
  occ  <- occ[endsWith(occ$eventID, '_16S'), ]
  occ$taxonID <- sub('^ASV:', '', occ$taxonID)

  meta <- read.csv(
    fetch('https://zenodo.org/records/13102580/files/metadata_Aug2023.csv', '2a9591fb864526a15728aec6cf665b5f'),
    check.names = FALSE, encoding = 'UTF-8', na.strings = c('NA', '') )
  rownames(meta) <- meta$sample_name
  meta <- meta[meta$sample_name %in% occ$parentEventID & meta$sample_type == 'seawater', ]

  num <- function (x) suppressWarnings(as.numeric(x))
  md <- data.frame(
    row.names       = rownames(meta),
    station         = meta$station,
    transect        = meta$region,
    distance        = meta$distance,
    depth_category  = meta$depth_category,
    cluster         = meta$cluster_16S,
    depth_m         = num(meta$depth_meters),
    latitude        = num(meta$degrees_latitude),
    longitude       = -abs(num(meta$degrees_longitude)),   # degrees west, recorded as positive
    temperature     = num(meta$temp),
    salinity        = num(meta$salinity),
    oxygen          = num(meta$oxygen),
    phosphate       = num(meta$phosphate),
    silicate        = num(meta$silicate),
    nitrate         = num(meta$nitrate),
    nitrite         = num(meta$nitrite),
    ammonium        = num(meta$nh4),
    dic             = num(meta$dic),
    alkalinity      = num(meta$total_alkalinity),
    pH              = num(meta$pH_corrected),
    pCO2            = num(meta$pCO2_corrected),
    carbonate       = num(meta$carbonate),
    omega_aragonite = num(meta$OMEGA_AR) )
  md$depth_category <- factor(md$depth_category, c('Surface', 'DCM', 'Deep'))

  # The ASVs the paper analysed: not chloroplasts, mitochondria, eukaryotes
  # or unassigned.
  lineages <- tapply(occ$verbatimIdentification, occ$taxonID, `[`, 1)
  drop <- names(lineages)[!startsWith(lineages, 'd__') | grepl('Chloroplast|Mitochondria|Eukaryota', lineages)]
  occ  <- occ[occ$parentEventID %in% rownames(md) & !occ$taxonID %in% drop, ]

  # ASVs seen in a single sample are 7 in 8 of the ASVs but 4% of the reads.
  n_samples <- table(occ$taxonID)
  occ  <- occ[occ$taxonID %in% names(n_samples)[n_samples >= 2], ]

  asvs   <- names(sort(tapply(occ$organismQuantity, occ$taxonID, sum), decreasing = TRUE))
  counts <- matrix(0, length(asvs), nrow(md), dimnames = list(asvs, rownames(md)))
  counts[cbind(match(occ$taxonID, asvs), match(occ$parentEventID, rownames(md)))] <- occ$organismQuantity

  tax <- do.call(rbind, lapply(strsplit(lineages[asvs], ';', fixed = TRUE), function (p) c(trimws(p), rep(NA, 7))[1:7]))
  rownames(tax) <- asvs
  tax <- aquatic_lineage(tax, c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species'),
                         c('d', 'p', 'c', 'o', 'f', 'g', 's'))
  tax$Species <- NULL   # SILVA's "species" here are mostly "uncultured_marine" and the like

  save_project(
    key      = 'gulf-mexico-16s',
    folder   = 'Aquatic/Marine',
    counts   = counts,
    metadata = md,
    taxonomy = tax,
    id       = 'Prokaryotes across the Gulf of Mexico: depth, nutrients and carbonate chemistry',
    comment  = describe(
      about = c(
        'Prokaryotic 16S rRNA gene (V4-V5) amplicon sequence variants of 469 seawater samples',
        'from the 2021 GOMECC-4 cruise: 16 inshore-offshore transects around the Gulf of Mexico',
        'and one in the Atlantic at 27N (`transect`), sampled at the surface, the deep chlorophyll',
        'maximum and near the bottom (`depth_category`: Surface, DCM, Deep), in triplicate filters.',
        '`cluster` is the paper\'s grouping of the communities (Cluster 1: photic zone, Cluster 2:',
        'deep chlorophyll maximum, Cluster 3: aphotic zone). With temperature, salinity, oxygen,',
        'nutrients and the carbonate system (`dic`, `alkalinity`, `pH`, `pCO2`, `omega_aragonite`)',
        'of each water sample. As in the paper, chloroplast, mitochondrial, eukaryotic and',
        'unassigned ASVs are left out; so are the three sediment samples and the ASVs seen in one',
        'sample only (4% of the reads).'),
      publication = c(
        'Anderson SR, Silliman K, Barbero L, Gomez FA, Stauffer BA, Schnetzer A, Kelble CR,',
        'Thompson LR (2026). Microbial community dynamics over large spatial and environmental',
        'gradients in a subtropical ocean basin. *Applied and Environmental Microbiology* 92(2),',
        'e01889-25.', doi('10.1128/aem.01889-25')),
      data = c(
        'the ASV counts and SILVA 138.1 taxonomy from the authors\' GBIF/OBIS dataset',
        paste0(doi('10.15468/sm6fpz'), ' (version 1.7),'),
        'under [CC0 1.0](https://creativecommons.org/publicdomain/zero/1.0/), and the sample',
        'metadata from Zenodo', paste0(doi('10.5281/zenodo.13102580'), ','), 'under', paste0(cc_by, '.')),
      reads = paste0(bioproject('PRJNA887898'), '.') ))
})


#______________________________________________________________________________
# Airborne dust in Nigerian homes and childhood lower respiratory tract
# infections: bacteria and fungi, two projects in Engineered > Homes Ibadan.
#______________________________________________________________________________

local({

  zenodo <- 'https://zenodo.org/records/7599214/files/'
  keys   <- c('ibadan-homes-16s', 'ibadan-homes-its')

  studies <- list(
    list(key = keys[[1]], what = 'Bacterial 16S rRNA gene (V5-V6)', title = 'Bacteria',
         file = c('FAKUNLE_2023_ps_bac.submit.RDS', '7d59c982215644b3ff58b81a6ec06564')),
    list(key = keys[[2]], what = 'Fungal ITS1', title = 'Fungi',
         file = c('FAKUNLE_2023_ps_fungi.submit.RDS', 'c14c91ed7e35b3ef03cd6c1821fe23d8')) )

  for (s in studies) {

    # A phyloseq object, read without phyloseq: its slots are attributes.
    plain  <- function (x) array(as.vector(unclass(x)), dim = attr(x, 'dim'), dimnames = attr(x, 'dimnames'))
    ps     <- readRDS(fetch(paste0(zenodo, s$file[[1]]), s$file[[2]]))
    counts <- t(plain(attr(ps, 'otu_table')))   # samples were rows
    tax    <- plain(attr(ps, 'tax_table'))
    sd     <- attr(ps, 'sam_data')
    sd     <- as.data.frame(
      setNames(as.list(unclass(sd))[seq_along(attr(sd, 'names'))], attr(sd, 'names')),
      row.names = attr(sd, 'row.names') )
    stopifnot(identical(colnames(counts), rownames(sd)), identical(rownames(counts), rownames(tax)))

    # Each home's child, home and household; without the sampling dates,
    # the sample labels and the read counts of the pipeline.
    chr <- function (x) as.character(x)
    md  <- data.frame(
      row.names        = rownames(sd),
      group            = sub('s$', '', chr(sd$Category)),
      season           = chr(sd$Season),
      batch            = chr(sd$Batch),
      lrti_history     = chr(sd$LRTI_History),
      age_months       = as.numeric(sd$Age_month),
      sex              = chr(sd$Sex),
      breastfeeding    = sub('^0$', 'None', chr(sd$BF_duration_R_2)),
      immunization     = chr(sd$Immunization_R),
      home_type        = chr(sd$hom_typ),
      tenure           = chr(sd$house_own),
      household_size   = as.numeric(sd$no_in_hh),
      rooms            = as.numeric(sd$no_rooms),
      occupant_density = as.numeric(sd$Occup_den),
      years_in_home    = as.numeric(sd$yrs_in_hh),
      roof_leak        = chr(sd$roof_leak),
      mold             = chr(sd$Mold),
      damp             = chr(sd$Damp),
      smoking          = chr(sd$cigarrete),
      cooking_fuel     = chr(sd$Primary_fuel),
      pets             = chr(sd$Pets) )

    # SILVA 138 / UNITE lineages; a rank the classifier could not name
    # repeats the rank above it. Species are epithets, named here with their
    # genus.
    ranks <- c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species')
    lin   <- aquatic_lineage(tax, ranks)
    epithet <- sub('^s__', '', tax[, 'Species'])
    epithet[is.na(epithet) | grepl('__', epithet, fixed = TRUE) | epithet == ''] <- NA
    lin$Species <- ifelse(is.na(lin$Genus) | is.na(epithet), NA, paste(lin$Genus, epithet))

    # The ASVs are DNA sequences: number them by abundance.
    o <- order(rowSums(counts), decreasing = TRUE)
    counts <- counts[o, ]
    lin    <- lin[o, ]
    rownames(counts) <- rownames(lin) <- paste0('ASV', seq_len(nrow(counts)))

    # The bacterial table has 107,487 ASVs, most of them in one home only.
    reduced <- NULL
    if (s$key == keys[[1]]) {
      n_homes <- rowSums(counts > 0)
      counts  <- counts[n_homes >= 5, ]
      lin     <- lin[rownames(counts), ]
      reduced <- c(
        'To keep the file small, the bacterial table keeps the ASVs found in five homes or',
        'more: 16,659 of 107,487 ASVs, with 92% of the reads.')
    }

    save_project(
      key      = s$key,
      folder   = 'Engineered/Homes_Ibadan',
      counts   = counts,
      metadata = md,
      taxonomy = lin,
      id       = sprintf('%s in settled airborne dust of homes and childhood respiratory infections', s$title),
      comment  = describe(
        about = c(
          s$what, 'amplicon sequence variants of settled airborne dust, collected for 14 days',
          'with electrostatic dustfall collectors in the homes of children under five in Ibadan,',
          'Nigeria, in 2019 and 2020. `group` is the case-control design: the child had been',
          'treated for a lower respiratory tract infection (Case) or not (Control). With the',
          'season of sampling (`season`: Dry, Wet), the sequencing `batch`, the child\'s age,',
          'sex, breastfeeding and immunization, and the home\'s type, crowding, dampness, mold,',
          'smoking, cooking fuel and pets.', reduced,
          'The other community of the same homes is the public project',
          paste0('`', setdiff(keys, s$key), '`.')),
        publication = c(
          'Fakunle AG, Jafta N, Bossers A, Wouters IM, van Kersen W, Naidoo RN, Smit LAM (2023).',
          'Childhood lower respiratory tract infections linked to residential airborne bacterial',
          'and fungal microbiota. *Environmental Research* 231, 116063.',
          doi('10.1016/j.envres.2023.116063')),
        data = c(
          'the authors\' phyloseq objects (ASV table, taxonomy and metadata), from Zenodo',
          paste0(doi('10.5281/zenodo.7599214'), ','), 'under', paste0(cc_by, '.')),
        reads = paste0(bioproject('PRJNA930885'), '.') ))
  }
})


#______________________________________________________________________________
# The Home Microbiome Project: people, pets and the surfaces of their homes.
#______________________________________________________________________________

local({

  # Qiita study 2192: its closed-reference OTU table (artifact 2122) and
  # sample information. Qiita zips them on request, so their MD5s change.
  qiita <- 'https://qiita.ucsd.edu/'
  dir   <- tempfile()
  unzip(fetch(paste0(qiita, 'public_artifact_download/?artifact_id=2122')), exdir = dir)
  unzip(fetch(paste0(qiita, 'public_download/?data=sample_information&study_id=2192')), exdir = dir)
  biom <- read_biom(file.path(dir, 'processed_data', '62_otu_table.biom'))
  info <- read.delim(
    list.files(file.path(dir, 'templates'), pattern = '^2192_.*\\.txt$', full.names = TRUE),
    check.names = FALSE, quote = '', colClasses = 'character', na.strings = c('', 'not applicable', 'not provided') )
  unlink(dir, recursive = TRUE)
  rownames(info) <- info$sample_name

  # 24 samples have under 1,000 reads; 1,601 are left. The table's 35,175
  # OTUs make too big a file for that many samples: those with at least
  # 10,000 reads in all are kept, with 90% of the reads.
  counts <- as.matrix(biom$counts)
  counts <- counts[, colSums(counts) >= 1000]
  counts <- counts[rowSums(counts) >= 10000, ]
  info   <- info[colnames(counts), ]

  md <- data.frame(
    row.names = rownames(info),
    family    = paste('Family', info$family),
    house     = info$house,
    moved     = ifelse(info$moved == 'TRUE', 'Yes', 'No'),
    move_time = info$move_time,
    source    = info$source,
    surface   = gsub('_', ' ', info$surface),
    subject   = info$subject,
    day       = as.numeric(sub('^D', '', info$day)),
    sex       = info$sex,
    life_stage = info$life_stage,
    pets      = c(none = 'None', Cat = 'Cat', Dogs = 'Dogs')[info$pet_farm_animal],
    residents = as.numeric(info$number_residents_human) )

  # Greengenes 13_8: "k__Bacteria", ..., "g__", "s__"; a species is named
  # with its genus, and only where the genus is known.
  tax <- as.data.frame(biom$taxonomy)
  rownames(tax) <- tax$.otu
  tax <- tax[rownames(counts), -1]
  tax[] <- lapply(tax, as.character)
  ranks <- c('Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', 'Species')
  lin   <- aquatic_lineage(tax, ranks)
  lin$Species <- ifelse(is.na(lin$Genus) | is.na(lin$Species), NA, paste(lin$Genus, lin$Species))

  save_project(
    key      = 'home-microbiome',
    folder   = 'Engineered/Built_Environment',
    counts   = counts,
    metadata = md,
    taxonomy = lin,
    id       = 'The Home Microbiome Project: people, pets and the surfaces of their homes',
    comment  = describe(
      about = c(
        'Bacterial 16S rRNA gene (V4) amplicons of seven families in the United States, their',
        'dogs and cats, and their homes, sampled daily for about six weeks in 2012: the hands,',
        'feet and noses of the people (`source` Person), the paws, noses and fur of the pets (Dog,',
        'Cat), and floors, door knobs, light switches and counters of each home (House; `surface`',
        'says which). Three of the families moved house during the study (`moved`, `move_time`:',
        'Before, After), so `house` has ten levels for seven `family` levels. `subject` names',
        'each person, pet or home, `day` counts the days of sampling. These are Qiita\'s',
        'closed-reference 97% OTUs (Greengenes 13_8); the 24 samples with under 1,000 reads are',
        'left out, and to keep the file small so are the OTUs with fewer than 10,000 reads in',
        'all (10% of the reads).'),
      publication = c(
        'Lax S, Smith DP, Hampton-Marcell J, Owens SM, Handley KM, Scott NM, Gibbons SM, Larsen P,',
        'Shogan BD, Weiss S, Metcalf JL, Ursell LK, Vázquez-Baeza Y, Van Treuren W, Hasan NA,',
        'Gibson MK, Colwell R, Dantas G, Knight R, Gilbert JA (2014). Longitudinal analysis of',
        'microbial interaction between humans and the indoor environment. *Science* 345(6200),',
        '1048-1052.', doi('10.1126/science.1254529')),
      data = c(
        'the OTU table (artifact 2122) and sample information of',
        '[Qiita study 2192](https://qiita.ucsd.edu/public/?study_id=2192), under the',
        '[BSD 3-Clause licence](https://qiita.ucsd.edu/static/doc/html/faq.html) of Qiita\'s data.'),
      reads = 'EBI ENA [PRJEB6292](https://www.ebi.ac.uk/ena/browser/view/PRJEB6292).' ))
})
