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
    publication = c(
      'The Human Microbiome Project Consortium (2012). Structure, function and diversity of',
      'the healthy human microbiome. *Nature* 486, 207-214.', doi('10.1038/nature11234')),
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
  write_project('gems', gems, 'Human/Gut')
})
