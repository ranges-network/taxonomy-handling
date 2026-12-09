## -------------------------------------------------- ##
# Taxonomy Problem #2: Lumping
## -------------------------------------------------- ##
# PURPOSE
## Explore solutions to lumping of taxonomic groups

# Load libraries
# install.packages("tidyverse")
librarian::shelf(tidyverse)

# Get set up
source(file = file.path("-setup.r"))

# Clear environment
rm(list = ls()); gc()

# Load custom functions
purrr::walk(.x = dir(file.path("tools"), pattern = "*.r"),
  .f = ~ source(file.path("tools", .x)))

# Identify the current (correct) name for the taxon of interest
focal_tax <- "Otospermophilus beecheyi"

## ---------------------------------- ##
# Find Aliases ----
## ---------------------------------- ##

# Get the most recent MDD synonym file version
(mdd_recent <- sort(dir(path = file.path("data"), pattern = "mdd_v\\d\\.\\d_synonyms.csv")))
mdd <- read.csv(file.path("data", mdd_recent))
rm(list = "mdd_recent"); gc()

# Check structure
dplyr::glimpse(mdd)

# Find the syonyms/aliases of the provided taxon
focal_syns <- find_alias(authority = mdd, sp = focal_tax)

# What synonyms were found?
focal_syns

## ---------------------------------- ##
# Find Taxon in Ranges Database ----
## ---------------------------------- ##

# Get the taxonomic information from Ranges' baseline (v1.0) data
tax <- read.csv(file.path("data", "ranges_taxonomy-only.csv"))

# Check structure
dplyr::glimpse(tax)

# Identify matches to any synyonyms of the focal taxon
tax_sub <- tax %>% 
  dplyr::filter(scientificName %in% c(focal_tax, focal_syns))

# Check structure
dplyr::glimpse(tax_sub)

# Check key columns
unique(tax_sub$scientificName)

# Get the authority of the focal taxon
(focal_auth <- dplyr::filter(tax_sub, scientificName == focal_tax)$nameAuthority)

## ---------------------------------- ##
# Diagnose Severity of Change ----
## ---------------------------------- ##

# Quantify the number of occurrences that use a synonym
tax_qc <- tax_sub %>% 
  dplyr::group_by(scientificName, binomialName, occurrenceIdentifiers) %>%
  dplyr::summarize(
    oldOccurrenceCount = stringr::str_count(string = occurrenceIdentifiers, pattern = " ;; ") + 1,
    .groups = "drop") %>% 
  dplyr::mutate(newName = gsub(pattern = paste(focal_syns, collapse="|"), replacement = focal_tax, x = binomialName)) %>% 
  dplyr::group_by(newName) %>% 
  dplyr::mutate(newOccurrenceCount = sum(oldOccurrenceCount, na.rm = TRUE)) %>% 
  dplyr::ungroup()

# !!! UNDER CONSTRUCTION !!!

# Check structure
dplyr::glimpse(tax_qc)


# End ----
