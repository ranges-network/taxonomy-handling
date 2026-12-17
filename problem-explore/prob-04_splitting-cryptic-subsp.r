## -------------------------------------------------- ##
# Taxonomy Problem #4: Splitting into (Untrackable) Subspecies
## -------------------------------------------------- ##
# PURPOSE
## Explore solutions to splits where subspecies identification requires resources beyond taxonomic matching
## Common example: compare occurrence location to updated range maps (from MDD)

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

# Identify the current name of the species that lost one or more subspecies to a split
focal_tax <- "Urocitellus mollis"

## ---------------------------------- ##
# Load Needed Data ----
## ---------------------------------- ##

# Get the taxonomic information from Ranges' baseline (v1.0) data
tax <- read.csv(file.path("data", "ranges_taxonomy-only.csv"), na.strings = "")

# Check structure
dplyr::glimpse(tax)

# Get the most recent MDD synonym file version
(mdd_recent <- max(dir(path = file.path("data"), pattern = "mdd_v\\d\\.\\d_synonyms.csv")))
mdd <- read.csv(file.path("data", mdd_recent), na.strings = "")
rm(list = "mdd_recent"); gc()

# Check structure
dplyr::glimpse(mdd)

## ---------------------------------- ##
# Find Candidate Species ----
## ---------------------------------- ##

# Find the syonyms/aliases of the provided taxon
focal_syns <- find_alias(authority = mdd, sp = focal_tax)

# What synonyms were found?
focal_syns

# Get the species-level names of the focal taxon (current name and old names)
(focal_names <- c(focal_tax, focal_syns[stringr::str_count(string = focal_syns, pattern = " ") == 1]))

# Find the species that MDD split out of the focal taxon
## These have an old name that is a subspecies of one of the focal names
split_tax <- mdd %>% 
  dplyr::filter(stringr::word(string = originalName, start = 1, end = 2) %in% focal_names &
    stringr::str_count(string = originalName, pattern = " ") == 2) %>% 
  dplyr::mutate(currentName = paste(genus, specificEpithet)) %>% 
  dplyr::filter(currentName != focal_tax) %>% 
  dplyr::pull(currentName) %>% 
  unique()

# What species were found?
split_tax

# Error out if there is no split to handle
if(length(split_tax) == 0) stop("MDD has no species that was split out of '", focal_tax, "'")

# Each occurrence must go to one of these candidate species
(candidate_tax <- c(focal_tax, split_tax))

## ---------------------------------- ##
# Find Taxon in Ranges Database ----
## ---------------------------------- ##

# Identify the rows where the name cannot show the correct candidate
## A row with a subspecies is trackable (see problem #3)
tax_sub <- tax %>% 
  dplyr::filter(paste(genus, specificEpithet) %in% focal_names & is.na(subSpecificEpithet))

# Error out if there is nothing to change or diagnose
if(nrow(tax_sub) == 0) stop("No Ranges taxon uses '", focal_tax, "' or one of its synonyms without a subspecies")

# Check structure
dplyr::glimpse(tax_sub)

## ---------------------------------- ##
# Get Occurrence Locations ----
## ---------------------------------- ##

# Get one row per occurrence
occ_v01 <- tax_sub %>% 
  tidyr::separate_longer_delim(cols = occurrenceIdentifiers, delim = " ;; ") %>% 
  dplyr::rename(occurrenceID = occurrenceIdentifiers)

# Check structure
dplyr::glimpse(occ_v01)

# Get the location of each occurrence from the trait data
coords <- readr::read_csv(file = file.path("data", "ranges_traits-only.csv"), show_col_types = FALSE,
  col_select = c(occurrenceID, decimalLatitude, decimalLongitude)) %>% 
  ## Some occurrence IDs are in the trait data more than one time
  dplyr::distinct()

# Error out if an occurrence ID has more than one location
if(anyDuplicated(coords$occurrenceID) > 0) stop("One or more occurrence IDs have more than one location")

# Attach the locations
occ_v02 <- dplyr::left_join(x = occ_v01, y = coords, by = "occurrenceID")

# Check structure
dplyr::glimpse(occ_v02)

# An occurrence without a location cannot be assigned
message(sum(is.na(occ_v02$decimalLatitude) | is.na(occ_v02$decimalLongitude)), " of ", 
  nrow(occ_v02), " occurrences have no location.")

## ---------------------------------- ##
# Assign Occurrences to Candidate Species ----
## ---------------------------------- ##

# !!! UNDER CONSTRUCTION !!!
## The spatial reference for this step is not decided. The options are:
### 1. MDD-harmonized range maps (assign each occurrence to the range that contains it)
### 2. MDD type localities (the 'typeLocalityLatitude' and 'typeLocalityLongitude' columns)
## Add code here that assigns each row of 'occ_v02' to one of 'candidate_tax'

# End ----
