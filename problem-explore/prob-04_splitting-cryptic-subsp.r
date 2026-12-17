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

# Identify the current name of the taxon that lost one or more subspecies to a split
## Can be an order, family, genus, or species ("Genus epithet")
focal_tax <- "Urocitellus mollis"

## ---------------------------------- ##
# Find Focal Species ----
## ---------------------------------- ##

# Get the most recent MDD synonym file version
(mdd_recent <- max(dir(path = file.path("data"), pattern = "mdd_v\\d\\.\\d_synonyms.csv")))
mdd <- read.csv(file.path("data", mdd_recent), na.strings = "")
rm(list = "mdd_recent"); gc()

# Check structure
dplyr::glimpse(mdd)

# Find the current species in the focal taxon
(focal_spp <- find_focal(authority = mdd, taxon = focal_tax))

## ---------------------------------- ##
# Find Candidate Species ----
## ---------------------------------- ##

# Get each old subspecies name with the species-level name that it was in
mdd_subsp <- mdd %>% 
  dplyr::filter(stringr::str_count(string = originalName, pattern = " ") == 2) %>% 
  dplyr::mutate(parentName = stringr::word(string = originalName, start = 1, end = 2),
    candidateName = paste(genus, specificEpithet)) %>% 
  dplyr::distinct(parentName, candidateName)

# Find the current species of each of those species-level names
parent_key <- find_current_name(authority = mdd, names = mdd_subsp$parentName)

# Check structure
dplyr::glimpse(parent_key)

# Find the species that MDD split out of a focal species
## These have an old name that is a subspecies of a focal species
split_key <- mdd_subsp %>% 
  dplyr::left_join(y = parent_key, by = c("parentName" = "name")) %>% 
  dplyr::filter(currentName %in% focal_spp$currentName & candidateName != currentName) %>% 
  dplyr::distinct(currentName, candidateName)

# Check structure
dplyr::glimpse(split_key)

# Message if there is no split to handle
if(nrow(split_key) == 0) 
  message("MDD has no species that was split out of '", focal_tax, "'")

# Each occurrence of a focal species must go to that species or to one of its split species
candidate_key <- split_key %>% 
  dplyr::distinct(currentName) %>% 
  dplyr::mutate(candidateName = currentName) %>% 
  dplyr::bind_rows(split_key) %>% 
  dplyr::arrange(currentName)

# What candidates were found?
candidate_key

## ---------------------------------- ##
# Find Taxon in Ranges Database ----
## ---------------------------------- ##

# Get the taxonomic information from Ranges' data
tax <- read.csv(file.path("data", "ranges_taxonomy-only.csv"), na.strings = "")

# Check structure
dplyr::glimpse(tax)

# Find the current species of each Ranges species-level name
name_key <- find_current_name(authority = mdd, names = paste(tax$genus, tax$specificEpithet))

# Check structure
dplyr::glimpse(name_key)

# Identify the rows where the name cannot show the correct candidate
## A row with a subspecies is trackable (see problem #3)
tax_sub <- tax %>% 
  dplyr::mutate(binomialName = paste(genus, specificEpithet)) %>% 
  dplyr::left_join(y = name_key, by = c("binomialName" = "name")) %>% 
  dplyr::filter(currentName %in% candidate_key$currentName & is.na(subSpecificEpithet)) %>% 
  dplyr::select(dplyr::all_of(names(tax)), currentName)

# Message if there is nothing to change or diagnose
if(nrow(tax_sub) == 0) 
  message("No Ranges taxon uses '", focal_tax, "' or one of its synonyms without a subspecies")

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
## The spatial reference for this step is not (yet) decided.
## Add code here that assigns each row of 'occ_v02' to one of its candidates in 'candidate_key' (match on 'currentName')

# End ----
