## -------------------------------------------------- ##
# Taxonomy Problem #1: Name Changes
## -------------------------------------------------- ##
# PURPOSE
## Explore solutions to a particular taxonomic name change
## This category is a simple, 1:1 change, _not_ a lump or split

# Load libraries
# install.packages("tidyverse")
librarian::shelf(tidyverse, supportR)

# Get set up
source(file = file.path("-setup.r"))

# Clear environment
rm(list = ls()); gc()

# Load custom functions
purrr::walk(.x = dir(file.path("tools"), pattern = "*.r"),
  .f = ~ source(file.path("tools", .x)))

# Identify the current (correct) name for the taxon of interest
focal_tax <- "Poliocitellus franklinii"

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
  dplyr::group_by(scientificName, occurrenceIdentifiers) %>%
  dplyr::summarize(
    oldOccurrenceCount = stringr::str_count(string = occurrenceIdentifiers, pattern = " ;; ") + 1,
    .groups = "drop") %>% 
  dplyr::mutate(status = ifelse(scientificName == focal_tax,
    yes = "unchanged", paste0("changed to '", focal_tax, "'"))) %>% 
  dplyr::mutate(newOccurrenceCount = ifelse(scientificName == focal_tax, 
    yes = sum(oldOccurrenceCount, na.rm = TRUE), 
    no = 0)) %>% 
  dplyr::relocate(status, dplyr::ends_with("OccurrenceCount"), 
    .after = scientificName)

# Check structure
dplyr::glimpse(tax_qc)

# Get some key metrics
(ct_focal <- dplyr::filter(tax_qc, scientificName == focal_tax)$oldOccurrenceCount)
(ct_change <- sum(dplyr::filter(tax_qc, scientificName != focal_tax)$oldOccurrenceCount, na.rm = TRUE))
(ct_perc <- round(x = (ct_change / max(tax_qc$newOccurrenceCount)) * 100))

# Message how many occurrences are affected
message(ct_change, " occurrences changed to ", focal_tax,
  " (originally at ", ct_focal, " records). This is a ", 
  ifelse(ct_perc > 0, yes = "+", no = "-"), ct_perc, "% change." )

# Assemble diagnostic file name
(diag_filename <- paste0("type-1-name-change-effects_", gsub(" ", "-", tolower(focal_tax)), ".csv"))

# Export it as a diagnostic
write.csv(x = tax_qc, row.names = FALSE, na = '',
  file = file.path("data", "diagnostic", diag_filename))
  
## ---------------------------------- ##
# Make Change ----
## ---------------------------------- ##

# Split off the rows that are unaffected
tax_nochange <- dplyr::filter(tax, !scientificName %in% c(focal_tax, focal_syns))

# If that doesn't accidentally lose rows...
if(nrow(tax) == nrow(tax_sub) + nrow(tax_nochange)) {

  # Update the scientific name(s) accordingly
  tax_v02 <- tax_sub %>% 
    dplyr::mutate(
      scientificName = ifelse(scientificName %in% focal_syns,
        yes = focal_tax, no = scientificName),
      nameAuthority = ifelse(scientificName %in% focal_syns,
        yes = focal_auth, no = nameAuthority)) %>% 
    dplyr::group_by(order, family, genus, specificEpithet, scientificName, nameAuthority) %>% 
    dplyr::summarize(occurrenceIdentifiers = paste(occurrenceIdentifiers, collapse = " ;; "),
      .groups = "drop")

  # If it does lose rows, error out
  } else { stop("Unexpected rows lost! Check filter code") }

## ---------------------------------- ##
# Recombine with Unaffected Taxa ----
## ---------------------------------- ##

# Recombine
tax_revized <- dplyr::bind_rows(tax_nochange, tax_v02)

# Check that worked
## Actual name is still there
focal_tax %in% tax_revized$scientificName
## No alias is still included
all(!focal_syns %in% tax_revized$scientificName)

# Make sure we didn't gain/lose any columns
supportR::diff_check(old = names(tax), new = names(tax_revized))

# Check structure
dplyr::glimpse(tax_revized)

# Export it locally
write.csv(tax_revized, row.names = FALSE, na = "",
  file.path("data", "revision-quarantine", paste0("Ranges_Baseline_Traits_Jan-Feb2024", "_updated-on-", Sys.Date(), ".csv")))

# End ----
