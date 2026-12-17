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

# Identify the version of the Ranges data that uses the old name(s)
ranges_ver <- "1.0"

## ---------------------------------- ##
# Find Aliases ----
## ---------------------------------- ##

# Get the most recent MDD synonym file version
(mdd_recent <- max(dir(path = file.path("data"), pattern = "mdd_v\\d\\.\\d_synonyms.csv")))
mdd <- read.csv(file.path("data", mdd_recent), na.strings = "")
rm(list = "mdd_recent"); gc()

# Check structure
dplyr::glimpse(mdd)

# Find the syonyms/aliases of the provided taxon
focal_syns <- find_alias(authority = mdd, sp = focal_tax)

# What synonyms were found?
focal_syns

# Identify the synonyms that MDD also uses for a different taxon
(shared_syns <- unique(dplyr::filter(mdd, originalName %in% focal_syns &
  paste(genus, specificEpithet) != focal_tax)$originalName))

# Those names need a lump/split solution so remove them here
if(length(shared_syns) > 0) {
  warning("Synonyms shared with a different taxon were ignored: ", paste(shared_syns, collapse = "; "))
  focal_syns <- setdiff(x = focal_syns, y = shared_syns) }

# Get the MDD information for the current name of the focal taxon
focal_mdd <- mdd %>% 
  dplyr::filter(paste(genus, specificEpithet) == focal_tax & originalNameValidity == "species")

# This must be exactly one row
if(nrow(focal_mdd) != 1) stop("'", focal_tax, "' is not a current species name in MDD")

## ---------------------------------- ##
# Find Taxon in Ranges Database ----
## ---------------------------------- ##

# Get the taxonomic information from Ranges' data
tax <- read.csv(file.path("data", "ranges_taxonomy-only.csv"), na.strings = "")

# Check structure
dplyr::glimpse(tax)

# Identify matches to any synyonyms of the focal taxon
tax_sub <- tax %>% 
  dplyr::filter(paste(genus, specificEpithet) %in% c(focal_tax, focal_syns))

# Error out if there is nothing to change or diagnose
if(nrow(tax_sub) == 0) stop("No Ranges taxon uses '", focal_tax, "' or one of its synonyms")

# Check structure
dplyr::glimpse(tax_sub)

# Check key columns
dplyr::distinct(tax_sub, genus, specificEpithet, subSpecificEpithet)

# Get the authority of the focal taxon (in the Ranges format if possible)
focal_auth <- dplyr::filter(tax_sub, paste(genus, specificEpithet) == focal_tax &
  is.na(subSpecificEpithet) & !is.na(nameAuthority))$nameAuthority
if(length(focal_auth) != 1) { focal_auth <- focal_mdd$nameAuthority }
focal_auth

## ---------------------------------- ##
# Make Change ----
## ---------------------------------- ##

# Update the taxonomy of each row (one row out for each row in)
tax_new <- tax_sub %>% 
  dplyr::mutate(
    order = focal_mdd$order, 
    family = focal_mdd$family,
    ## A subspecies keeps its own authority
    nameAuthority = ifelse(is.na(subSpecificEpithet) & paste(genus, specificEpithet) != focal_tax,
      yes = focal_auth, no = nameAuthority),
    genus = focal_mdd$genus,
    specificEpithet = focal_mdd$specificEpithet)

# Check structure
dplyr::glimpse(tax_new)

## ---------------------------------- ##
# Diagnose Severity of Change ----
## ---------------------------------- ##

# Compare the old and new taxonomy (one row per old taxon)
tax_qc <- diagnose_change(old = tax_sub, new = tax_new, version = ranges_ver)

# Check structure
dplyr::glimpse(tax_qc)

# Get some key metrics
(ct_total <- sum(tax_qc$occurrenceCount, na.rm = TRUE))
(ct_change <- sum(dplyr::filter(tax_qc, paste(oldGenus, oldSpecificEpithet) != focal_tax)$occurrenceCount, na.rm = TRUE))
(ct_perc <- round(x = (ct_change / ct_total) * 100))

# Message how many occurrences are affected
message(ct_change, " of the ", ct_total, " occurrences of ", focal_tax,
  " (", ct_perc, "%) used a different name in v", ranges_ver, ".")

# Assemble diagnostic file name
(diag_filename <- paste0("type-1-name-change-effects_", gsub(" ", "-", tolower(focal_tax)), ".csv"))

# Export it as a diagnostic
write.csv(x = tax_qc, row.names = FALSE, na = '',
  file = file.path("data", "diagnostic", diag_filename))

## ---------------------------------- ##
# Recombine with Unaffected Taxa ----
## ---------------------------------- ##

# Split off the rows that are unaffected
tax_nochange <- dplyr::filter(tax, !paste(genus, specificEpithet) %in% c(focal_tax, focal_syns))

# Error out if that accidentally loses rows
if(nrow(tax) != nrow(tax_sub) + nrow(tax_nochange)) stop("Unexpected rows lost! Check filter code")

# Collapse the rows that are now the same taxon
tax_v02 <- tax_new %>% 
  dplyr::group_by(dplyr::across(dplyr::all_of(setdiff(x = names(tax_new), y = "occurrenceIdentifiers")))) %>% 
  dplyr::summarize(occurrenceIdentifiers = paste(occurrenceIdentifiers, collapse = " ;; "),
    .groups = "drop")

# Recombine
tax_revized <- dplyr::bind_rows(tax_nochange, tax_v02)

# Check that worked
## Actual name is still there
focal_tax %in% paste(tax_revized$genus, tax_revized$specificEpithet)
## No alias is still included
all(!paste(tax_revized$genus, tax_revized$specificEpithet) %in% focal_syns)

# Make sure we didn't gain/lose any columns
supportR::diff_check(old = names(tax), new = names(tax_revized))

# Check structure
dplyr::glimpse(tax_revized)

# Export it locally
write.csv(tax_revized, row.names = FALSE, na = "",
  file.path("data", "revision-quarantine", paste0("Ranges_Baseline_Traits_Jan-Feb2024", "_updated-on-", Sys.Date(), ".csv")))

# End ----
