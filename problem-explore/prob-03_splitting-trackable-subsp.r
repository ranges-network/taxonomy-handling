## -------------------------------------------------- ##
# Taxonomy Problem #3: Splitting into (Trackable) Subspecies
## -------------------------------------------------- ##
# PURPOSE
## Explore solutions to splits where the subspecies can be tracked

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

# Identify the current name of the species that was split out of a different species
focal_tax <- "Urocitellus idahoensis"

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

# Get the MDD information for the current name of the focal taxon
focal_mdd <- mdd %>% 
  dplyr::filter(paste(genus, specificEpithet) == focal_tax & originalNameValidity == "species")

# This must be exactly one row
if(nrow(focal_mdd) != 1) stop("'", focal_tax, "' is not a current species name in MDD")

# Identify the subspecies that MDD recognizes in the focal taxon
(focal_subsp <- unique(na.omit(dplyr::filter(mdd, paste(genus, specificEpithet) == focal_tax)$subSpecificEpithet)))

# Identify the names that MDD gives to a different taxon
other_names <- setdiff(x = dplyr::filter(mdd, paste(genus, specificEpithet) != focal_tax)$originalName,
  y = focal_tax)

## ---------------------------------- ##
# Find Taxon in Ranges Database ----
## ---------------------------------- ##

# Get the taxonomic information from Ranges' data
tax <- read.csv(file.path("data", "ranges_taxonomy-only.csv"), na.strings = "")

# Check structure
dplyr::glimpse(tax)

# Assemble the names to compare with the MDD names
tax_names <- tax %>% 
  dplyr::mutate(binomialName = paste(genus, specificEpithet),
    fullName = ifelse(is.na(subSpecificEpithet),
      yes = binomialName, no = paste(binomialName, subSpecificEpithet)))

# Identify matches to the focal taxon or to any of its synyonyms
tax_match <- tax_names %>% 
  dplyr::filter(binomialName %in% c(focal_tax, focal_syns) | fullName %in% focal_syns)

# Identify the matches that MDD gives to a different taxon
## These names are not trackable to the focal taxon so this script does not change them
tax_split <- dplyr::filter(tax_match, fullName %in% other_names)

# Message the names that were ignored
if(nrow(tax_split) > 0) {
  message("Names ignored because MDD gives them to a different taxon: ", 
  paste(tax_split$fullName, collapse = "; ")) }

# Remove those rows
tax_sub <- dplyr::filter(tax_match, !fullName %in% other_names)

# Error out if there is nothing to change or diagnose
if(nrow(tax_sub) == 0) stop("No Ranges taxon uses '", focal_tax, "' or one of its synonyms")

# Check structure
dplyr::glimpse(tax_sub)

# Check key columns
dplyr::distinct(tax_sub, genus, specificEpithet, subSpecificEpithet)

# Get the authority of the focal taxon (in the Ranges format if possible)
focal_auth <- dplyr::filter(tax_sub, binomialName == focal_tax &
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
    subSpecificEpithet = dplyr::case_when(
      ## A subspecies stays only if MDD recognizes it in the focal taxon
      !is.na(subSpecificEpithet) & subSpecificEpithet %in% focal_subsp ~ subSpecificEpithet,
      ## An old species becomes a subspecies if MDD recognizes that subspecies
      is.na(subSpecificEpithet) & specificEpithet != focal_mdd$specificEpithet & 
        specificEpithet %in% focal_subsp ~ specificEpithet,
      TRUE ~ NA),
    ## A subspecies keeps its own authority
    nameAuthority = ifelse(is.na(subSpecificEpithet) & fullName != focal_tax,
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
(diag_filename <- paste0("type-3-trackable-split-effects_", gsub(" ", "-", tolower(focal_tax)), ".csv"))

# Export it as a diagnostic
write.csv(x = tax_qc, row.names = FALSE, na = '',
  file = file.path("data", "diagnostic", diag_filename))

## ---------------------------------- ##
# Recombine with Unaffected Taxa ----
## ---------------------------------- ##

# Split off the rows that are unaffected
tax_nochange <- tax_names %>% 
  dplyr::filter(!fullName %in% tax_sub$fullName) %>% 
  dplyr::select(-binomialName, -fullName)

# Error out if that accidentally loses rows
if(nrow(tax) != nrow(tax_sub) + nrow(tax_nochange)) stop("Unexpected rows lost! Check filter code")

# Collapse the rows that are now the same taxon
tax_v02 <- tax_new %>% 
  dplyr::select(-binomialName, -fullName) %>% 
  dplyr::group_by(dplyr::across(dplyr::all_of(setdiff(x = names(tax), y = "occurrenceIdentifiers")))) %>% 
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
