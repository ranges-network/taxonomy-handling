## -------------------------------------------------- ##
# Taxonomy Problem #2: Lumping
## -------------------------------------------------- ##
# PURPOSE
## Explore solutions to lumping of taxonomic groups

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
focal_tax <- "Otospermophilus beecheyi"

# Identify the version of the Ranges data that uses the old name(s)
ranges_ver <- "1.0"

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
# Find Taxon in Ranges Database ----
## ---------------------------------- ##

# Get the taxonomic information from Ranges' data
tax <- read.csv(file.path("data", "ranges_taxonomy-only.csv"), na.strings = "")

# Check structure
dplyr::glimpse(tax)

# Assemble the names to compare with the MDD names
tax_names <- tax %>% 
  dplyr::mutate(rowID = dplyr::row_number(),
    binomialName = paste(genus, specificEpithet),
    fullName = ifelse(is.na(subSpecificEpithet),
      yes = binomialName, no = paste(binomialName, subSpecificEpithet)))

# Find the current species of each Ranges name
name_key <- find_current_name(authority = mdd, names = c(tax_names$fullName, tax_names$binomialName))

# Check structure
dplyr::glimpse(name_key)

# Attach the current species
## The full name has priority and the binomial name is used only if MDD does not have the full name
tax_match <- tax_names %>% 
  dplyr::left_join(y = dplyr::rename_with(name_key, .fn = ~ paste0("full_", .)), 
    by = c("fullName" = "full_name")) %>% 
  dplyr::left_join(y = dplyr::rename_with(name_key, .fn = ~ paste0("binomial_", .)), 
    by = c("binomialName" = "binomial_name")) %>% 
  dplyr::mutate(currentName = ifelse(full_candidateCount > 0, 
      yes = full_currentName, no = binomial_currentName),
    candidateNames = paste(full_candidateNames, binomial_candidateNames, sep = "; "))

# Check structure
dplyr::glimpse(tax_match)

# Identify the names that MDD links to a focal species but that do not have one current species in the focal taxon
## These names are ambiguous or MDD gives them to a different taxon so this script does not change them
tax_ignored <- tax_match %>% 
  dplyr::filter(!currentName %in% focal_spp$currentName) %>% 
  tidyr::separate_longer_delim(cols = candidateNames, delim = "; ") %>% 
  dplyr::filter(candidateNames %in% focal_spp$currentName)

# Message the names that were ignored
if(nrow(tax_ignored) > 0) {
  message("Names ignored because they are ambiguous or MDD gives them to a different taxon: ", 
  paste(unique(tax_ignored$fullName), collapse = "; ")) }

# Keep the rows that are a focal species
tax_sub <- dplyr::filter(tax_match, currentName %in% focal_spp$currentName)

# Check structure
dplyr::glimpse(tax_sub)

# Check key columns
dplyr::distinct(tax_sub, genus, specificEpithet, subSpecificEpithet)

# Get the Ranges authority of each focal species (if exactly one exists)
ranges_auth <- tax_sub %>% 
  dplyr::filter(fullName == currentName & !is.na(nameAuthority)) %>% 
  dplyr::group_by(currentName) %>% 
  dplyr::filter(dplyr::n() == 1) %>% 
  dplyr::ungroup() %>% 
  dplyr::select(currentName, rangesAuthority = nameAuthority)

# Check structure
dplyr::glimpse(ranges_auth)

# Identify the subspecies that MDD recognizes
mdd_subsp <- with(dplyr::filter(mdd, !is.na(subSpecificEpithet)),
  unique(paste(genus, specificEpithet, subSpecificEpithet)))

## ---------------------------------- ##
# Make Change ----
## ---------------------------------- ##

# Update the taxonomy of each row (one row out for each row in)
tax_new <- tax_sub %>% 
  dplyr::left_join(y = dplyr::rename_with(focal_spp, .fn = ~ paste0("mdd_", .)), 
    by = c("currentName" = "mdd_currentName")) %>% 
  dplyr::left_join(y = ranges_auth, by = "currentName") %>% 
  dplyr::mutate(
    subSpecificEpithet = dplyr::case_when(
      ## A subspecies stays only if MDD recognizes it in the current species
      !is.na(subSpecificEpithet) & paste(currentName, subSpecificEpithet) %in% mdd_subsp ~ subSpecificEpithet,
      ## An old species becomes a subspecies if MDD recognizes that subspecies
      is.na(subSpecificEpithet) & specificEpithet != mdd_specificEpithet & 
        paste(currentName, specificEpithet) %in% mdd_subsp ~ specificEpithet,
      TRUE ~ NA),
    ## A subspecies keeps its own authority (a species gets the Ranges format if possible)
    nameAuthority = ifelse(is.na(subSpecificEpithet) & fullName != currentName,
      yes = dplyr::coalesce(rangesAuthority, mdd_nameAuthority), no = nameAuthority),
    order = mdd_order, 
    family = mdd_family,
    genus = mdd_genus,
    specificEpithet = mdd_specificEpithet)

# Message if there is nothing to change or diagnose
if(nrow(tax_sub) == 0) 
  message("No Ranges taxon uses '", focal_tax, "' or one of its synonyms")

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
(ct_change <- sum(dplyr::filter(tax_qc, !is.na(oldGenus) | !is.na(oldSpecificEpithet))$occurrenceCount, na.rm = TRUE))
(ct_perc <- round(x = (ct_change / ct_total) * 100))

# Message how many occurrences are affected
message(ct_change, " of the ", ct_total, " occurrences of ", focal_tax,
  " (", ct_perc, "%) used a different species name in v", ranges_ver, ".")

# Assemble diagnostic file name
(diag_filename <- paste0("type-2-lumping-effects_", gsub(" ", "-", tolower(focal_tax)), ".csv"))

# Export it as a diagnostic
write.csv(x = tax_qc, row.names = FALSE, na = '',
  file = file.path("data", "diagnostic", diag_filename))

## ---------------------------------- ##
# Recombine with Unaffected Taxa ----
## ---------------------------------- ##

# Split off the rows that are unaffected
tax_nochange <- tax_names %>% 
  dplyr::filter(!rowID %in% tax_sub$rowID) %>% 
  dplyr::select(dplyr::all_of(names(tax)))

# Error out if that accidentally loses rows
if(nrow(tax) != nrow(tax_sub) + nrow(tax_nochange)) stop("Unexpected rows lost! Check filter code")

# Collapse the rows that are now the same taxon
tax_v02 <- tax_new %>% 
  dplyr::select(dplyr::all_of(names(tax))) %>% 
  dplyr::group_by(dplyr::across(dplyr::all_of(setdiff(x = names(tax), y = "occurrenceIdentifiers")))) %>% 
  dplyr::summarize(occurrenceIdentifiers = paste(occurrenceIdentifiers, collapse = " ;; "),
    .groups = "drop")

# Recombine
tax_revized <- dplyr::bind_rows(tax_nochange, tax_v02)

# Check structure
dplyr::glimpse(tax_revized)

# Make sure we didn't gain/lose any columns
supportR::diff_check(old = names(tax), new = names(tax_revized))

# Error out if the number of occurrences is different
if(sum(stringr::str_count(string = tax$occurrenceIdentifiers, pattern = " ;; ")) + nrow(tax) !=
  sum(stringr::str_count(string = tax_revized$occurrenceIdentifiers, pattern = " ;; ")) + nrow(tax_revized)){
    stop("Unexpected occurrences gained or lost!")  
  
  # Otherwise: export!
} else {
  write.csv(tax_revized, row.names = FALSE, na = "",
    file.path("data", "revision-quarantine", paste0("Ranges_Baseline_Traits_Jan-Feb2024", "_updated-on-", Sys.Date(), ".csv")))

}

# End ----
