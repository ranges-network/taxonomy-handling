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

## ---------------------------------- ##
# Load Needed Data ----
## ---------------------------------- ##

# Get the taxonomic information from Ranges' baseline (v1.0) data
tax <- read.csv(file.path("data", "ranges_taxonomy-only.csv"))

# Check structure
dplyr::glimpse(tax)

# Get the most recent MDD synonym file version
(mdd_recent <- sort(dir(path = file.path("data"), pattern = "mdd_v\\d\\.\\d_synonyms.csv")))
mdd <- read.csv(file.path("data", mdd_recent))
rm(list = "mdd_recent"); gc()

# Check structure
dplyr::glimpse(mdd)

## ---------------------------------- ##
# TBD ----
## ---------------------------------- ##




# Useful MDD columns
# typeLocalityLatitude
# typeLocalityLongitude

# End ----
