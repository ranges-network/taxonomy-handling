#' @title Find Synonyms for Focal Taxon
#' 
#' @description When provided an a taxaonomic authority's synonym dataframe and a single focal species (genus and specific epithet), returns a vector of recognized "aliases" (a.k.a. "synonyms") for the focal species. This function was built with the Mammal Diversity Database structure in mind but any authority dataframe (with the needed columns) should still work.
#' 
#' @param authority (data.frame) Taxonomic authority with aliases/synonyms. Must be data.frame-like (i.e., can be a tibble), and have the following columns: "scientificName", "normalized_original_combination", "validity". 
#' @param sp (character) Single species for which to find synonyms. Scientific name components (genus and specific epithet) must be separated by a space.
#' 
#' @importFrom magrittr %>%
#' 
#' @return (character) Vector of MDD-recognized aliases/synonyms for the provided taxon
#' 
find_alias <- function(authority = NULL, sp = NULL){

  # Errors for 'authority'
  if(is.null(authority) || "data.frame" %in% class(authority) != TRUE ||
    all(c("scientificName", "normalized_original_combination", "validity") %in% names(authority)) != TRUE)
    stop("'authority' must be data.frame-like and include 'scientificName', 'normalized_original_combination', and 'validity' columns")

  # Errors for 'sp'
  if(is.null(sp) || is.character(sp) != TRUE || length(sp) > 1 || 
      stringr::str_count(string = sp, pattern = " ") != 1)
    stop("'sp' must be a single species name with genus and specific epithet separated by a space")

  # Pare down to just the bits of interest
  syn_sub <- authority %>% 
    dplyr::filter(scientificName == sp) %>%
    dplyr::filter(scientificName != normalized_original_combination) %>% 
    dplyr::select(scientificName, normalized_original_combination, validity)

  # Grab out the 'bad' names
  syn_vec <- syn_sub$normalized_original_combination

  # Warn if there's nothing
  if(length(syn_vec) == 0){ warning("No aliases discovered.") }
  
  # Return the vector either way though
  return(syn_vec) }

# End ----
