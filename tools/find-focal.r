#' @title Find the Current Species in a Focal Taxon
#'
#' @description Finds the species that a taxonomic authority currently recognizes in a focal taxon. The focal taxon can be an order, a family, a genus, or a species. A species is a genus and a specific epithet with a space between them.
#'
#' @param authority (data.frame) Taxonomic authority with aliases/synonyms. Must be data.frame-like (i.e., can be a tibble), and have the following columns: "order", "family", "genus", "specificEpithet", "nameAuthority", "originalNameValidity".
#' @param taxon (character) Current name of the single focal taxon.
#'
#' @importFrom magrittr %>%
#'
#' @return (data.frame) One row for each current species in the focal taxon. The "currentName" column has the genus and the specific epithet.
#'
find_focal <- function(authority = NULL, taxon = NULL){

  # Errors for 'authority'
  if(is.data.frame(authority) != TRUE ||
    all(c("order", "family", "genus", "specificEpithet", "nameAuthority", "originalNameValidity") %in% names(authority)) != TRUE)
    stop("'authority' must be data.frame-like and include 'order', 'family', 'genus', 'specificEpithet', 'nameAuthority', and 'originalNameValidity' columns")

  # Errors for 'taxon'
  if(is.null(taxon) || is.character(taxon) != TRUE || length(taxon) != 1 ||
      stringr::str_count(string = taxon, pattern = " ") > 1)
    stop("'taxon' must be a single order, family, genus, or species")

  # Get the current species of the authority
  spp <- authority %>%
    dplyr::filter(originalNameValidity == "species") %>%
    dplyr::mutate(currentName = paste(genus, specificEpithet)) %>%
    dplyr::select(currentName, order, family, genus, specificEpithet, nameAuthority)

  # Keep the species in the focal taxon
  focal <- dplyr::filter(spp, order == taxon | family == taxon | genus == taxon | currentName == taxon)

  # Error if the authority does not recognize the focal taxon
  if(nrow(focal) == 0)
    stop("'", taxon, "' is not a current order, family, genus, or species of the authority")

  # Return the species
  return(focal) }

# End ----
