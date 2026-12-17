#' @title Find the Current Species for Old Names
#'
#' @description Finds the species that a taxonomic authority currently recognizes for each provided name. A current species name gives that species. A different name gives the species that has the name as a synonym. A name is ambiguous if it is a synonym of more than one current species.
#'
#' @param authority (data.frame) Taxonomic authority with aliases/synonyms. Must be data.frame-like (i.e., can be a tibble), and have the following columns: "genus", "specificEpithet", "originalName".
#' @param names (character) Names to find. Name components (genus, specific epithet, and optional subspecific epithet) must be separated by a space.
#'
#' @importFrom magrittr %>%
#'
#' @return (data.frame) One row for each unique name. "currentName" is the current species (`NA` if the name is unknown or ambiguous). "candidateCount" is the number of current species that use the name. "candidateNames" has those species with "; " between them.
#'
find_current_name <- function(authority = NULL, names = NULL){

  # Errors for 'authority'
  if(is.data.frame(authority) != TRUE ||
    all(c("genus", "specificEpithet", "originalName") %in% names(authority)) != TRUE)
    stop("'authority' must be data.frame-like and include 'genus', 'specificEpithet', and 'originalName' columns")

  # Errors for 'names'
  if(is.character(names) != TRUE)
    stop("'names' must be a character vector")

  # Get each pair of an old name and its current species
  syn_key <- authority %>%
    dplyr::mutate(currentName = paste(genus, specificEpithet)) %>%
    dplyr::distinct(name = originalName, currentName)

  # A current species name always gives that species
  name_key <- syn_key %>%
    dplyr::filter(!name %in% syn_key$currentName) %>%
    dplyr::bind_rows(dplyr::distinct(syn_key, name = currentName, currentName)) %>%
    dplyr::filter(name %in% names) %>%
    dplyr::group_by(name) %>%
    dplyr::summarize(candidateCount = dplyr::n(),
      candidateNames = paste(currentName, collapse = "; "),
      .groups = "drop") %>%
    dplyr::mutate(currentName = ifelse(candidateCount == 1, yes = candidateNames, no = NA),
      .after = name)

  # Add the names that the authority does not have
  name_df <- data.frame(name = unique(names)) %>%
    dplyr::left_join(y = name_key, by = "name") %>%
    dplyr::mutate(candidateCount = dplyr::coalesce(candidateCount, 0L))

  # Return it
  return(name_df) }

# End ----
