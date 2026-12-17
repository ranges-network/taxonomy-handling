#' @title Summarize the Effect of a Taxonomic Change
#'
#' @description Compares the taxonomy before a change with the taxonomy after the change. Returns one row for each old taxon. Each row has the new taxonomy, the old taxonomy, the change status, and the number of occurrences.
#'
#' @param old (data.frame) Taxonomy _before_ the change. Must have the columns in `levels` and an "occurrenceIdentifiers" column.
#' @param new (data.frame) Taxonomy _after_ the change. Must have the columns in `levels`. Row N of `new` must be the same taxon as row N of `old`.
#' @param version (character) Version of the Ranges data that uses the old taxonomy (e.g., "1.0").
#' @param levels (character) Names of the taxonomy columns to compare.
#'
#' @importFrom magrittr %>%
#'
#' @return (data.frame) One row for each row of `old`. The "old" columns have the prefix "old" (e.g., "oldGenus"). An "old" value is `NA` if it is the same as the new value. "changeStatus" is `NA` if the row has no change.
#'
diagnose_change <- function(old = NULL, new = NULL, version = NULL,
  levels = c("order", "family", "genus", "specificEpithet", "subSpecificEpithet", "nameAuthority")){

  # Errors for 'old' and 'new'
  if("data.frame" %in% class(old) != TRUE || "data.frame" %in% class(new) != TRUE || nrow(old) != nrow(new) ||
    all(c(levels, "occurrenceIdentifiers") %in% names(old)) != TRUE || all(levels %in% names(new)) != TRUE)
    stop("'old' and 'new' must be data.frame-like, have the same number of rows, and include the 'levels' columns. 'old' must also include 'occurrenceIdentifiers'")

  # Errors for 'version'
  if(is.null(version) || length(version) != 1 || is.na(version))
    stop("'version' must be a single version number")

  # Empty cells and missing cells are the same for this comparison
  old_lvls <- dplyr::mutate(old[levels], dplyr::across(.cols = dplyr::everything(),
    .fns = ~ ifelse(is.na(.) | nchar(.) == 0, yes = NA, no = as.character(.))))
  new_lvls <- dplyr::mutate(new[levels], dplyr::across(.cols = dplyr::everything(),
    .fns = ~ ifelse(is.na(.) | nchar(.) == 0, yes = NA, no = as.character(.))))

  # Identify the rows where one or more levels are different
  is_diff <- rowSums(is.na(old_lvls) != is.na(new_lvls) | (!is.na(old_lvls) & !is.na(new_lvls) & old_lvls != new_lvls)) > 0

  # Keep an old value only if it is different from the new value
  old_lvls[!is.na(old_lvls) & !is.na(new_lvls) & old_lvls == new_lvls] <- NA

  # Give the old columns their prefix (e.g., "genus" becomes "oldGenus")
  old_names <- paste0("old", toupper(substr(levels, start = 1, stop = 1)), substr(levels, start = 2, stop = nchar(levels)))
  names(old_lvls) <- old_names

  # Assemble the diagnostic (each old column is immediately after its new column)
  diag_df <- dplyr::bind_cols(new_lvls, old_lvls) %>%
    dplyr::select(dplyr::all_of(c(rbind(levels, old_names)))) %>%
    dplyr::mutate(changeStatus = ifelse(is_diff, yes = paste0("changed from v", version), no = NA),
      occurrenceCount = stringr::str_count(string = old$occurrenceIdentifiers, pattern = " ;; ") + 1)

  # Return it
  return(diag_df) }

# End ----
