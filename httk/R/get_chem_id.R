#' Retrieve chemical identity from HTTK package
#'
#' Given one of chem.name, chem.cas (Chemical Abstract Service Registry Number),
#' dtxsid (DSStox Substance Identifier), or cichem, this function checks if the
#' chemical is available in the chem.physical_and_invitro.data normalized
#' structure and returns matching chemical identifiers.
#'
#' @author John Wambaugh and Robert Pearce
#'
#' @concept cheminformatics
#'
#' @param chem.cas CAS registry number (character, single value)
#' @param chem.name Chemical name or synonym (character, single value)
#' @param dtxsid DSSTox Substance identifier (character, single value)
#' @param cichem Internal chemical ID code (character, single value)
#' @param chem_id Internal chemical database ID(s) (integer or numeric, single
#'  value or vector), as found in the \code{chem_id} column of
#'  \code{chem.physical_and_invitro.data$chemicals}. If \code{chem_id} is
#'  supplied, it takes precedence and is used for lookup instead of
#'  chem.cas, chem.name, dtxsid, or cichem (which are ignored). Unlike the
#'  other identifiers, \code{chem_id} is vectorized while preserving
#'  duplicates and input order (e.g. \code{chem_id = c(5, 3, 1)} or
#'  \code{chem_id = c(5, 5, 1)} both return one row per input element, in
#'  the order supplied).
#' @param internal.chem.id If TRUE, returns the internal chemical ID (chem_id) instead of other identifiers
#'
#' @return
#' A tibble with a single row containing:
#' \item{chem_id}{Internal chemical database ID}
#' \item{chem.cas}{CAS registry number}
#' \item{chem.name}{Primary compound name (from synonyms table)}
#' \item{dtxsid}{DTXSID identifier}
#' \item{cichem}{Internal chemical code}
#' \item{match_type}{Which identifier was used for lookup (cas, dtxsid, cichem, or name)}
#'
#' @details
#' The function accepts one chemical identifier.
#'
#' Priority order for matching:
#' 1. If chem_id provided: matched directly against chem_id in chemicals table
#'    (chem.cas, chem.name, dtxsid, and cichem are ignored in this case)
#' 2. If chem.cas provided: matched against CASRN in chemicals table
#' 3. If dtxsid provided: matched against DTXSID in chemicals table
#' 4. If cichem provided: matched against cichem in chemicals table
#' 5. If chem.name provided: matched via normalized synonyms table
#'
#' When looking up by chem.name, the function searches the synonyms table in
#' normalized form (lowercase, no spaces/hyphens), allowing flexible matching
#' of different name formats for the same chemical.
#'
#' An error is raised if:
#' - Multiple chemicals match the provided identifier
#' - No chemicals match any provided identifier
#'
#' @examples
#' get_chem_id(chem_id = 1, internal.chem.id = TRUE)
#' get_chem_id(chem_id = c(5, 3, 1), internal.chem.id = TRUE)
#' # Duplicates in chem_id are each resolved independently, preserving order:
#' get_chem_id(chem_id = c(5, 5, 1))
#'
#' @export get_chem_id
get_chem_id <- function(
  chem.cas = NULL,
  chem.name = NULL,
  dtxsid = NULL,
  cichem = NULL,
  chem_id = NULL,
  internal.chem.id = FALSE
) {
  ## R CMD check errors ##
  DTXSID <- NULL
  CASRN <- NULL
  .data <- NULL
  chem_id_fk <- NULL
  chem_id_col <- NULL
  synonym_formal <- NULL
  input_order <- NULL
  ## End R CMD check errors ##

  # If chem_id is supplied, it takes precedence over all other identifiers
  # and is handled as a dedicated, directly-indexed lookup against the
  # chemicals table's chem_id column. This is vectorized while preserving
  # duplicates and input order (a plain match()-based join would collapse
  # duplicate chem_ids, filling only the first occurrence and leaving
  # repeats as NA).
  if (!is.null(chem_id)) {
    chem_id <- as.integer(chem_id)
    if (any(is.na(chem_id))) {
      stop("chem_id must be coercible to integer and non-NA")
    }

    lookup_tbl <- dplyr::tibble(
      chem_id_col = chem_id,
      input_order = seq_along(chem_id)
    )

    matched <- lookup_tbl %>%
      dplyr::left_join(
        chem.physical_and_invitro.data$chemicals,
        by = c("chem_id_col" = "chem_id")
      ) %>%
      dplyr::arrange(input_order)

    if (any(is.na(matched$DTXSID) & is.na(matched$CASRN))) {
      stop("No chemical matched for one or more supplied chem_id values")
    }

    if (internal.chem.id) {
      return(dplyr::tibble(chem_id = matched$chem_id_col))
    } else {
      # Look up the (first) formal synonym name for each matched chem_id:
      name_lookup <- chem.physical_and_invitro.data$synonyms %>%
        dplyr::filter(chem_id_fk %in% !!unique(matched$chem_id_col)) %>%
        dplyr::group_by(chem_id_fk) %>%
        dplyr::slice(1) %>%
        dplyr::ungroup() %>%
        dplyr::select(chem_id_fk, synonym_formal)

      matched <- matched %>%
        dplyr::left_join(
          name_lookup,
          by = c("chem_id_col" = "chem_id_fk")
        )

      return(dplyr::tibble(
        chem.cas = as.character(matched$CASRN),
        chem.name = as.character(matched$synonym_formal),
        dtxsid = as.character(matched$DTXSID),
        cichem = as.character(matched$cichem)
      ))
    }
  }

  # Check to see if we need to do the lookup:
  if (!is.null(chem.cas) & !is.null(chem.name) & !is.null(dtxsid)) {
    if (internal.chem.id) {
      return(
        dplyr::tibble(
          chem_id = chem.physical_and_invitro.data$chemicals %>%
            dplyr::filter(
              DTXSID == dtxsid |
                CASRN == chem.cas
            ) %>%
            dplyr::pull(chem_id)
        )
      )
    } else {
      return(dplyr::tibble(
        chem.cas = chem.cas,
        chem.name = chem.name,
        dtxsid = dtxsid,
        cichem = cichem
      ))
    }
  }
  # Otherwise, look for the chemicals:

  # Convert inputs to vectors for uniform handling
  chem.cas <- if (!is.null(chem.cas)) as.character(chem.cas) else NULL
  chem.name <- if (!is.null(chem.name)) as.character(chem.name) else NULL
  dtxsid <- if (!is.null(dtxsid)) as.character(dtxsid) else NULL
  cichem <- if (!is.null(cichem)) as.character(cichem) else NULL

  # At least one lookup parameter must be provided
  if (
    is.null(chem.cas) &&
      is.null(chem.name) &&
      is.null(dtxsid) &&
      is.null(cichem)
  ) {
    stop("Must specify at least one of: chem.cas, chem.name, dtxsid, or cichem")
  }

  # Determine the length of the input (longest non-NULL vector)
  input_length <- max(c(
    if (!is.null(chem.cas)) length(chem.cas) else 0,
    if (!is.null(chem.name)) length(chem.name) else 0,
    if (!is.null(dtxsid)) length(dtxsid) else 0,
    if (!is.null(cichem)) length(cichem) else 0
  ))

  # For scalar inputs (length 1), process as before
  if (input_length == 1) {
    cas <- if (!is.null(chem.cas)) chem.cas[1] else NA_character_
    name <- if (!is.null(chem.name)) chem.name[1] else NA_character_
    dtx <- if (!is.null(dtxsid)) dtxsid[1] else NA_character_
    cic <- if (!is.null(cichem)) cichem[1] else NA_character_

    result <- NULL

    # Try DTXSID lookup first (skip if NA)
    if (!is.na(dtx)) {
      dtxsid_clean <- toupper(trimws(dtx))
      result <- chem.physical_and_invitro.data$chemicals %>%
        dplyr::filter(DTXSID == dtxsid_clean)
    }

    # Try CAS lookup if previous didn't match
    if ((is.null(result) || nrow(result) == 0) && !is.na(cas)) {
      result <- chem.physical_and_invitro.data$chemicals %>%
        dplyr::filter(CASRN == cas)
    }

    # Try CICHEM lookup if previous didn't match
    if ((is.null(result) || nrow(result) == 0) && !is.na(cic)) {
      cichem_clean <- toupper(trimws(cic))
      result <- chem.physical_and_invitro.data$chemicals %>%
        dplyr::filter(cichem == cichem_clean)
    }

    # Try name lookup via synonyms if still no match
    if ((is.null(result) || nrow(result) == 0) && !is.na(name)) {
      name_normalized <- normalize_synonym(name)

      # Look up in synonyms table with explicit filtering for non-empty results
      name_matches <- chem.physical_and_invitro.data$synonyms %>%
        dplyr::filter(.data$synonym_text == name_normalized)

      if (is.data.frame(name_matches) && nrow(name_matches) > 0) {
        name_result <- name_matches %>% dplyr::slice(1)
        chem_id_fk_val <- name_result$chem_id_fk[1]

        if (!is.na(chem_id_fk_val)) {
          result <- chem.physical_and_invitro.data$chemicals %>%
            dplyr::filter(.data$chem_id == chem_id_fk_val)
          name <- name_result$synonym_formal[1]
        }
      }
    }

    # Return result or error if not found
    if (is.null(result) || nrow(result) == 0) {
      stop("No chemicals matched the provided identifiers")
    }

    # Return tibble with matched result
    if (internal.chem.id) {
      return(dplyr::tibble(chem_id = result$chem_id[1]))
    } else {
      # Look up formal name from synonyms if not already found
      if (is.na(name)) {
        name <- chem.physical_and_invitro.data$synonyms %>%
          dplyr::filter(chem_id_fk == result$chem_id[1]) %>%
          dplyr::pull(synonym_formal) %>%
          dplyr::first()
      }

      return(dplyr::tibble(
        chem.cas = as.character(result$CASRN[1]),
        chem.name = as.character(name),
        dtxsid = as.character(result$DTXSID[1]),
        cichem = as.character(result$cichem[1])
      ))
    }
  }

  # For vector inputs (length > 1), apply row-wise
  chem.cas <- if (!is.null(chem.cas)) {
    rep_len(chem.cas, input_length)
  } else {
    rep(NA_character_, input_length)
  }
  chem.name <- if (!is.null(chem.name)) {
    rep_len(chem.name, input_length)
  } else {
    rep(NA_character_, input_length)
  }
  dtxsid <- if (!is.null(dtxsid)) {
    rep_len(dtxsid, input_length)
  } else {
    rep(NA_character_, input_length)
  }
  cichem <- if (!is.null(cichem)) {
    rep_len(cichem, input_length)
  } else {
    rep(NA_character_, input_length)
  }

  # Inner function to lookup a single chemical
  lookup_single <- function(cas, name, dtx, cic) {
    result <- NULL

    # Try DTXSID lookup first (skip if NA)
    if (!is.na(dtx)) {
      dtxsid_clean <- toupper(trimws(dtx))
      result <- chem.physical_and_invitro.data$chemicals %>%
        dplyr::filter(DTXSID == dtxsid_clean)
    }

    # Try CAS lookup if previous didn't match
    if ((is.null(result) || nrow(result) == 0) && !is.na(cas)) {
      result <- chem.physical_and_invitro.data$chemicals %>%
        dplyr::filter(CASRN == cas)
    }

    # Try CICHEM lookup if previous didn't match
    if ((is.null(result) || nrow(result) == 0) && !is.na(cic)) {
      cichem_clean <- toupper(trimws(cic))
      result <- chem.physical_and_invitro.data$chemicals %>%
        dplyr::filter(cichem == cichem_clean)
    }

    # Try name lookup via synonyms if still no match
    if ((is.null(result) || nrow(result) == 0) && !is.na(name)) {
      name_normalized <- normalize_synonym(name)

      # Look up in synonyms table with explicit filtering for non-empty results
      name_matches <- chem.physical_and_invitro.data$synonyms %>%
        dplyr::filter(.data$synonym_text == name_normalized)

      if (is.data.frame(name_matches) && nrow(name_matches) > 0) {
        name_result <- name_matches %>% dplyr::slice(1)
        chem_id_fk_val <- name_result$chem_id_fk[1]

        if (!is.na(chem_id_fk_val)) {
          result <- chem.physical_and_invitro.data$chemicals %>%
            dplyr::filter(.data$chem_id == chem_id_fk_val)
          name <- name_result$synonym_formal[1]
        }
      }
    }

    # Return result or NULL if not found
    if (is.null(result) || nrow(result) == 0) {
      return(NULL)
    }

    # Return tibble with matched result
    if (internal.chem.id) {
      dplyr::tibble(chem_id = result$chem_id[1])
    } else {
      # Look up formal name from synonyms if not already found
      if (is.na(name)) {
        name <- chem.physical_and_invitro.data$synonyms %>%
          dplyr::filter(chem_id_fk == result$chem_id[1]) %>%
          dplyr::pull(synonym_formal) %>%
          dplyr::first()
      }

      dplyr::tibble(
        chem.cas = as.character(result$CASRN[1]),
        chem.name = as.character(name),
        dtxsid = as.character(result$DTXSID[1]),
        cichem = as.character(result$cichem[1])
      )
    }
  }

  # Apply lookup to all rows and bind results
  results <- purrr::pmap_df(
    list(chem.cas, chem.name, dtxsid, cichem),
    lookup_single
  )

  # If no matches found, provide helpful error
  if (nrow(results) == 0) {
    stop("No chemicals matched the provided identifiers")
  }

  return(results)
}


#' Normalize chemical names for synonym matching
#'
#' Converts chemical names to a normalized form (lowercase, spaces and hyphens
#' removed) for flexible matching across different name formats.
#'
#' @param text Character string to normalize
#'
#' @return Normalized character string (lowercase, no spaces/hyphens), or NA_character_
#' if input is NA or empty.
#'
#' @keywords internal
normalize_synonym <- function(text) {
  result <- text
  # Mark which ones are NA or empty before processing
  is_empty <- is.na(text) | text == ""

  # Process non-empty values
  result[!is_empty] <- tolower(result[!is_empty])
  result[!is_empty] <- gsub("[[:space:]\\-]", "", result[!is_empty])

  # Set empty ones to NA
  result[is_empty] <- NA_character_

  result
}


#' Look up chemical IDs by synonym name
#'
#' Searches the chemical synonyms table for matching normalized names and returns
#' the corresponding chemical ID(s). Uses the normalize_synonym function to match
#' across different name formats (capitalization, spacing, hyphens).
#'
#' Useful for finding chemicals when only a name or name variant is available.
#'
#' @param chem.name Character vector of chemical names to search for
#' @param return_all If TRUE, returns all matching chemicals for each name.
#'   If FALSE (default), returns only the first match per name.
#'
#' @return
#' A tibble with columns:
#' \item{input_index}{Position in input vector}
#' \item{chem_id}{Matched chemical database ID}
#' \item{synonym_text}{Matched synonym name (normalized form)}
#' \item{match_count}{Number of synonyms matching this chemical}
#'
#' Returns empty tibble if no matches found.
#'
#' @details
#' The function normalizes input names and searches against the normalized synonyms
#' in chem.physical_and_invitro.data$synonyms. Multiple names can map to the same
#' chemical if they differ only in capitalization, spacing, or hyphens.
#'
#' @export get_chem_id_by_synonym
get_chem_id_by_synonym <- function(chem.name, return_all = FALSE) {
  ## R CMD check errors ##
  name_norm <- NULL
  synonym_text <- NULL
  chem_id_fk <- NULL
  synonym_normalized <- NULL
  match_count <- NULL
  input_index <- NULL
  ## End R CMD check errors ##

  if (is.null(chem.name) || all(is.na(chem.name))) {
    stop("Must provide at least one chemical name")
  }

  # Check that chem.physical_and_invitro.data exists
  # Search in calling environment first, then global environment
  data <- NULL
  tryCatch(
    {
      data <- get("chem.physical_and_invitro.data", envir = parent.frame())
    },
    error = function(e) {
      # If not in calling environment, try global
      tryCatch(
        {
          data <<- get("chem.physical_and_invitro.data", envir = globalenv())
        },
        error = function(e2) {
          stop(
            "chem.physical_and_invitro.data not found in calling or global environment"
          )
        }
      )
    }
  )

  if (is.null(data)) {
    stop("chem.physical_and_invitro.data not found")
  }
  if (!is.list(data) || !("synonyms" %in% names(data))) {
    stop("chem.physical_and_invitro.data must contain a 'synonyms' table")
  }

  synonyms <- data$synonyms

  # Create lookup tibble
  query_tbl <- dplyr::tibble(
    input_index = 1:length(chem.name),
    input_name = chem.name,
    name_norm = normalize_synonym(chem.name)
  ) %>%
    dplyr::filter(!is.na(name_norm))

  if (nrow(query_tbl) == 0) {
    return(dplyr::tibble(
      input_index = integer(),
      chem_id = integer(),
      synonym_text = character(),
      match_count = integer()
    ))
  }

  # Join with synonyms table
  results <- query_tbl %>%
    dplyr::left_join(
      synonyms %>%
        dplyr::mutate(synonym_normalized = normalize_synonym(synonym_text)) %>%
        dplyr::group_by(chem_id_fk) %>%
        dplyr::mutate(match_count = dplyr::n()) %>%
        dplyr::ungroup() %>%
        dplyr::select(
          synonym_normalized,
          synonym_text,
          chem_id_fk,
          match_count
        ),
      by = c("name_norm" = "synonym_normalized")
    ) %>%
    dplyr::filter(!is.na(chem_id_fk)) %>%
    dplyr::select(
      input_index,
      chem_id = chem_id_fk,
      synonym_text,
      match_count
    )

  # Return only first match per name if requested
  if (!return_all && nrow(results) > 0) {
    results <- results %>%
      dplyr::distinct(input_index, .keep_all = TRUE)
  }

  results
}


#' Find all synonyms for a chemical
#'
#' Returns all registered synonyms for a given chemical ID.
#'
#' @param chem_id Integer chemical database ID
#'
#' @return
#' A tibble with columns:
#' \item{chem_id}{Input chemical ID}
#' \item{synonym_text}{Synonym in normalized form}
#' \item{n_synonyms}{Total number of synonyms for this chemical}
#'
#' Returns empty tibble if chemical ID not found.
#'
#' @export get_synonyms_for_chem
get_synonyms_for_chem <- function(chem_id) {
  ## R CMD check errors ##
  chem_id_fk <- NULL
  synonym_text <- NULL
  n_synonyms <- NULL
  ## End R CMD check errors ##

  if (is.null(chem_id) || all(is.na(chem_id))) {
    stop("Must provide at least one chemical ID")
  }

  data <- tryCatch(
    {
      get("chem.physical_and_invitro.data", envir = parent.frame())
    },
    error = function(e) {
      get("chem.physical_and_invitro.data", envir = globalenv())
    }
  )
  if (!is.list(data) || !("synonyms" %in% names(data))) {
    stop("chem.physical_and_invitro.data must contain a 'synonyms' table")
  }

  synonyms <- data$synonyms

  chem_id <- as.integer(chem_id)

  results <- synonyms %>%
    dplyr::filter(chem_id_fk %in% !!chem_id) %>%
    dplyr::group_by(chem_id_fk) %>%
    dplyr::mutate(n_synonyms = dplyr::n()) %>%
    dplyr::ungroup() %>%
    dplyr::rename(chem_id = chem_id_fk) %>%
    dplyr::select(chem_id, synonym_text, n_synonyms)

  results
}
