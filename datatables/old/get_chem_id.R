#' Retrieve chemical identity from HTTK package
#' 
#' Given one of chem.name, chem.cas (Chemical Abstract Service Registry Number),
#' chem_id (internal chemical ID), dtxsid (DSStox Substance Identifier), or 
#' cichem, this function checks if the chemical is available in the 
#' chem.physical_and_invitro.data normalized structure and returns matching 
#' chemical identifiers.
#' 
#' Uses efficient dplyr joins on the normalized chemicals table for fast 
#' vectorized lookups.
#' 
#' @author John Wambaugh and Robert Pearce
#' 
#' @concept cheminformatics
#' 
#' @param chem.cas CAS registry number (character, accepts vector)
#' @param chem.name Chemical name or synonym (character, accepts vector)
#' @param dtxsid DSSTox Substance identifier (character, accepts vector)
#' @param cichem Internal chemical ID code (character, accepts vector)
#' @param chem_id Internal database chemical ID (integer, accepts vector)
#'
#' @return 
#' A tibble with the following columns:
#' \item{input_index}{Original input row number}
#' \item{chem_id}{Internal chemical database ID}
#' \item{chem.cas}{CAS registry number}
#' \item{chem.name}{Primary compound name (from synonyms table)}
#' \item{dtxsid}{DTXSID identifier}
#' \item{cichem}{Internal chemical code}
#' \item{match_type}{Which identifier was used for lookup (cas, name, dtxsid, cichem, chem_id)}
#' 
#' @details
#' The function accepts multiple inputs and performs vectorized lookups. 
#' At least one identifier must be provided (non-NULL). Returns only matching 
#' chemicals, omitting rows with no matches.
#' 
#' When looking up by chem.name, the function searches the synonyms table in 
#' normalized form (lowercase, no spaces/hyphens), allowing flexible matching 
#' of different name formats for the same chemical.
#' 
#' @export get_chem_id
get_chem_id <- function(chem.cas = NULL,
                        chem.name = NULL,
                        dtxsid = NULL,
                        cichem = NULL,
                        chem_id = NULL)
{
  # At least one lookup parameter must be provided
  if (is.null(chem.cas) && is.null(chem.name) && is.null(dtxsid) && 
      is.null(cichem) && is.null(chem_id))
  {
    stop("Must specify at least one of: chem.cas, chem.name, dtxsid, cichem, or chem_id")
  }
  
  # Check that chem.physical_and_invitro.data exists and has required structure
  # Search in calling environment first, then global environment
  data <- NULL
  tryCatch({
    data <- get("chem.physical_and_invitro.data", envir = parent.frame())
  }, error = function(e) {
    # If not in calling environment, try global
    tryCatch({
      data <<- get("chem.physical_and_invitro.data", envir = globalenv())
    }, error = function(e2) {
      stop("chem.physical_and_invitro.data not found in calling or global environment")
    })
  })
  
  if (is.null(data)) {
    stop("chem.physical_and_invitro.data not found")
  }
  if (!is.list(data) || !("chemicals" %in% names(data)))
  {
    stop("chem.physical_and_invitro.data must be a list with 'chemicals' and 'synonyms' tables")
  }
  
  chemicals <- data$chemicals
  synonyms <- data$synonyms
  
  # Determine max length for vectorization
  lengths <- c(
    if (!is.null(chem.cas)) length(chem.cas) else 0,
    if (!is.null(chem.name)) length(chem.name) else 0,
    if (!is.null(dtxsid)) length(dtxsid) else 0,
    if (!is.null(cichem)) length(cichem) else 0,
    if (!is.null(chem_id)) length(chem_id) else 0
  )
  n_queries <- max(lengths)
  
  # Recycle inputs to common length
  if (!is.null(chem.cas)) chem.cas <- rep_len(chem.cas, n_queries)
  if (!is.null(chem.name)) chem.name <- rep_len(chem.name, n_queries)
  if (!is.null(dtxsid)) dtxsid <- rep_len(dtxsid, n_queries)
  if (!is.null(cichem)) cichem <- rep_len(cichem, n_queries)
  if (!is.null(chem_id)) chem_id <- rep_len(chem_id, n_queries)
  
  # Create lookup table (rename chem_id to avoid collision on joins)
  lookup_tbl <- dplyr::tibble(
    input_index = 1:n_queries,
    cas = chem.cas %||% NA_character_,
    name = chem.name %||% NA_character_,
    dtxsid_input = dtxsid %||% NA_character_,
    cichem_input = cichem %||% NA_character_,
    chem_id_input = chem_id %||% NA_integer_
  )
  
  # Initialize results
  results <- NULL
  
  # Lookup by chem_id (fastest, integer key)
  if (!all(is.na(lookup_tbl$chem_id_input)))
  {
    id_lookups <- lookup_tbl |>
      dplyr::filter(!is.na(chem_id_input)) |>
      dplyr::select(input_index, chem_id_lookup = chem_id_input) |>
      dplyr::left_join(
        chemicals |> dplyr::select(chem_id, CASRN, DTXSID, cichem),
        by = c("chem_id_lookup" = "chem_id"),
        relationship = "many-to-one"
      ) |>
      dplyr::select(input_index, chem_id = chem_id_lookup, CASRN, DTXSID, cichem) |>
      dplyr::filter(!is.na(CASRN) | !is.na(DTXSID) | !is.na(cichem)) |>
      dplyr::mutate(match_type = "chem_id")
    
    if (nrow(id_lookups) > 0) {
      results <- dplyr::bind_rows(results, id_lookups)
      lookup_tbl <- lookup_tbl |> dplyr::anti_join(id_lookups |> dplyr::select(input_index), by = "input_index")
    }
  }
  
  # Lookup by CAS (clean and exact match)
  if (!all(is.na(lookup_tbl$cas)))
  {
    cas_lookup_tbl <- lookup_tbl |>
      dplyr::filter(!is.na(cas)) |>
      dplyr::select(input_index, cas) |>
      dplyr::mutate(cas_clean = gsub("\\s", "", cas))
    
    if (nrow(cas_lookup_tbl) > 0) {
      cas_lookups <- cas_lookup_tbl |>
        dplyr::left_join(
          chemicals |> 
            dplyr::filter(!is.na(CASRN)) |>
            dplyr::mutate(casrn_clean = gsub("\\s", "", CASRN)) |>
            dplyr::distinct(casrn_clean, .keep_all = TRUE) |>
            dplyr::select(chem_id, CASRN, DTXSID, cichem, casrn_clean),
          by = c("cas_clean" = "casrn_clean"),
          relationship = "many-to-one"
        ) |>
        dplyr::select(input_index, chem_id, CASRN, DTXSID, cichem) |>
        dplyr::filter(!is.na(chem_id)) |>
        dplyr::mutate(match_type = "cas")
      
      if (nrow(cas_lookups) > 0) {
        results <- dplyr::bind_rows(results, cas_lookups)
        lookup_tbl <- lookup_tbl |> dplyr::anti_join(cas_lookups |> dplyr::select(input_index), by = "input_index")
      }
    }
  }
  
  # Lookup by DTXSID (case-insensitive, trimmed)
  if (!all(is.na(lookup_tbl$dtxsid_input)))
  {
    dtxsid_lookup_tbl <- lookup_tbl |>
      dplyr::filter(!is.na(dtxsid_input)) |>
      dplyr::select(input_index, dtxsid_input) |>
      dplyr::mutate(dtxsid_clean = tolower(trimws(dtxsid_input)))
    
    if (nrow(dtxsid_lookup_tbl) > 0) {
      dtxsid_lookups <- dtxsid_lookup_tbl |>
        dplyr::left_join(
          chemicals |>
            dplyr::filter(!is.na(DTXSID)) |>
            dplyr::mutate(dtxsid_clean = tolower(trimws(DTXSID))) |>
            dplyr::distinct(dtxsid_clean, .keep_all = TRUE) |>
            dplyr::select(chem_id, CASRN, DTXSID, cichem, dtxsid_clean),
          by = "dtxsid_clean",
          relationship = "many-to-one"
        ) |>
        dplyr::select(input_index, chem_id, CASRN, DTXSID, cichem) |>
        dplyr::filter(!is.na(chem_id)) |>
        dplyr::mutate(match_type = "dtxsid")
      
      if (nrow(dtxsid_lookups) > 0) {
        results <- dplyr::bind_rows(results, dtxsid_lookups)
        lookup_tbl <- lookup_tbl |> dplyr::anti_join(dtxsid_lookups |> dplyr::select(input_index), by = "input_index")
      }
    }
  }
  
  # Lookup by cichem (trimmed)
  if (!all(is.na(lookup_tbl$cichem_input)))
  {
    cichem_lookup_tbl <- lookup_tbl |>
      dplyr::filter(!is.na(cichem_input)) |>
      dplyr::select(input_index, cichem_input) |>
      dplyr::mutate(cichem_clean = trimws(cichem_input))
    
    if (nrow(cichem_lookup_tbl) > 0) {
      cichem_lookups <- cichem_lookup_tbl |>
        dplyr::left_join(
          chemicals |>
            dplyr::filter(!is.na(cichem)) |>
            dplyr::mutate(cichem_clean = trimws(cichem)) |>
            dplyr::distinct(cichem_clean, .keep_all = TRUE) |>
            dplyr::select(chem_id, CASRN, DTXSID, cichem, cichem_clean),
          by = "cichem_clean",
          relationship = "many-to-one"
        ) |>
        dplyr::select(input_index, chem_id, CASRN, DTXSID, cichem) |>
        dplyr::filter(!is.na(chem_id)) |>
        dplyr::mutate(match_type = "cichem")
      
      if (nrow(cichem_lookups) > 0) {
        results <- dplyr::bind_rows(results, cichem_lookups)
        lookup_tbl <- lookup_tbl |> dplyr::anti_join(cichem_lookups |> dplyr::select(input_index), by = "input_index")
      }
    }
  }
  
  # Lookup by name (via synonyms table with normalization)
  if (!all(is.na(lookup_tbl$name)) && nrow(lookup_tbl) > 0)
  {
    name_lookups <- lookup_tbl |>
      dplyr::filter(!is.na(name)) |>
      dplyr::select(input_index, name) |>
      dplyr::mutate(name_norm = normalize_synonym(name)) |>
      dplyr::left_join(
        synonyms |> 
          dplyr::distinct(synonym_text, .keep_all = TRUE) |>
          dplyr::mutate(synonym_normalized = normalize_synonym(synonym_text)) |>
          dplyr::select(synonym_normalized, chem_id_fk),
        by = c("name_norm" = "synonym_normalized")
      ) |>
      dplyr::left_join(
        chemicals |> dplyr::select(chem_id, CASRN, DTXSID, cichem),
        by = c("chem_id_fk" = "chem_id"),
        relationship = "many-to-one"
      ) |>
      dplyr::select(input_index, chem_id = chem_id_fk, CASRN, DTXSID, cichem) |>
      dplyr::filter(!is.na(chem_id)) |>
      dplyr::mutate(match_type = "name")
    
    if (nrow(name_lookups) > 0) {
      results <- dplyr::bind_rows(results, name_lookups)
    }
  }
  
  # Format final results
  if (is.null(results) || nrow(results) == 0)
  {
    return(dplyr::tibble(
      input_index = integer(),
      chem_id = integer(),
      chem.cas = character(),
      chem.name = character(),
      dtxsid = character(),
      cichem = character(),
      match_type = character()
    ))
  }
  
  # Clean up and format output - add primary name from synonyms table
  results <- results |>
    dplyr::distinct() |>
    dplyr::left_join(
      synonyms |>
        dplyr::group_by(chem_id_fk) |>
        dplyr::slice(1) |>
        dplyr::ungroup() |>
        dplyr::select(chem_id_fk, synonym_text),
      by = c("chem_id" = "chem_id_fk")
    ) |>
    dplyr::select(
      input_index,
      chem_id,
      chem.cas = CASRN,
      chem.name = synonym_text,
      dtxsid = DTXSID,
      cichem = cichem,
      match_type
    )
  
  results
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
normalize_synonym <- function(text)
{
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
get_chem_id_by_synonym <- function(chem.name, return_all = FALSE)
{
  if (is.null(chem.name) || all(is.na(chem.name)))
  {
    stop("Must provide at least one chemical name")
  }
  
  # Check that chem.physical_and_invitro.data exists
  # Search in calling environment first, then global environment
  data <- NULL
  tryCatch({
    data <- get("chem.physical_and_invitro.data", envir = parent.frame())
  }, error = function(e) {
    # If not in calling environment, try global
    tryCatch({
      data <<- get("chem.physical_and_invitro.data", envir = globalenv())
    }, error = function(e2) {
      stop("chem.physical_and_invitro.data not found in calling or global environment")
    })
  })
  
  if (is.null(data)) {
    stop("chem.physical_and_invitro.data not found")
  }
  if (!is.list(data) || !("synonyms" %in% names(data)))
  {
    stop("chem.physical_and_invitro.data must contain a 'synonyms' table")
  }
  
  synonyms <- data$synonyms
  
  # Create lookup tibble
  query_tbl <- dplyr::tibble(
    input_index = 1:length(chem.name),
    input_name = chem.name,
    name_norm = normalize_synonym(chem.name)
  ) |>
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
  results <- query_tbl |>
    dplyr::left_join(
      synonyms |>
        dplyr::mutate(synonym_normalized = normalize_synonym(synonym_text)) |>
        dplyr::group_by(chem_id_fk) |>
        dplyr::mutate(match_count = dplyr::n()) |>
        dplyr::ungroup() |>
        dplyr::select(synonym_normalized, synonym_text, chem_id_fk, match_count),
      by = c("name_norm" = "synonym_normalized")
    ) |>
    dplyr::filter(!is.na(chem_id_fk)) |>
    dplyr::select(
      input_index,
      chem_id = chem_id_fk,
      synonym_text,
      match_count
    )
  
  # Return only first match per name if requested
  if (!return_all && nrow(results) > 0) {
    results <- results |>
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
get_synonyms_for_chem <- function(chem_id)
{
  if (is.null(chem_id) || all(is.na(chem_id)))
  {
    stop("Must provide at least one chemical ID")
  }
  
  data <- tryCatch({
    get("chem.physical_and_invitro.data", envir = parent.frame())
  }, error = function(e) {
    get("chem.physical_and_invitro.data", envir = globalenv())
  })
  if (!is.list(data) || !("synonyms" %in% names(data)))
  {
    stop("chem.physical_and_invitro.data must contain a 'synonyms' table")
  }
  
  synonyms <- data$synonyms
  
  chem_id <- as.integer(chem_id)
  
  results <- synonyms |>
    dplyr::filter(chem_id_fk %in% !!chem_id) |>
    dplyr::group_by(chem_id_fk) |>
    dplyr::mutate(n_synonyms = dplyr::n()) |>
    dplyr::ungroup() |>
    dplyr::rename(chem_id = chem_id_fk) |>
    dplyr::select(chem_id, synonym_text, n_synonyms)
  
  results
}

