#' Test the check digit of a CAS number to confirm validity
#' 
#' Chemical abstracts services registry numbers (CAS-RN) include a final digit
#' as a "checksum" to test for validity (that is, that the number has not been
#' corrupted). 
#' 
#' The check digit (final number) is calculated by working from right to left,
#' starting with the second to last digit of the CAS-RN. We multiply each digit
#' by an increasing digit (1, 2, 3...) and sum as we work from right to left.
#' The check digit should equal the final digit of the sum.
#' 
#' @param CAS.string A character string of three numbers separated by two dashes
#'
#' @return logical (TRUE if final digit of CAS is consistent with other digits)
#' 
#' @author John Wambaugh
#' 
#' @export CAS.checksum
CAS.checksum <- function(CAS.string)
{
  test.num <- 0
  multiplier <- 1
  if(is.factor(CAS.string)) CAS.string <- as.character(CAS.string)
  for (i in (nchar(CAS.string)-2):1)
    if (!is.na(suppressWarnings(as.numeric(substr(CAS.string,i,i)))))
    {
      test.num <- test.num + 
        suppressWarnings(as.numeric(substr(CAS.string,i,i)))*multiplier
      multiplier <- multiplier + 1
    }
  if (is.na(test.num%%10 == suppressWarnings(as.numeric(substr(CAS.string,
    nchar(CAS.string),nchar(CAS.string)))))) return(F)
  return (test.num%%10 == suppressWarnings(as.numeric(substr(CAS.string,
    nchar(CAS.string),nchar(CAS.string)))))
}

# Validate chemical identifiers with appropriate checksums and formats
validate_chem_ids <- function(cichem_id = NULL, 
                               dtxsid = NULL, 
                               casrn = NULL)
{
  # Initialize results
  result <- list(
    CICHEM = NA_character_,
    DTXSID = NA_character_,
    CAS = NA_character_
  )
  
  # Validate CICHEM ID
  if (!is.null(cichem_id) && !is.na(cichem_id)) {
    cichem_char <- as.character(cichem_id)
    # Require "CICHEM" prefix
    if (regexpr("^CICHEM", cichem_char) != -1) {
      result$CICHEM <- cichem_char
    }
  }
  
  # Validate DTXSID
  if (!is.null(dtxsid) && !is.na(dtxsid)) {
    dtxsid_char <- as.character(dtxsid)
    # Require "DTXSID" prefix
    if (regexpr("^DTXSID", dtxsid_char) != -1) {
      result$DTXSID <- dtxsid_char
    }
  }
  
  # Validate CASRN with checksum
  if (!is.null(casrn) && !is.na(casrn)) {
    casrn_char <- as.character(casrn)
    
    # Allow NOCAS entries for chemicals without a CAS number
    if (regexpr("^NOCAS", casrn_char) != -1) {
      result$CAS <- casrn_char
    } else if (regexpr("^[0-9]+-[0-9]{2}-[0-9]$", casrn_char) != -1) {
      # Check CASRN format and validate checksum
      if (CAS.checksum(casrn_char)) {
        result$CAS <- casrn_char
      }
    }
  }
  
  return(result)
}
# Vectorized wrapper for applying to data frames
validate_chem_ids_vec <- function(data, 
                                   cichem_col = NULL,
                                   dtxsid_col = NULL,
                                   casrn_col = NULL)
{
  result_df <- data.frame(
    CICHEM = rep(NA_character_, nrow(data)),
    DTXSID = rep(NA_character_, nrow(data)),
    CAS = rep(NA_character_, nrow(data))
  )
  
  for (i in seq_len(nrow(data))) {
    cichem_val <- if (!is.null(cichem_col)) data[[i, cichem_col]] else NULL
    dtxsid_val <- if (!is.null(dtxsid_col)) data[[i, dtxsid_col]] else NULL
    casrn_val <- if (!is.null(casrn_col)) data[[i, casrn_col]] else NULL
    
    validated <- validate_chem_ids(cichem_val, dtxsid_val, casrn_val)
    
    result_df[i, "CICHEM"] <- validated$CICHEM
    result_df[i, "DTXSID"] <- validated$DTXSID
    result_df[i, "CAS"] <- validated$CAS
  }
  
  return(result_df)
}

# Helper function to normalize compound names for synonyms (lowercase, no spaces/hyphens)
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

#' Convert chemical data to long-format normalized tables
#' 
#' This function replaces add_chemtable and augment.table, converting wide-format
#' chemical data into a normalized, long-format structure consisting of multiple
#' related data frames following relational database design principles.
#'
#' @param new.table Object of class data.frame containing one row per chemical,
#' with each chemical minimally described by a CAS number.
#' 
#' @param data.list This list identifies which properties are to be read from
#' the table. Each item in the list should point to a column in the table
#' new.table. Valid names in the list are: 'Compound', 'CAS', 'DTXSID', 
#' 'SMILES.desalt', 'Formula', 'Reference', 'Species', 'MW', 'logP', 'logPwa',
#' 'logHenry', 'logWSol', 'logVP', 'MP', 'pKa_Donor', 'pKa_Accept', 'logMA', 
#' 'Clint', 'Clint.pValue', 'Funbound.plasma', 'Fabs', 'Fgut', 'Fhep',
#' 'Rblood2plasma', 'Caco2.Pab', 'Foral'.
#' 
#' @param current.table This is the list of data frames to which data are being added.
#' If NULL, a new list is created.
#' 
#' @param reference This is the reference for the data in the new table. This
#' may be omitted if a column in data.list gives the reference value for each
#' chemical.
#' 
#' @param species This is the species for the data in the new table. This may
#' be omitted if a column in data.list gives the species value for each
#' chemical or if the data are not species-specific (e.g., MW).
#' 
#' @param overwrite If TRUE then data in current.table will be replaced by any 
#' data in new.table that is for the same chemical and property. If FALSE (DEFAULT) 
#' then new data for the same chemical and property are ignored. Exceptions:
#' 1) Funbound.plasma values of 0 (below limit of detection) are overwritten if 
#'    new value is non-zero.
#' 2) If Clint.pValue > clint.pvalue.threshold (default 0.05), Clint is overwritten
#'    and Clint.pValue is updated or deleted based on new data.
#' 
#' @param sig.fig Sets the number of significant figures stored (defaults to 4)
#' 
#' @param clint.pvalue.threshold P-value threshold for deciding whether to overwrite
#' Clint (default 0.05). If existing Clint.pValue > this threshold and overwrite=TRUE, 
#' the Clint is replaced. (defaults to 0.05)
#' 
#' @param allow.na If TRUE (default is FALSE) then NA values are written to the
#' table, otherwise they are ignored.
#'
#' @param suppress.messages Whether or not the output messages are suppressed.
#' 
#' @return A list containing normalized data frames:
#' \itemize{
#'   \item{chemicals}: One row per unique chemical with columns chem_id (PK), 
#'     cichem, DTXSID, CASRN, Formula, SMILES.desalt
#'   \item{synonyms}: Chemical name synonyms with columns synonym_text 
#'     (normalized text), chem_id_fk (FK to chemicals)
#'   \item{chemprop}: Physico-chemical properties with columns chem_id_fk (FK), 
#'     property, value, units, ref_id_fk (FK)
#'   \item{refs}: References with columns ref_id (PK), reference, pmid, doi
#'   \item{invitrotk}: In vitro toxicokinetic data with columns chem_id_fk (FK), 
#'     ref_id_fk (FK), parameter, type, value, units, species
#' }
#' 
#' @author John Wambaugh
#'
#' @export add_chemtable_long
#' 
add_chemtable_long <- function(
  new.table, 
  data.list, 
  current.table = NULL,  # Note: now a list, kept for API compatibility
  reference = NULL,
  species = NULL, 
  overwrite = FALSE,
  sig.fig = 4,
  clint.pvalue.threshold = 0.05,
  allow.na = FALSE,
  suppress.messages = FALSE,
  type = "measured")
{
  library(dplyr)
  library(tidyr)
  
  # Convert tibbles to data.frame and get dimensions
  new.table <- as.data.frame(new.table)
  
  # Report dimensions of input table
  if (!suppress.messages) {
    cat("add_chemtable_long: Processing", nrow(new.table), "chemicals with", length(data.list), "items in data.list.\n")
  }
  
  # Handle empty input table
  if (nrow(new.table) == 0) {
    if (!suppress.messages) {
      cat("add_chemtable_long: No chemicals to process (empty table).\n")
    }
    # Return current.table unchanged, or initialize if NULL
    if (is.null(current.table)) {
      current.table <- list(
        chemicals = tibble::tibble(
          chem_id = integer(),
          cichem = character(),
          DTXSID = character(),
          CASRN = character(),
          Formula = character(),
          SMILES.desalt = character()
        ),
        synonyms = tibble::tibble(
          synonym_text = character(),
          chem_id_fk = integer()
        ),
        chemprop = tibble::tibble(
          chem_id_fk = integer(),
          property = character(),
          value = character(),
          units = character(),
          ref_id_fk = integer()
        ),
        refs = tibble::tibble(
          ref_id = integer(),
          reference = character(),
          pmid = character(),
          doi = character()
        ),
        invitrotk = tibble::tibble(
          chem_id_fk = integer(),
          ref_id_fk = integer(),
          parameter = character(),
          type = character(),
          value = character(),
          units = character(),
          species = character()
        )
      )
    }
    return(current.table)
  }
  
  # Define default units for all parameters
  default_units <- list(
    Clint = "uL/min/millionhep",
    Funbound.plasma = "unitless",
    Caco2.Pab = "ucm/s",
    Rblood2plasma = "unitless",
    logP = "log10",
    Foral = "unitless",
    Fabs = "unitless",
    Fgut = "unitless",
    logHenry = "log10 atm-m3/mole",
    logWSol = "log10 moles/L",
    logPwa = "log10",
    pKa_Donor = "pH",
    pKa_Accept = "pH",
    Chemical.Class = "unitless",
    MW = "dalton",
    logVP = "log10 mmHg",
    logMA = "unitless",
    MP = "deg C",
    Formula = NA_character_,
    SMILES.desalt = NA_character_,
    Caco2.Pab = "ucm/s",
    Fhep = "unitless"
  )
  
  # Validate chemical identifiers early
  if (!is.null(new.table)) {
    cichem_col <- if ("CICHEM" %in% names(data.list)) data.list[["CICHEM"]] else NULL
    dtxsid_col <- if ("DTXSID" %in% names(data.list)) data.list[["DTXSID"]] else NULL
    casrn_col <- if ("CAS" %in% names(data.list)) data.list[["CAS"]] else NULL
    
    # Run validation
    validated_ids <- validate_chem_ids_vec(
      new.table,
      cichem_col = cichem_col,
      dtxsid_col = dtxsid_col,
      casrn_col = casrn_col
    )
    
    # Replace columns with validated versions (sets invalid to NA)
    if (!is.null(cichem_col) && cichem_col %in% names(new.table)) {
      new.table[[cichem_col]] <- validated_ids$CICHEM
    }
    if (!is.null(dtxsid_col) && dtxsid_col %in% names(new.table)) {
      new.table[[dtxsid_col]] <- validated_ids$DTXSID
    }
    if (!is.null(casrn_col) && casrn_col %in% names(new.table)) {
      new.table[[casrn_col]] <- validated_ids$CAS
    }
  }

  # Rename for clarity (current.table contains a list)
  current.list <- current.table
  
  # Initialize current.table if NULL
  if (is.null(current.table)) {
    current.table <- list(
      chemicals = tibble::tibble(
        chem_id = integer(),
        cichem = character(),
        DTXSID = character(),
        CASRN = character(),
        Formula = character(),
        SMILES.desalt = character()
      ),
      synonyms = tibble::tibble(
        synonym_text = character(),
        chem_id_fk = integer()
      ),
      chemprop = tibble::tibble(
        chem_id_fk = integer(),
        property = character(),
        value = character(),
        units = character(),
        ref_id_fk = integer()
      ),
      refs = tibble::tibble(
        ref_id = integer(),
        reference = character(),
        pmid = character(),
        doi = character()
      ),
      invitrotk = tibble::tibble(
        chem_id_fk = integer(),
        ref_id_fk = integer(),
        parameter = character(),
        type = character(),
        value = character(),
        units = character(),
        species = character()
      )
    )
  }
  
  # Capture initial row counts for reporting changes
  initial_counts <- list(
    chemicals = nrow(current.table$chemicals),
    chemprop = nrow(current.table$chemprop),
    invitrotk = nrow(current.table$invitrotk)
  )
  
  # Track which keys from data.list are actually used
  used_data_list_keys <- character()
  
  # Standardize capitalization in data.list
  exceptions <- c("Clint.pValue", "logP", "logPwa", "logMA", "logHenry", 
                  "logWSol", "logVP", "MP", "MW", "CAS", "CASRN", "CAS.Checksum", 
                  "pKa_Donor", "pKa_Accept", "SMILES.desalt", "DTXSID", 
                  "Formula", "Caco2.Pab")
  
  # Verify required parameters
  if (is.null(reference) & !("Reference" %in% names(data.list))) 
    stop("Either argument 'reference' must be set for whole table or 'Reference' must be in 'data.list'.")
  
  if (!is.null(reference) & ("Reference" %in% names(data.list))) 
    stop("Reference cannot be specified by both 'reference=' and 'data.list'.")
  
  if (!is.null(species) & ("Species" %in% names(data.list))) 
    stop("Species cannot be specified by both 'species=' and 'data.list'.")
  
  # Verify at least one chemical identifier is provided
  has_cas <- ("CAS" %in% names(data.list)) || ("CASRN" %in% names(data.list))
  has_dtxsid <- "DTXSID" %in% names(data.list)
  has_cichem <- "CICHEM" %in% names(data.list)
  
  if (!has_cas && !has_dtxsid && !has_cichem) {
    stop("At least one of 'CAS', 'CASRN', 'DTXSID', or 'CICHEM' must be in 'data.list'.")
  }
  
  # Normalize CAS column name in data.list
  if ("CASRN" %in% names(data.list) && !("CAS" %in% names(data.list))) {
    names(data.list)[names(data.list) == "CASRN"] <- "CAS"
  }
  
  # Normalize CAS column name in data.list
  if ("CASRN" %in% names(data.list) & !("CAS" %in% names(data.list))) {
    names(data.list)[names(data.list) == "CASRN"] <- "CAS"
  }
  
  # Normalize Papp to Caco2.Pab in data.list
  if ("Papp" %in% names(data.list) && !("Caco2.Pab" %in% names(data.list))) {
    names(data.list)[names(data.list) == "Papp"] <- "Caco2.Pab"
  }
  
  # Initialize chem.physical_and_invitro.data in local scope
  # This ensures get_chem_id() finds the correct data table
  # Always set it to the current table (passed in or initialized above)
  chem.physical_and_invitro.data <- current.table
  
  # Helper function to get next ID
  get_next_id <- function(df, id_col) {
    if (nrow(df) == 0) return(1L)
    return(max(df[[id_col]], na.rm = TRUE) + 1L)
  }
  
  # Helper function to add or retrieve reference
  add_reference <- function(ref_list, reference_text, pmid = NA_character_, 
                            doi = NA_character_) {
    if (is.na(reference_text) | reference_text == "") {
      return(list(ref_list = ref_list, ref_id = NA_integer_))
    }
    
    # Check if reference already exists
    existing <- ref_list %>%
      filter(reference == reference_text)
    
    if (nrow(existing) > 0) {
      return(list(ref_list = ref_list, ref_id = existing$ref_id[1]))
    }
    
    # Add new reference
    new_ref_id <- get_next_id(ref_list, "ref_id")
    new_ref <- tibble::tibble(
      ref_id = new_ref_id,
      reference = reference_text,
      pmid = pmid,
      doi = doi
    )
    list(ref_list = bind_rows(ref_list, new_ref), 
         ref_id = new_ref_id)
  }
  
  # After validating identifiers and initializing current.table:
  
  # Extract all chemical identifiers upfront for vectorized lookup
  input_cas <- if ("CAS" %in% names(data.list)) {
    used_data_list_keys <- c(used_data_list_keys, "CAS")
    new.table[[data.list[["CAS"]]]]
  } else rep(NA_character_, nrow(new.table))
  
  input_dtxsid <- if ("DTXSID" %in% names(data.list)) {
    used_data_list_keys <- c(used_data_list_keys, "DTXSID")
    new.table[[data.list[["DTXSID"]]]]
  } else rep(NA_character_, nrow(new.table))
  
  input_cichem <- if ("CICHEM" %in% names(data.list)) {
    used_data_list_keys <- c(used_data_list_keys, "CICHEM")
    new.table[[data.list[["CICHEM"]]]]
  } else rep(NA_character_, nrow(new.table))
  
  input_names <- if ("Compound" %in% names(data.list)) {
    used_data_list_keys <- c(used_data_list_keys, "Compound")
    col_val <- tryCatch(
      new.table[[data.list[["Compound"]]]],
      error = function(e) NULL
    )
    if (is.null(col_val) || length(col_val) == 0) {
      rep(NA_character_, nrow(new.table))
    } else {
      as.character(col_val)
    }
  } else rep(NA_character_, nrow(new.table))
  
  input_formula <- if ("Formula" %in% names(data.list)) {
    used_data_list_keys <- c(used_data_list_keys, "Formula")
    new.table[[data.list[["Formula"]]]]
  } else rep(NA_character_, nrow(new.table))
  
  input_smiles <- if ("SMILES.desalt" %in% names(data.list)) {
    used_data_list_keys <- c(used_data_list_keys, "SMILES.desalt")
    new.table[[data.list[["SMILES.desalt"]]]]
  } else rep(NA_character_, nrow(new.table))
  
  # Use get_chem_id to identify which chemicals already exist (vectorized lookup)
  # Try CAS first (fastest)
  found_chems <- get_chem_id(chem.cas = input_cas)
  
  # For those not found by CAS, try DTXSID
  if (nrow(found_chems) < nrow(new.table)) {
    not_found_idx <- setdiff(1:nrow(new.table), found_chems$input_index)
    if (length(not_found_idx) > 0) {
      found_by_dtxsid <- get_chem_id(dtxsid = input_dtxsid[not_found_idx])
      if (nrow(found_by_dtxsid) > 0) {
        # Adjust input_index to match original row numbers
        found_by_dtxsid$input_index <- not_found_idx[found_by_dtxsid$input_index]
        found_chems <- dplyr::bind_rows(found_chems, found_by_dtxsid)
      }
    }
  }
  
  # For those still not found, try cichem
  if (nrow(found_chems) < nrow(new.table)) {
    not_found_idx <- setdiff(1:nrow(new.table), found_chems$input_index)
    if (length(not_found_idx) > 0) {
      found_by_cichem <- get_chem_id(cichem = input_cichem[not_found_idx])
      if (nrow(found_by_cichem) > 0) {
        found_by_cichem$input_index <- not_found_idx[found_by_cichem$input_index]
        found_chems <- dplyr::bind_rows(found_chems, found_by_cichem)
      }
    }
  }
  
  # Identify new chemicals (those not found by any identifier)
  found_row_indices <- unique(found_chems$input_index)
  new_row_indices <- setdiff(1:nrow(new.table), found_row_indices)
  
  # Build metadata for ALL rows (both new and existing)
  row_metadata <- tibble::tibble(
    row_num = 1:nrow(new.table),
    chem_id = NA_integer_,
    ref_id = NA_integer_,
    reference = NA_character_,
    species = NA_character_
  )
  
  # Set chem_id for found chemicals
  if (nrow(found_chems) > 0) {
    for (i in 1:nrow(found_chems)) {
      row_idx <- found_chems$input_index[i]
      row_metadata$chem_id[row_idx] <- found_chems$chem_id[i]
    }
  }
  
  # BATCH ADD NEW CHEMICALS: Build all new chemical rows at once
  if (length(new_row_indices) > 0) {
    # Get next chem_id for new chemicals
    next_chem_id <- get_next_id(current.table$chemicals, "chem_id")
    
    # Create tibble of new chemicals all at once
    new_chemicals <- tibble::tibble(
      chem_id = seq(next_chem_id, next_chem_id + length(new_row_indices) - 1L),
      row_num = new_row_indices,
      cichem = if_else(is.na(input_cichem[new_row_indices]) | input_cichem[new_row_indices] == "", NA_character_, input_cichem[new_row_indices]),
      DTXSID = if_else(is.na(input_dtxsid[new_row_indices]) | input_dtxsid[new_row_indices] == "", NA_character_, input_dtxsid[new_row_indices]),
      CASRN = if_else(is.na(input_cas[new_row_indices]) | input_cas[new_row_indices] == "", NA_character_, input_cas[new_row_indices]),
      Formula = if_else(is.na(input_formula[new_row_indices]) | input_formula[new_row_indices] == "", NA_character_, input_formula[new_row_indices]),
      SMILES.desalt = if_else(is.na(input_smiles[new_row_indices]) | input_smiles[new_row_indices] == "", NA_character_, input_smiles[new_row_indices])
    )
    
    # Add all new chemicals in one batch
    current.table$chemicals <- dplyr::bind_rows(
      current.table$chemicals,
      new_chemicals |> dplyr::select(chem_id, cichem, DTXSID, CASRN, Formula, SMILES.desalt)
    )
    
    # DEDUPLICATE IDENTIFIERS: Set duplicates to NA for CASRN, DTXSID, and CICHEM
    # For each identifier column, find values that appear more than once and set all to NA
    for (id_col in c("CASRN", "DTXSID", "cichem")) {
      col_data <- current.table$chemicals[[id_col]]
      
      # Find non-NA values and their counts
      non_na_vals <- col_data[!is.na(col_data)]
      
      if (length(non_na_vals) > 0) {
        # Find which values appear more than once
        val_counts <- table(non_na_vals)
        duplicate_vals <- names(val_counts[val_counts > 1])
        
        # Set all instances of duplicate values to NA
        if (length(duplicate_vals) > 0 && !suppress.messages) {
          warning("add_chemtable_long: Found ", length(duplicate_vals), " duplicate ", id_col, 
                  " values in newly added chemicals. Setting all instances to NA to maintain uniqueness constraint.")
        }
        
        if (length(duplicate_vals) > 0) {
          current.table$chemicals[[id_col]][current.table$chemicals[[id_col]] %in% duplicate_vals] <- NA_character_
        }
      }
    }
    
    # Update row_metadata with new chemical IDs
    for (i in 1:nrow(new_chemicals)) {
      row_idx <- new_chemicals$row_num[i]
      row_metadata$chem_id[row_idx] <- new_chemicals$chem_id[i]
    }
    
    # BATCH ADD SYNONYMS: Add all new synonyms in one batch
    # Create compound names by indexing input_names with row_num
    # Ensure input_names has the correct length
    if (length(input_names) != nrow(new.table)) {
      input_names <- rep(NA_character_, nrow(new.table))
    }
    
    compound_names <- input_names[new_chemicals$row_num]
    
    # Safety check: ensure we got the right number of values
    if (length(compound_names) != nrow(new_chemicals)) {
      compound_names <- rep(NA_character_, nrow(new_chemicals))
    }
    
    # Create tibble and then filter/process
    new_synonyms_prep <- data.frame(
      chem_id = new_chemicals$chem_id,
      compound_name = compound_names,
      stringsAsFactors = FALSE
    )
    
    # Filter to non-empty compound names
    new_synonyms_prep <- new_synonyms_prep[!is.na(new_synonyms_prep$compound_name) & new_synonyms_prep$compound_name != "", ]
    
    if (nrow(new_synonyms_prep) > 0) {
      new_synonyms_list <- new_synonyms_prep |>
        dplyr::mutate(synonym_text = normalize_synonym(compound_name)) |>
        dplyr::filter(!is.na(synonym_text)) |>
        # Remove duplicates within this batch
        dplyr::distinct(chem_id, synonym_text) |>
        dplyr::select(synonym_text, chem_id_fk = chem_id)
    } else {
      new_synonyms_list <- data.frame(synonym_text = character(), chem_id_fk = integer())
    }
    
    # Filter out synonyms that already exist (shouldn't happen for new chems, but be safe)
    if (nrow(new_synonyms_list) > 0) {
      new_synonyms_list <- new_synonyms_list |>
        dplyr::anti_join(
          current.table$synonyms,
          by = c("synonym_text", "chem_id_fk")
        )
      
      if (nrow(new_synonyms_list) > 0) {
        current.table$synonyms <- dplyr::bind_rows(current.table$synonyms, new_synonyms_list)
      }
    }
  }
  
  # Add references and species for all rows (both new and existing)
  for (i in 1:nrow(row_metadata)) {
    row_idx <- row_metadata$row_num[i]
    
    # Get reference
    this.reference <- if (is.null(reference)) {
      if ("Reference" %in% names(data.list)) {
        used_data_list_keys <- c(used_data_list_keys, "Reference")
        val <- new.table[row_idx, data.list[["Reference"]]]
        if (length(val) > 0 && !is.na(val)) val else NA_character_
      } else NA_character_
    } else reference
    
    ref_result <- add_reference(current.table$refs, this.reference)
    current.table$refs <- ref_result$ref_list
    row_metadata$ref_id[i] <- ref_result$ref_id
    row_metadata$reference[i] <- this.reference
    
    # Get species
    this.species <- if (is.null(species)) {
      if ("Species" %in% names(data.list)) {
        used_data_list_keys <- c(used_data_list_keys, "Species")
        val <- new.table[row_idx, data.list[["Species"]]]
        if (length(val) > 0 && !is.na(val)) val else NA_character_
      } else NA_character_
    } else species
    row_metadata$species[i] <- this.species
  }

  # Remove rows with NA chem_id (no valid identifiers)
  row_metadata <- row_metadata |>
    dplyr::filter(!is.na(chem_id))
  
  # ADD SYNONYMS FOR ALL ROWS: Process compound names for both new and existing chemicals
  # Ensure input_names has the correct length
  if (length(input_names) != nrow(new.table)) {
    input_names <- rep(NA_character_, nrow(new.table))
  }
  
  # Extract compound names for all rows in row_metadata
  all_compound_names <- input_names[row_metadata$row_num]
  
  # Safety check: ensure we got the right number of values
  if (length(all_compound_names) != nrow(row_metadata)) {
    all_compound_names <- rep(NA_character_, nrow(row_metadata))
  }
  
  # Create dataframe with all compound names and their chem_ids
  all_synonyms_prep <- data.frame(
    chem_id = row_metadata$chem_id,
    compound_name = all_compound_names,
    stringsAsFactors = FALSE
  )
  
  # Filter to non-empty compound names
  all_synonyms_prep <- all_synonyms_prep[!is.na(all_synonyms_prep$compound_name) & all_synonyms_prep$compound_name != "", ]
  
  if (nrow(all_synonyms_prep) > 0) {
    all_synonyms_list <- all_synonyms_prep |>
      dplyr::mutate(synonym_text = normalize_synonym(compound_name)) |>
      dplyr::filter(!is.na(synonym_text)) |>
      # Remove duplicates within this batch
      dplyr::distinct(chem_id, synonym_text) |>
      dplyr::select(synonym_text, chem_id_fk = chem_id)
    
    # Filter out synonyms that already exist in the table
    if (nrow(all_synonyms_list) > 0) {
      all_synonyms_list <- all_synonyms_list |>
        dplyr::anti_join(
          current.table$synonyms,
          by = c("synonym_text", "chem_id_fk")
        )
      
      if (nrow(all_synonyms_list) > 0) {
        current.table$synonyms <- dplyr::bind_rows(current.table$synonyms, all_synonyms_list)
      }
    }
  }
  
  # Second pass: process by phys-chem parameter (vectorized)
  phys_chem_props <- c("MW", "logP", "logPwa", "logHenry", "logWSol", "logVP", 
                       "MP", "pKa_Donor", "pKa_Accept", "logMA", "Chemical.Class")
  
  physchem_added <- 0L
  physchem_ignored <- 0L
  
  for (prop in phys_chem_props) {
    if (prop %in% names(data.list)) {
      used_data_list_keys <- c(used_data_list_keys, prop)
      col_name <- data.list[[prop]]
      if (col_name %in% colnames(new.table)) {
        
        # Extract all values for this property
        new_prop_data <- tibble::tibble(
          row_num = row_metadata$row_num,
          chem_id_fk = row_metadata$chem_id,
          ref_id_fk = row_metadata$ref_id,
          property = prop,
          value = as.character(new.table[[col_name]][row_metadata$row_num]),  # Convert to character
          units = default_units[[prop]]
        ) %>%
          filter(!is.na(value) & value != "")
        
        # Track total extracted values for this property
        total_for_prop <- nrow(new_prop_data)
        
        if (nrow(new_prop_data) > 0) {
          # First, deduplicate within new_prop_data itself
          new_prop_data <- new_prop_data %>%
            distinct(chem_id_fk, ref_id_fk, property, value, .keep_all = TRUE)
          
          # Remove duplicates: same property, value, and reference from existing table
          new_prop_data <- new_prop_data %>%
            anti_join(
              current.table$chemprop %>%
                filter(property == prop) %>%
                select(chem_id_fk, ref_id_fk, property, value),
              by = c("chem_id_fk", "ref_id_fk", "property", "value")
            )
          
          if (nrow(new_prop_data) > 0) {
            # Special handling for Chemical.Class
            if (prop == "Chemical.Class") {
              # Get existing classes for these chemicals/refs
              existing_classes <- current.table$chemprop %>%
                filter(property == "Chemical.Class") %>%
                unite("chem_ref", chem_id_fk, ref_id_fk, value, sep = "|")
              
              # Remove duplicates
              new_prop_data <- new_prop_data %>%
                mutate(chem_ref_val = paste(chem_id_fk, ref_id_fk, value, sep = "|")) %>%
                filter(!(chem_ref_val %in% existing_classes$chem_ref)) %>%
                select(-chem_ref_val)
              
              ignored_for_prop <- total_for_prop - nrow(new_prop_data)
              
              if (nrow(new_prop_data) > 0) {
                current.table$chemprop <- bind_rows(current.table$chemprop, new_prop_data %>% select(-row_num))
                physchem_added <- physchem_added + nrow(new_prop_data)
                physchem_ignored <- physchem_ignored + ignored_for_prop
              } else {
                physchem_ignored <- physchem_ignored + ignored_for_prop
              }
            } else {
              # Standard properties
              existing_props <- current.table$chemprop %>%
                filter(property == prop) %>%
                pull(chem_id_fk)
              
              prop_to_add <- new_prop_data %>%
                filter(!(chem_id_fk %in% existing_props) | overwrite)
              
              # Count ignored for this property
              ignored_for_prop <- total_for_prop - nrow(prop_to_add)
              
              # If overwriting, remove old values first
              if (overwrite && nrow(prop_to_add) > 0) {
                chem_ids_to_update <- unique(prop_to_add$chem_id_fk)
                current.table$chemprop <- current.table$chemprop %>%
                  filter(!(property == prop & chem_id_fk %in% chem_ids_to_update))
              }
              
              # Format numeric values
              if (!(prop %in% c("pKa_Donor", "pKa_Accept", "SMILES.desalt", "Formula", "Chemical.Class"))) {
                prop_to_add <- prop_to_add %>%
                  mutate(value = as.character(signif(as.numeric(value), sig.fig)))
              }
              
              if (nrow(prop_to_add) > 0) {
                current.table$chemprop <- bind_rows(current.table$chemprop, prop_to_add %>% select(-row_num))
                physchem_added <- physchem_added + nrow(prop_to_add)
                physchem_ignored <- physchem_ignored + ignored_for_prop
              } else {
                physchem_ignored <- physchem_ignored + ignored_for_prop
              }
            }
          }
        }
      }
    }
  }
  
  if (!suppress.messages && (physchem_added > 0 || physchem_ignored > 0)) {
    cat("add_chemtable_long: physico-chemical properties -", physchem_added, "values added,", physchem_ignored, "values ignored.\n")
  }
  
  # Third pass: process in vitro properties (vectorized)
  invitro_props <- c("Clint", "Clint.pValue", "Funbound.plasma", "Fabs", "Fgut", 
                     "Fhep", "Rblood2plasma", "Caco2.Pab", "Foral")
  
  invitro_added <- 0L
  invitro_ignored <- 0L
  
  for (prop in invitro_props) {
    if (prop %in% names(data.list)) {
      used_data_list_keys <- c(used_data_list_keys, prop)
      col_name <- data.list[[prop]]
      if (col_name %in% colnames(new.table)) {
        
        # Extract all values for this property
        new_invitro_data <- tibble::tibble(
          row_num = row_metadata$row_num,
          chem_id_fk = row_metadata$chem_id,
          ref_id_fk = row_metadata$ref_id,
          species = row_metadata$species,
          parameter = prop,
          type = type,
          value = as.character(new.table[[col_name]][row_metadata$row_num]),  # Convert to character
          units = default_units[[prop]]
        ) %>%
          filter(!is.na(value) & value != "")
        
        # Track total extracted values for this property
        total_invitro_for_prop <- nrow(new_invitro_data)
        
        if (nrow(new_invitro_data) > 0) {
          # First, deduplicate within new_invitro_data itself
          new_invitro_data <- new_invitro_data %>%
            distinct(chem_id_fk, ref_id_fk, parameter, value, species, .keep_all = TRUE)
          
          # Remove duplicates: same parameter, value, reference, and species from existing table
          new_invitro_data <- new_invitro_data %>%
            anti_join(
              current.table$invitrotk %>%
                filter(parameter == prop) %>%
                select(chem_id_fk, ref_id_fk, parameter, value, species),
              by = c("chem_id_fk", "ref_id_fk", "parameter", "value", "species")
            )
          
          # Track ignored for this property
          ignored_invitro_for_prop <- total_invitro_for_prop - nrow(new_invitro_data)
          
          if (nrow(new_invitro_data) > 0) {
            # Format numeric values
            # Skip conversion for parameters that can contain comma-separated distributions:
            # Funbound.plasma, Clint, and Caco2.Pab can be [median], [median,lower95,upper95], or [median,lower95,upper95,pvalue]
            if (!(prop %in% c("pKa_Donor", "pKa_Accept", "SMILES.desalt", "Formula", "Caco2.Pab", "Funbound.plasma", "Clint"))) {
              new_invitro_data <- new_invitro_data %>%
                mutate(value = as.character(signif(as.numeric(value), sig.fig)))
            }
            
            current.table$invitrotk <- bind_rows(
              current.table$invitrotk, 
              new_invitro_data %>% select(-row_num)
            )
            invitro_added <- invitro_added + nrow(new_invitro_data)
            invitro_ignored <- invitro_ignored + ignored_invitro_for_prop
          } else {
            invitro_ignored <- invitro_ignored + ignored_invitro_for_prop
          }
        }
      }
    }
  }
  
  if (!suppress.messages && (invitro_added > 0 || invitro_ignored > 0)) {
    cat("add_chemtable_long: in vitro properties -", invitro_added, "values added,", invitro_ignored, "values ignored.\n")
  }
  
  # Convert to tibbles and ensure consistent structure
  current.table$chemicals <- as_tibble(current.table$chemicals)
  current.table$synonyms <- as_tibble(current.table$synonyms)
  current.table$chemprop <- as_tibble(current.table$chemprop)
  current.table$refs <- as_tibble(current.table$refs)
  current.table$invitrotk <- as_tibble(current.table$invitrotk)
  
  # After the synonym handling pass, add identifier updates for existing chemicals
  
  for (i in seq_len(nrow(row_metadata))) {
    if (is.na(row_metadata$chem_id[i])) next
    
    chem_id <- row_metadata$chem_id[i]
    
    # Get identifiers for this row
    this.cas <- if ("CAS" %in% names(data.list)) {
      val <- new.table[row_metadata$row_num[i], data.list[["CAS"]]]
      if (length(val) > 0 && !is.na(val) && val != "") val else NA_character_
    } else NA_character_
    
    this.dtxsid <- if ("DTXSID" %in% names(data.list)) {
      val <- new.table[row_metadata$row_num[i], data.list[["DTXSID"]]]
      if (length(val) > 0 && !is.na(val) && val != "") val else NA_character_
    } else NA_character_
    
    this.cichem <- if ("CICHEM" %in% names(data.list)) {
      val <- new.table[row_metadata$row_num[i], data.list[["CICHEM"]]]
      if (length(val) > 0 && !is.na(val) && val != "") val else NA_character_
    } else NA_character_
    
    # Update missing CAS
    if (!is.na(this.cas) && this.cas != "") {
      existing_cas <- current.table$chemicals %>%
        filter(chem_id == !!chem_id) %>%
        pull(CASRN)
      
      if (length(existing_cas) > 0 && (is.na(existing_cas[1]) || trimws(existing_cas[1]) == "")) {
        current.table$chemicals <- current.table$chemicals %>%
          mutate(CASRN = if_else(chem_id == !!chem_id, as.character(!!this.cas), CASRN))
      }
    }
    
    # Update missing DTXSID
    if (!is.na(this.dtxsid) && this.dtxsid != "") {
      existing_dtxsid <- current.table$chemicals %>%
        filter(chem_id == !!chem_id) %>%
        pull(DTXSID)
      
      if (length(existing_dtxsid) > 0 && (is.na(existing_dtxsid[1]) || trimws(existing_dtxsid[1]) == "")) {
        current.table$chemicals <- current.table$chemicals %>%
          mutate(DTXSID = if_else(chem_id == !!chem_id, as.character(!!this.dtxsid), DTXSID))
      }
    }
    
    # Update missing CICHEM
    if (!is.na(this.cichem) && this.cichem != "") {
      existing_cichem <- current.table$chemicals %>%
        filter(chem_id == !!chem_id) %>%
        pull(cichem)
      
      if (length(existing_cichem) > 0 && (is.na(existing_cichem[1]) || trimws(existing_cichem[1]) == "")) {
        current.table$chemicals <- current.table$chemicals %>%
          mutate(cichem = if_else(chem_id == !!chem_id, as.character(!!this.cichem), cichem))
      }
    }
  }
  
  # FINAL DEDUPLICATION: Ensure no duplicate identifiers remain in the entire table
  # For each identifier column, find values that appear more than once and set all to NA
  for (id_col in c("CASRN", "DTXSID", "cichem")) {
    col_data <- current.table$chemicals[[id_col]]
    
    # Find non-NA values and their counts
    non_na_vals <- col_data[!is.na(col_data)]
    
    if (length(non_na_vals) > 0) {
      # Find which values appear more than once
      val_counts <- table(non_na_vals)
      duplicate_vals <- names(val_counts[val_counts > 1])
      
      # Set all instances of duplicate values to NA
      if (length(duplicate_vals) > 0 && !suppress.messages) {
        warning("add_chemtable_long: Final deduplication found ", length(duplicate_vals), 
                " duplicate ", id_col, " values in table. Setting all instances to NA to maintain uniqueness constraint.")
      }
      
      if (length(duplicate_vals) > 0) {
        current.table$chemicals[[id_col]][current.table$chemicals[[id_col]] %in% duplicate_vals] <- NA_character_
      }
    }
  }

  # Report changes at the end of function
  final_counts <- list(
    chemicals = nrow(current.table$chemicals),
    chemprop = nrow(current.table$chemprop),
    invitrotk = nrow(current.table$invitrotk)
  )
  
  if (!suppress.messages) {
    chemical_change <- final_counts$chemicals - initial_counts$chemicals
    chemprop_change <- final_counts$chemprop - initial_counts$chemprop
    invitrotk_change <- final_counts$invitrotk - initial_counts$invitrotk
    
    if (chemical_change != 0 || chemprop_change != 0 || invitrotk_change != 0) {
      cat("add_chemtable_long: Table changes -")
      if (chemical_change != 0) cat(" chemicals: ", initial_counts$chemicals, " → ", final_counts$chemicals, " (+", chemical_change, ")", sep = "")
      if (chemprop_change != 0) cat(" chemprop: ", initial_counts$chemprop, " → ", final_counts$chemprop, " (+", chemprop_change, ")", sep = "")
      if (invitrotk_change != 0) cat(" invitrotk: ", initial_counts$invitrotk, " → ", final_counts$invitrotk, " (+", invitrotk_change, ")", sep = "")
      cat("\n")
    }
  }
  
  # Check for unused keys in data.list
  all_data_list_keys <- names(data.list)
  unused_keys <- setdiff(all_data_list_keys, unique(used_data_list_keys))
  
  if (length(unused_keys) > 0) {
    warning("add_chemtable_long: The following entries in 'data.list' were not used: ", 
            paste(unused_keys, collapse = ", "))
  }

  # FINAL CLEANUP: Remove any NA values and duplicates from chemprop and invitrotk
  # Remove rows with NA values in the value column
  current.table$chemprop <- current.table$chemprop %>%
    filter(!is.na(value) & value != "") %>%
    distinct(chem_id_fk, property, value, ref_id_fk, .keep_all = TRUE) %>%
    as_tibble()
  
  current.table$invitrotk <- current.table$invitrotk %>%
    filter(!is.na(value) & value != "") %>%
    distinct(chem_id_fk, ref_id_fk, parameter, value, species, .keep_all = TRUE) %>%
    as_tibble()

  return(current.table)
}