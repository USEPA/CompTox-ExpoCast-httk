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
CAS.checksum <- function(CAS.string) {
  test.num <- 0
  multiplier <- 1
  if (is.factor(CAS.string)) {
    CAS.string <- as.character(CAS.string)
  }
  for (i in (nchar(CAS.string) - 2):1) {
    if (!is.na(suppressWarnings(as.numeric(substr(CAS.string, i, i))))) {
      test.num <- test.num +
        suppressWarnings(as.numeric(substr(CAS.string, i, i))) * multiplier
      multiplier <- multiplier + 1
    }
  }
  if (
    is.na(
      test.num %% 10 ==
        suppressWarnings(as.numeric(substr(
          CAS.string,
          nchar(CAS.string),
          nchar(CAS.string)
        )))
    )
  ) {
    return(F)
  }
  return(
    test.num %% 10 ==
      suppressWarnings(as.numeric(substr(
        CAS.string,
        nchar(CAS.string),
        nchar(CAS.string)
      )))
  )
}

# Validate chemical identifiers with appropriate checksums and formats
validate_chem_ids <- function(cichem_id = NULL, dtxsid = NULL, casrn = NULL) {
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
validate_chem_ids_vec <- function(
  data,
  cichem_col = NULL,
  dtxsid_col = NULL,
  casrn_col = NULL
) {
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

# Helper function to capitalize species name properly (first letter only)
capitalize_species <- function(species_text) {
  if (is.na(species_text) || species_text == "") {
    return(species_text)
  }
  # Capitalize first letter, lowercase the rest
  paste0(
    toupper(substr(species_text, 1, 1)),
    tolower(substr(species_text, 2, nchar(species_text)))
  )
}

# Helper function to check if text is a DTXSID
is_dtxsid <- function(text) {
  if (is.na(text) || text == "") {
    return(FALSE)
  }
  regexpr("^DTXSID", as.character(text)) != -1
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
#' @param type This is a character string indicating whether the data are "measured" or "predicted". This is used to populate the "type" column in the invitrotk table. Default is "measured".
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
#' @examples
#' library(httk)
# Number of chemicals distributed with the package:
#' num.chems <- length(get_cheminfo())
#'
#' fake <- data.frame(Compound="Tester",
#'                    CASRN="222-11-7",
#'                    DTXSID="DTXSID111222",
#'                    MW=200,
#'                    logP=3.5,
#'                    pKa_Donor=" ",
#'                    pKa_Accept=" ",
#'                    Fup=0.1,
#'                    Clint=0.1,
#'                    Clint.pValue=0.001,stringsAsFactors=FALSE)
#'
#' chem.physical_and_invitro.data <- add_chemtable(
#'   fake,
#'   current.table=chem.physical_and_invitro.data,
#'   data.list=list(
#'     Compound="Compound",
#'     CAS="CASRN",
#'     DTXSID="DTXSID",
#'     MW="MW",
#'     logP="logP",
#'     pKa_Donor="pKa_Donor",
#'     pKa_Accept="pKa_Accept",
#'     Funbound.plasma="Fup",
#'     Clint="Clint",
#'     Clint.pValue="Clint.pValue"),
#'   species="Human",
#'   reference="Fake")
#'
#' calc_css(chem.name="Tester")
#'\donttest{
#' load_sipes2017()
#'
#' # We should have the ADMet Predicted chemicals from Sipes et al. (2017),
#' # this one is a good test since the logP is nearly 10!
#' calc_css(chem.cas="26040-51-7")
#'
#' #Let's see how many chemicals we have now with the Sipes (2017) data loaded)=:
#' length(get_cheminfo())
#'
#' #Now let's reset
#' reset_httk()
#'
#' # We should be back to our original number:
#' num.chems == length(get_cheminfo())
#'
#' # Now add chemicals A, B, and C:
#' my.new.data <- as.data.frame(c("A","B","C"),stringsAsFactors=FALSE)
#' my.new.data <- cbind(my.new.data,as.data.frame(c(
#'                      "111-11-2","222-22-0","333-33-5"),
#'                      stringsAsFactors=FALSE))
#' my.new.data <- cbind(my.new.data,as.data.frame(c("DTXSID1","DTXSID2","DTXSID3"),
#'                     stringsAsFactors=FALSE))
#' my.new.data <- cbind(my.new.data,as.data.frame(c(200,200,200)))
#' my.new.data <- cbind(my.new.data,as.data.frame(c(2,3,4)))
#' my.new.data <- cbind(my.new.data,as.data.frame(c(" ",2," ")))
#' my.new.data <- cbind(my.new.data,as.data.frame(c(" "," "," ")))
#' my.new.data <- cbind(my.new.data,as.data.frame(c(0.01,0.02,0.3)))
#' my.new.data <- cbind(my.new.data,as.data.frame(c(0,10,100)))
#' colnames(my.new.data) <- c("Name",
#'                           "CASRN",
#'                           "DTXSID",
#'                           "MW",
#'                           "LogP",
#'                           "pKa_Donor",
#'                           "pKa_Accept",
#'                           "Fup",
#'                           "CLint")
#'
#' chem.physical_and_invitro.data <- add_chemtable(my.new.data,
#'                                   current.table=
#'                                     chem.physical_and_invitro.data,
#'                                   data.list=list(
#'                                   Compound="Name",
#'                                   CAS="CASRN",
#'                                   DTXSID="DTXSID",
#'                                   MW="MW",
#'                                   logP="LogP",
#'                                   pKa_Donor="pKa_Donor",
#'                                   pKa_Accept="pKa_Accept",
#'                                   Funbound.plasma="Fup",
#'                                   Clint="CLint"),
#'                                   species="Human",
#'                                   reference="MyPaper 2015")
#' parameterize_steadystate(chem.name="C")
#' calc_css(chem.name="B")
#'
#' # Initialize a column describing proton donors ("acids")
#' my.new.data$pka.a <- NA
#' # set chemical C to an acid (pKa_donor = 5):
#' my.new.data[my.new.data$Name=="C","pka.a"] <- "5"
#' chem.physical_and_invitro.data <- add_chemtable(my.new.data,
#'                                   current.table=
#'                                     chem.physical_and_invitro.data,
#'                                  data.list=list(
#'                                  Compound="Name",
#'                                  CAS="CASRN",
#'                                  DTXSID="DTXSID",
#'                                  pKa_Donor="pka.a"),
#'                                  species="Human",
#'                                  reference="MyPaper 2015")
#'
#' # Note Rblood2plasma and hepatic bioavailability change (relative to above):
#' parameterize_steadystate(chem.name="C")
#'
#' # Initialize a column describing proton acceptors ("bases")
#' my.new.data$pka.b <- NA
#' # set chemical B to a base with multiple pka's (pKa_accept = 7 and 8):
#' my.new.data[my.new.data$Name=="B","pka.b"] <- "7;8"
#' chem.physical_and_invitro.data <- add_chemtable(my.new.data,
#'                                   current.table=
#'                                     chem.physical_and_invitro.data,
#'                                  data.list=list(
#'                                  Compound="Name",
#'                                  CAS="CASRN",
#'                                  DTXSID="DTXSID",
#'                                  pKa_Accept="pka.b"),
#'                                  species="Human",
#'                                  reference="MyPaper 2015")
#' # Note that average and max change (relative to above):
#' calc_css(chem.name="B")
#' }
#' @export add_chemtable
#'
add_chemtable <- function(
  new.table,
  data.list,
  current.table = NULL, # Note: now a list, kept for API compatibility
  reference = NULL,
  species = NULL,
  overwrite = FALSE,
  sig.fig = 4,
  clint.pvalue.threshold = 0.05,
  allow.na = FALSE,
  suppress.messages = FALSE,
  type = "measured"
) {
  #R CMD CHECK throws notes about "no visible binding for global variable", for
  #each time a data.table column name is used without quotes. To appease R CMD
  #CHECK, a variable has to be created for each of these column names and set to
  #NULL. Note that within the data.table, these variables will not be NULL! 
  .combo_id <- cas <- dtxsid <- chem_id <- NULL
  #End R CMD CHECK appeasement.

  # Convert tibbles to data.frame and get dimensions
  new.table <- as.data.frame(new.table)

  # Report dimensions of input table
  if (!suppress.messages) {
    cat(
      "add_chemtable: Processing",
      nrow(new.table),
      "chemicals with",
      length(data.list),
      "items in data.list.\n"
    )
  }

  # Handle empty input table
  # NOTE: this guard also protects several sapply()-into-dplyr::mutate()/
  # dplyr::filter() calls further down (e.g. the synonym/species-normalizing
  # blocks) from an empty-input fragility: sapply() returns list() (not a
  # zero-length atomic vector) when applied to a zero-length input, which
  # breaks dplyr::filter()/mutate() with errors like "must be a logical
  # vector, not an empty list". Do not remove this early return without
  # separately hardening those downstream sapply() calls (e.g. via vapply()).
  if (nrow(new.table) == 0) {
    if (!suppress.messages) {
      cat("add_chemtable: No chemicals to process (empty table).\n")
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
          synonym_formal = character(),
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
    Clint.pValue = "unitless",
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

  ## R CMD check errors ##
  chem_id <- NULL
  chem_id_dtx <- NULL
  chem_id_cas <- NULL
  chem_id_cichem <- NULL
  synonym_text <- NULL
  cichem <- NULL
  DTXSID <- NULL
  CASRN <- NULL
  Formula <- NULL
  SMILES.desalt <- NULL
  row_idx <- NULL
  row_indices <- NULL
  new_chem_id <- NULL
  compound <- NULL
  is_dtxsid_flag <- NULL
  prop_value <- NULL
  value <- NULL
  property <- NULL
  value_numeric <- NULL
  ref_id <- NULL
  chem_id_fk <- NULL
  ref_id_fk <- NULL
  parameter <- NULL
  cas_value <- NULL
  input_index <- NULL
  dtxsid_value <- NULL
  ## End R CMD check errors ##

  # Validate chemical identifiers early
  if (!is.null(new.table)) {
    cichem_col <- if ("CICHEM" %in% names(data.list)) {
      data.list[["CICHEM"]]
    } else {
      NULL
    }
    dtxsid_col <- if ("DTXSID" %in% names(data.list)) {
      data.list[["DTXSID"]]
    } else {
      NULL
    }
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
        synonym_formal = character(),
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

  # Ensure refs table is properly structured (defensive repair)
  if (!is.null(current.table$refs)) {
    if (!is.data.frame(current.table$refs)) {
      # If refs is not a data frame, reinitialize it
      current.table$refs <- tibble::tibble(
        ref_id = integer(),
        reference = character(),
        pmid = character(),
        doi = character()
      )
    } else {
      # Ensure it's a tibble and has required columns
      if (!inherits(current.table$refs, "tbl_df")) {
        current.table$refs <- tibble::as_tibble(current.table$refs)
      }
      # Add missing columns if needed
      if (!"ref_id" %in% names(current.table$refs)) {
        current.table$refs$ref_id <- NA_integer_
      }
      if (!"reference" %in% names(current.table$refs)) {
        current.table$refs$reference <- NA_character_
      }
      if (!"pmid" %in% names(current.table$refs)) {
        current.table$refs$pmid <- NA_character_
      }
      if (!"doi" %in% names(current.table$refs)) {
        current.table$refs$doi <- NA_character_
      }
    }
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
  exceptions <- c(
    "Clint.pValue",
    "logP",
    "logPwa",
    "logMA",
    "logHenry",
    "logWSol",
    "logVP",
    "MP",
    "MW",
    "CAS",
    "CASRN",
    "CAS.Checksum",
    "pKa_Donor",
    "pKa_Accept",
    "SMILES.desalt",
    "DTXSID",
    "Formula",
    "Caco2.Pab"
  )

  # Verify required parameters
  if (is.null(reference) & !("Reference" %in% names(data.list))) {
    stop(
      "Either argument 'reference' must be set for whole table or 'Reference' must be in 'data.list'."
    )
  }

  if (!is.null(reference) & ("Reference" %in% names(data.list))) {
    stop("Reference cannot be specified by both 'reference=' and 'data.list'.")
  }

  if (!is.null(species) & ("Species" %in% names(data.list))) {
    stop("Species cannot be specified by both 'species=' and 'data.list'.")
  }

  # Verify at least one chemical identifier is provided
  has_cas <- ("CAS" %in% names(data.list)) || ("CASRN" %in% names(data.list))
  has_dtxsid <- "DTXSID" %in% names(data.list)
  has_cichem <- "CICHEM" %in% names(data.list)

  if (!has_cas && !has_dtxsid && !has_cichem) {
    stop(
      "At least one of 'CAS', 'CASRN', 'DTXSID', or 'CICHEM' must be in 'data.list'."
    )
  }

  # Validate that all columns referenced in data.list actually exist in new.table
  missing_cols <- character()
  for (key in names(data.list)) {
    col_name <- data.list[[key]]
    if (!col_name %in% colnames(new.table)) {
      missing_cols <- c(missing_cols, key)
    }
  }
  if (length(missing_cols) > 0) {
    stop(
      "The following columns specified in data.list do not exist in new.table: ",
      paste(missing_cols, collapse = ", "),
      " (expected columns: ",
      paste(data.list[missing_cols], collapse = ", "),
      ")"
    )
  }

  # Normalize CAS column name in data.list
  if ("CASRN" %in% names(data.list) & !("CAS" %in% names(data.list))) {
    names(data.list)[names(data.list) == "CASRN"] <- "CAS"
  }

  # Normalize Papp to Caco2.Pab in data.list
  if ("Papp" %in% names(data.list) && !("Caco2.Pab" %in% names(data.list))) {
    names(data.list)[names(data.list) == "Papp"] <- "Caco2.Pab"
  }

  # Normalize Clint.pvalue to Clint.pValue (case-sensitive match)
  if (
    "Clint.pvalue" %in%
      names(data.list) &&
      !("Clint.pValue" %in% names(data.list))
  ) {
    names(data.list)[names(data.list) == "Clint.pvalue"] <- "Clint.pValue"
  }

  # Initialize chem.physical_and_invitro.data in local scope
  # This ensures get_chem_id() finds the correct data table
  # Always set it to the current table (passed in or initialized above)
  chem.physical_and_invitro.data <- current.table

  # Helper function to get next ID
  get_next_id <- function(df, id_col) {
    if (nrow(df) == 0) {
      return(1L)
    }
    return(max(df[[id_col]], na.rm = TRUE) + 1L)
  }

  # Helper function to null out identifier values that would otherwise be
  # assigned to more than one distinct chem_id. The only valid duplicate
  # value for CICHEM, DTXSID, or CASRN is NA -- if the same non-NA value
  # would end up on two different chemicals, both occurrences are replaced
  # with NA rather than allowing the duplicate to persist.
  denullify_shared_ids <- function(id_tbl, id_col, group_col) {
    ## R CMD check errors ##
    .data <- n <- NULL
    ## End R CMD check errors ##

    dup_values <- id_tbl %>%
      dplyr::filter(!is.na(.data[[id_col]])) %>%
      dplyr::distinct(.data[[group_col]], .data[[id_col]]) %>%
      dplyr::count(.data[[id_col]]) %>%
      dplyr::filter(n > 1) %>%
      dplyr::pull(.data[[id_col]])

    if (length(dup_values) > 0) {
      warning(
        "add_chemtable: The following ",
        id_col,
        " value(s) were associated with more than one distinct chemical ",
        "and have been set to NA to avoid duplicate identifiers: ",
        paste(dup_values, collapse = ", ")
      )
      id_tbl[[id_col]][id_tbl[[id_col]] %in% dup_values] <- NA_character_
    }

    id_tbl
  }

  # Vectorized lookup for CAS numbers using semi_join for efficiency
  get_chem_ids_by_cas <- function(cas_vec) {
    ## R CMD check errors ##
    cas_value <- NULL
    input_index <- NULL
    ## End R CMD check errors ##

    if (all(is.na(cas_vec))) {
      return(tibble::tibble(
        input_index = 1:length(cas_vec),
        chem_id = NA_integer_
      ))
    }

    query_tbl <- tibble::tibble(
      input_index = 1:length(cas_vec),
      cas_value = cas_vec
    )

    # Split into queried (non-NA) and unqueried (NA) rows
    queried <- query_tbl %>%
      dplyr::filter(!is.na(cas_value))

    unqueried_idx <- query_tbl %>%
      dplyr::anti_join(queried, by = "input_index") %>%
      dplyr::mutate(chem_id = NA_integer_) %>%
      dplyr::select(input_index, chem_id)

    if (nrow(queried) == 0) {
      return(unqueried_idx)
    }

    # Use semi_join to find matches, then left_join to get chem_id
    matched <- queried %>%
      dplyr::semi_join(
        current.table$chemicals %>% dplyr::select(CASRN),
        by = c("cas_value" = "CASRN")
      ) %>%
      dplyr::left_join(
        current.table$chemicals %>% dplyr::select(chem_id, CASRN),
        by = c("cas_value" = "CASRN")
      ) %>%
      dplyr::select(input_index, chem_id)

    unmatched <- queried %>%
      dplyr::anti_join(matched, by = "input_index") %>%
      dplyr::mutate(chem_id = NA_integer_) %>%
      dplyr::select(input_index, chem_id)

    # Combine all results (matched, unmatched from query, and NA inputs)
    dplyr::bind_rows(matched, unmatched, unqueried_idx) %>%
      dplyr::arrange(input_index)
  }

  # Vectorized lookup for DTXSID using semi_join for efficiency
  get_chem_ids_by_dtxsid <- function(dtxsid_vec) {
    ## R CMD check errors ##
    dtxsid_value <- NULL
    input_index <- NULL
    ## End R CMD check errors ##

    if (all(is.na(dtxsid_vec))) {
      return(tibble::tibble(
        input_index = 1:length(dtxsid_vec),
        chem_id = NA_integer_
      ))
    }

    query_tbl <- tibble::tibble(
      input_index = 1:length(dtxsid_vec),
      dtxsid_value = toupper(trimws(dtxsid_vec))
    )

    # Split into queried (non-NA) and unqueried (NA) rows
    queried <- query_tbl %>%
      dplyr::filter(!is.na(dtxsid_value))

    unqueried_idx <- query_tbl %>%
      dplyr::anti_join(queried, by = "input_index") %>%
      dplyr::mutate(chem_id = NA_integer_) %>%
      dplyr::select(input_index, chem_id)

    if (nrow(queried) == 0) {
      return(unqueried_idx)
    }

    # Use semi_join to find matches, then left_join to get chem_id
    matched <- queried %>%
      dplyr::semi_join(
        current.table$chemicals %>% dplyr::select(DTXSID),
        by = c("dtxsid_value" = "DTXSID")
      ) %>%
      dplyr::left_join(
        current.table$chemicals %>% dplyr::select(chem_id, DTXSID),
        by = c("dtxsid_value" = "DTXSID")
      ) %>%
      dplyr::select(input_index, chem_id)

    unmatched <- queried %>%
      dplyr::anti_join(matched, by = "input_index") %>%
      dplyr::mutate(chem_id = NA_integer_) %>%
      dplyr::select(input_index, chem_id)

    # Combine all results (matched, unmatched from query, and NA inputs)
    dplyr::bind_rows(matched, unmatched, unqueried_idx) %>%
      dplyr::arrange(input_index)
  }

  # Vectorized lookup for CICHEM using semi_join for efficiency
  get_chem_ids_by_cichem <- function(cichem_vec) {
    ## R CMD check errors ##
    cichem_value <- NULL
    input_index <- NULL
    ## End R CMD check errors ##

    if (all(is.na(cichem_vec))) {
      return(tibble::tibble(
        input_index = 1:length(cichem_vec),
        chem_id = NA_integer_
      ))
    }

    query_tbl <- tibble::tibble(
      input_index = 1:length(cichem_vec),
      cichem_value = toupper(trimws(cichem_vec))
    )

    # Split into queried (non-NA) and unqueried (NA) rows
    queried <- query_tbl %>%
      dplyr::filter(!is.na(cichem_value))

    unqueried_idx <- query_tbl %>%
      dplyr::anti_join(queried, by = "input_index") %>%
      dplyr::mutate(chem_id = NA_integer_) %>%
      dplyr::select(input_index, chem_id)

    if (nrow(queried) == 0) {
      return(unqueried_idx)
    }

    # Use semi_join to find matches, then left_join to get chem_id
    matched <- queried %>%
      dplyr::semi_join(
        current.table$chemicals %>% dplyr::select(cichem),
        by = c("cichem_value" = "cichem")
      ) %>%
      dplyr::left_join(
        current.table$chemicals %>% dplyr::select(chem_id, cichem),
        by = c("cichem_value" = "cichem")
      ) %>%
      dplyr::select(input_index, chem_id)

    unmatched <- queried %>%
      dplyr::anti_join(matched, by = "input_index") %>%
      dplyr::mutate(chem_id = NA_integer_) %>%
      dplyr::select(input_index, chem_id)

    # Combine all results (matched, unmatched from query, and NA inputs)
    dplyr::bind_rows(matched, unmatched, unqueried_idx) %>%
      dplyr::arrange(input_index)
  }

  # Helper function to add or retrieve reference
  add_reference <- function(
    ref_list,
    reference_text,
    pmid = NA_character_,
    doi = NA_character_
  ) {
    ## R CMD check errors ##
    .data <- NULL
    ## End R CMD check errors ##

    # Early exit for invalid input
    if (
      is.na(reference_text) || reference_text == "" || is.null(reference_text)
    ) {
      return(list(ref_list = ref_list, ref_id = NA_integer_))
    }

    # Convert to tibble if needed (defensive conversion)
    if (!is.data.frame(ref_list)) {
      # If it's not a data frame at all, initialize empty refs table
      ref_list <- tibble::tibble(
        ref_id = integer(),
        reference = character(),
        pmid = character(),
        doi = character()
      )
    } else {
      # Ensure it's a tibble with correct structure
      ref_list <- tibble::as_tibble(ref_list)
      # Check that required columns exist
      if (!all(c("ref_id", "reference") %in% names(ref_list))) {
        ref_list <- tibble::tibble(
          ref_id = integer(),
          reference = character(),
          pmid = character(),
          doi = character()
        )
      }
    }

    # Check if reference already exists (with explicit error handling)
    tryCatch(
      {
        # Use filter safely with explicit column selection
        existing <- ref_list %>%
          dplyr::filter(.data$reference == !!reference_text)

        # Verify result is a proper data frame with at least one row
        if (is.data.frame(existing) && nrow(existing) > 0) {
          ref_id_val <- existing$ref_id[1]
          if (!is.na(ref_id_val)) {
            return(list(ref_list = ref_list, ref_id = ref_id_val))
          }
        }
      },
      error = function(e) {
        # If filter fails, return NA_integer_
        return(list(ref_list = ref_list, ref_id = NA_integer_))
      }
    )

    # Add new reference
    new_ref_id <- get_next_id(ref_list, "ref_id")
    new_ref <- tibble::tibble(
      ref_id = new_ref_id,
      reference = reference_text,
      pmid = pmid,
      doi = doi
    )
    list(ref_list = dplyr::bind_rows(ref_list, new_ref), ref_id = new_ref_id)
  }

  # DO VECTORIZED LOOKUPS AND MATCHING UPFRONT
  # Extract vectors of identifiers and names from all rows
  cas_vec <- if ("CAS" %in% names(data.list)) {
    used_data_list_keys <- c(used_data_list_keys, "CAS")
    col_name <- data.list[["CAS"]]
    if (col_name %in% colnames(new.table)) {
      new.table[[col_name]]
    } else {
      rep(NA_character_, nrow(new.table))
    }
  } else {
    rep(NA_character_, nrow(new.table))
  }

  dtxsid_vec <- if ("DTXSID" %in% names(data.list)) {
    used_data_list_keys <- c(used_data_list_keys, "DTXSID")
    col_name <- data.list[["DTXSID"]]
    if (col_name %in% colnames(new.table)) {
      new.table[[col_name]]
    } else {
      rep(NA_character_, nrow(new.table))
    }
  } else {
    rep(NA_character_, nrow(new.table))
  }

  cichem_vec <- if ("CICHEM" %in% names(data.list)) {
    used_data_list_keys <- c(used_data_list_keys, "CICHEM")
    col_name <- data.list[["CICHEM"]]
    if (col_name %in% colnames(new.table)) {
      new.table[[col_name]]
    } else {
      rep(NA_character_, nrow(new.table))
    }
  } else {
    rep(NA_character_, nrow(new.table))
  }

  compound_vec <- if ("Compound" %in% names(data.list)) {
    used_data_list_keys <- c(used_data_list_keys, "Compound")
    col_name <- data.list[["Compound"]]
    if (col_name %in% colnames(new.table)) {
      as.character(new.table[[col_name]])
    } else {
      rep(NA_character_, nrow(new.table))
    }
  } else {
    rep(NA_character_, nrow(new.table))
  }

  formula_vec <- if ("Formula" %in% names(data.list)) {
    used_data_list_keys <- c(used_data_list_keys, "Formula")
    col_name <- data.list[["Formula"]]
    if (col_name %in% colnames(new.table)) {
      new.table[[col_name]]
    } else {
      rep(NA_character_, nrow(new.table))
    }
  } else {
    rep(NA_character_, nrow(new.table))
  }

  smiles_vec <- if ("SMILES.desalt" %in% names(data.list)) {
    used_data_list_keys <- c(used_data_list_keys, "SMILES.desalt")
    col_name <- data.list[["SMILES.desalt"]]
    if (col_name %in% colnames(new.table)) {
      new.table[[col_name]]
    } else {
      rep(NA_character_, nrow(new.table))
    }
  } else {
    rep(NA_character_, nrow(new.table))
  }

  # Do vectorized lookups (only if identifiers are provided)
  lookup_cas <- if ("CAS" %in% names(data.list)) {
    get_chem_ids_by_cas(cas_vec)
  } else {
    NULL
  }

  lookup_dtxsid <- if ("DTXSID" %in% names(data.list)) {
    get_chem_ids_by_dtxsid(dtxsid_vec)
  } else {
    NULL
  }

  lookup_cichem <- if ("CICHEM" %in% names(data.list)) {
    get_chem_ids_by_cichem(cichem_vec)
  } else {
    NULL
  }

  # Combine lookups with priority: DTXSIDs first, then CAS, then CICHEM
  new.table_working <- dplyr::tibble(
    row_idx = 1:nrow(new.table),
    chem_id = NA_integer_
  )

  # First pass: DTXSIDs
  if (!is.null(lookup_dtxsid)) {
    if (!suppress.messages) {
      cat("Attempting to match rows using DTXSIDs.\n")
    }
    new.table_working <- new.table_working %>%
      dplyr::left_join(
        lookup_dtxsid %>%
          dplyr::rename(row_idx = input_index, chem_id_dtx = chem_id),
        by = "row_idx"
      ) %>%
      dplyr::mutate(chem_id = dplyr::coalesce(chem_id, chem_id_dtx)) %>%
      dplyr::select(-chem_id_dtx)
  }

  # Second pass: CAS (for rows without DTXSID match)
  if (!is.null(lookup_cas)) {
    if (!suppress.messages) {
      cat("Attempting to match rows using CAS numbers.\n")
    }
    new.table_working <- new.table_working %>%
      dplyr::left_join(
        lookup_cas %>%
          dplyr::rename(row_idx = input_index, chem_id_cas = chem_id),
        by = "row_idx"
      ) %>%
      dplyr::mutate(chem_id = dplyr::coalesce(chem_id, chem_id_cas)) %>%
      dplyr::select(-chem_id_cas)
  }

  # Third pass: CICHEM (for rows without DTXSID or CAS match)
  if (!is.null(lookup_cichem)) {
    if (!suppress.messages) {
      cat("Attempting to match rows using CICHEM identifiers.\n")
    }
    new.table_working <- new.table_working %>%
      dplyr::left_join(
        lookup_cichem %>%
          dplyr::rename(row_idx = input_index, chem_id_cichem = chem_id),
        by = "row_idx"
      ) %>%
      dplyr::mutate(chem_id = dplyr::coalesce(chem_id, chem_id_cichem)) %>%
      dplyr::select(-chem_id_cichem)
  }

  # SYNONYM MATCHING FOR UNMATCHED ROWS
  # Get rows that still don't have a chem_id
  unmatched_idx <- which(is.na(new.table_working$chem_id))
  if (length(unmatched_idx) > 0 && any(!is.na(compound_vec[unmatched_idx]))) {
    if (!suppress.messages) {
      cat("Attempting to match unmatched rows using synonyms.\n")
    }
    # Normalize compound names for matching
    compound_normalized <- sapply(
      compound_vec,
      normalize_synonym,
      USE.NAMES = FALSE
    )

    # Find matches in synonyms table
    for (uid in unmatched_idx) {
      if (!is.na(compound_normalized[uid]) && compound_normalized[uid] != "") {
        existing_syn <- current.table$synonyms %>%
          dplyr::filter(synonym_text == compound_normalized[uid])
        if (nrow(existing_syn) > 0) {
          new.table_working$chem_id[uid] <- existing_syn$chem_id_fk[1]
        }
      }
    }
  }

  # CREATE NEW CHEMICALS IN BATCH for remaining unmatched rows
  batch_new_chems <- dplyr::tibble(
    chem_id = integer(),
    cichem = character(),
    DTXSID = character(),
    CASRN = character(),
    Formula = character(),
    SMILES.desalt = character()
  )

  unmatched_idx <- which(is.na(new.table_working$chem_id))
  if (length(unmatched_idx) > 0) {
    if (!suppress.messages) {
      cat("Creating new chemicals for unmatched rows with valid identifiers.\n")
    }
    # Check which unmatched rows have at least one valid identifier
    has_valid_id <- logical(length(unmatched_idx))
    for (i in seq_along(unmatched_idx)) {
      idx <- unmatched_idx[i]
      has_valid_id[i] <- (!is.na(cas_vec[idx]) && cas_vec[idx] != "") ||
        (!is.na(dtxsid_vec[idx]) && dtxsid_vec[idx] != "") ||
        (!is.na(cichem_vec[idx]) && cichem_vec[idx] != "")
    }

    # Warn about rows with no valid identifiers
    invalid_idx <- unmatched_idx[!has_valid_id]
    if (length(invalid_idx) > 0) {
      for (invalid_row in invalid_idx) {
        compound_name <- if (!is.na(compound_vec[invalid_row])) {
          compound_vec[invalid_row]
        } else {
          paste0("Row ", invalid_row)
        }
        warning(
          "add_chemtable: No valid CAS, DTXSID, or CICHEM provided for ",
          compound_name,
          " - chemical ignored."
        )
      }
    }

    # Only process unmatched rows with at least one valid identifier
    valid_unmatched_idx <- unmatched_idx[has_valid_id]

    if (length(valid_unmatched_idx) > 0) {
      # Build batch of new chemicals with identifiers
      batch_candidates <- dplyr::tibble(
        row_idx = valid_unmatched_idx,
        cichem = cichem_vec[valid_unmatched_idx],
        DTXSID = dtxsid_vec[valid_unmatched_idx],
        CASRN = cas_vec[valid_unmatched_idx],
        Formula = formula_vec[valid_unmatched_idx],
        SMILES.desalt = smiles_vec[valid_unmatched_idx]
      ) %>%
        dplyr::mutate(
          cichem = dplyr::if_else(
            is.na(cichem) | cichem == "",
            NA_character_,
            cichem
          ),
          DTXSID = dplyr::if_else(
            is.na(DTXSID) | DTXSID == "",
            NA_character_,
            DTXSID
          ),
          CASRN = dplyr::if_else(
            is.na(CASRN) | CASRN == "",
            NA_character_,
            CASRN
          ),
          Formula = dplyr::if_else(
            is.na(Formula) | Formula == "",
            NA_character_,
            Formula
          ),
          SMILES.desalt = dplyr::if_else(
            is.na(SMILES.desalt) | SMILES.desalt == "",
            NA_character_,
            SMILES.desalt
          )
        )

      # Determine, for each row, which distinct combination of identifiers
      # it represents (this is the same grouping used below to create new
      # chemicals). If a single non-NA CICHEM, DTXSID, or CASRN value is
      # shared across more than one distinct combination, that means the
      # input is claiming the same identifier belongs to multiple different
      # chemicals -- null it out everywhere rather than creating duplicates.
      combo_key <- batch_candidates %>%
        dplyr::distinct(cichem, DTXSID, CASRN) %>%
        dplyr::mutate(.combo_id = dplyr::row_number())
      batch_candidates <- batch_candidates %>%
        dplyr::left_join(combo_key, by = c("cichem", "DTXSID", "CASRN"))

      batch_candidates <- batch_candidates %>%
        denullify_shared_ids("cichem", ".combo_id") %>%
        denullify_shared_ids("DTXSID", ".combo_id") %>%
        denullify_shared_ids("CASRN", ".combo_id") %>%
        dplyr::select(-.combo_id)

      # Create deduplication mapping: track which rows map to which dedup group
      # We group by identifiers and keep track of all row_idx for each group
      dedup_mapping <- batch_candidates %>%
        dplyr::group_by(cichem, DTXSID, CASRN) %>%
        dplyr::summarise(
          row_indices = list(row_idx),
          .groups = 'drop'
        )

      # Create new chemical IDs in batch (one per unique identifier combination)
      num_new_chems <- nrow(dedup_mapping)
      new_ids <- get_next_id(current.table$chemicals, "chem_id") +
        (0:(num_new_chems - 1))

      # Build final batch of new chemicals (one row per unique combination)
      # IMPORTANT: Use dedup_mapping to ensure order matches new_ids
      batch_new_chems <- dedup_mapping %>%
        dplyr::select(-row_indices) %>%
        dplyr::left_join(
          batch_candidates %>%
            dplyr::select(cichem, DTXSID, CASRN, Formula, SMILES.desalt) %>%
            dplyr::distinct(),
          by = c("cichem", "DTXSID", "CASRN")
        ) %>%
        dplyr::mutate(chem_id = new_ids) %>%
        dplyr::select(chem_id, cichem, DTXSID, CASRN, Formula, SMILES.desalt)

      # Map ALL row indices to the appropriate chem_ids (vectorized)
      new_id_mapping <- dedup_mapping %>%
        dplyr::mutate(new_chem_id = new_ids) %>%
        tidyr::unnest(row_indices) %>%
        dplyr::rename(row_idx = row_indices) %>%
        dplyr::select(row_idx, new_chem_id)

      new.table_working <- new.table_working %>%
        dplyr::left_join(new_id_mapping, by = "row_idx") %>%
        dplyr::mutate(chem_id = dplyr::coalesce(new_chem_id, chem_id)) %>%
        dplyr::select(-new_chem_id)

      # Add all new chemicals at once
      current.table$chemicals <- dplyr::bind_rows(
        current.table$chemicals,
        batch_new_chems
      )
    }
  }

  # UPDATE EXISTING CHEMICALS WITH NEW IDENTIFIERS (batch operation)
  # Get matched rows (not newly created)
  if (!suppress.messages) {
    cat("Update existing chemicals with new identifiers if they are missing.\n")
  }
  matched_idx <- which(
    !is.na(new.table_working$chem_id) &
      !(new.table_working$chem_id %in% batch_new_chems$chem_id)
  )

  if (length(matched_idx) > 0) {
    # Use row_idx (the original row positions in new.table) to index into the
    # identifier vectors, not matched_idx (which is a positional index into
    # new.table_working and may differ from row_idx when new.table_working was
    # filtered or reordered).
    matched_row_idx <- new.table_working$row_idx[matched_idx]
    updates_needed <- dplyr::tibble(
      chem_id = new.table_working$chem_id[matched_idx],
      dtxsid = dtxsid_vec[matched_row_idx],
      cas = cas_vec[matched_row_idx],
      cichem = cichem_vec[matched_row_idx]
    ) %>%
      dplyr::distinct() %>%
      dplyr::filter(chem_id > 0) # Valid chem_ids only

    if (nrow(updates_needed) > 0) {
      # Vectorized update using rows_patch for efficiency
      # Prepare patch tibbles for each identifier type, filtering to non-empty values.
      #
      # The only valid duplicate value for CICHEM, DTXSID, or CASRN is NA.
      # build_safe_patch() guards against two ways a duplicate could be
      # introduced: (1) the same new value is slated for more than one
      # chem_id within this batch, or (2) the new value already belongs to
      # a *different* chemical already in the table. In either case the
      # affected value(s) are dropped from the patch (left as NA) rather
      # than creating a duplicate identifier.
      build_safe_patch <- function(candidates, new_val_col, existing_col) {
        ## R CMD check errors ##
        .data <- n <- .existing_chem_id <- NULL
        ## End R CMD check errors ##

        patch <- candidates %>%
          dplyr::select(chem_id, dplyr::all_of(new_val_col))
        names(patch)[names(patch) == new_val_col] <- existing_col
        # rows_patch requires unique keys; keep first entry per chem_id
        patch <- patch %>%
          dplyr::distinct(chem_id, .keep_all = TRUE)

        # Values claimed by more than one chem_id within this patch batch
        dup_within_batch <- patch %>%
          dplyr::count(.data[[existing_col]]) %>%
          dplyr::filter(n > 1) %>%
          dplyr::pull(.data[[existing_col]])

        # Values that already belong to a different existing chemical
        dup_vs_existing <- current.table$chemicals %>%
          dplyr::filter(!is.na(.data[[existing_col]])) %>%
          dplyr::select(chem_id, dplyr::all_of(existing_col)) %>%
          dplyr::rename(.existing_chem_id = chem_id) %>%
          dplyr::inner_join(patch, by = existing_col) %>%
          dplyr::filter(.existing_chem_id != chem_id) %>%
          dplyr::pull(.data[[existing_col]])

        bad_values <- unique(c(dup_within_batch, dup_vs_existing))
        if (length(bad_values) > 0) {
          warning(
            "add_chemtable: The following ",
            existing_col,
            " value(s) were associated with more than one distinct ",
            "chemical and have been left unset to avoid duplicate ",
            "identifiers: ",
            paste(bad_values, collapse = ", ")
          )
          patch <- patch %>%
            dplyr::filter(!(.data[[existing_col]] %in% bad_values))
        }

        patch
      }

      # DTXSID patches: only for rows with non-empty new values and empty current values
      dtxsid_patch_candidates <- updates_needed %>%
        dplyr::filter(!is.na(dtxsid), dtxsid != "") %>%
        dplyr::left_join(
          current.table$chemicals %>% dplyr::select(chem_id, DTXSID),
          by = "chem_id"
        ) %>%
        dplyr::filter(is.na(DTXSID) | DTXSID == "")

      if (nrow(dtxsid_patch_candidates) > 0) {
        dtxsid_patches <- build_safe_patch(
          dtxsid_patch_candidates,
          "dtxsid",
          "DTXSID"
        )
        if (nrow(dtxsid_patches) > 0) {
          current.table$chemicals <- dplyr::rows_patch(
            current.table$chemicals,
            dtxsid_patches,
            by = "chem_id"
          )
        }
      }

      # CASRN patches
      cas_patch_candidates <- updates_needed %>%
        dplyr::filter(!is.na(cas), cas != "") %>%
        dplyr::left_join(
          current.table$chemicals %>% dplyr::select(chem_id, CASRN),
          by = "chem_id"
        ) %>%
        dplyr::filter(is.na(CASRN) | CASRN == "")

      if (nrow(cas_patch_candidates) > 0) {
        cas_patches <- build_safe_patch(cas_patch_candidates, "cas", "CASRN")
        if (nrow(cas_patches) > 0) {
          current.table$chemicals <- dplyr::rows_patch(
            current.table$chemicals,
            cas_patches,
            by = "chem_id"
          )
        }
      }

      # cichem patches - rename to avoid column name collision with left_join
      cichem_patch_candidates <- updates_needed %>%
        dplyr::filter(!is.na(cichem), cichem != "") %>%
        dplyr::rename(.new_cichem = cichem) %>%
        dplyr::left_join(
          current.table$chemicals %>% dplyr::select(chem_id, cichem),
          by = "chem_id"
        ) %>%
        dplyr::filter(is.na(cichem) | cichem == "")

      if (nrow(cichem_patch_candidates) > 0) {
        cichem_patches <- build_safe_patch(
          cichem_patch_candidates,
          ".new_cichem",
          "cichem"
        )
        if (nrow(cichem_patches) > 0) {
          current.table$chemicals <- dplyr::rows_patch(
            current.table$chemicals,
            cichem_patches,
            by = "chem_id"
          )
        }
      }
    }
  }

  # ADD COMPOUND NAMES AS SYNONYMS IN BATCH
  if (any(!is.na(compound_vec))) {
    synonym_batch <- dplyr::tibble(
      row_idx = which(!is.na(compound_vec)),
      compound = compound_vec[which(!is.na(compound_vec))],
      chem_id = new.table_working$chem_id[which(!is.na(compound_vec))]
    ) %>%
      dplyr::mutate(synonym_text = sapply(compound, normalize_synonym)) %>%
      dplyr::mutate(is_dtxsid_flag = sapply(compound, is_dtxsid)) %>%
      dplyr::filter(
        !is.na(synonym_text),
        synonym_text != "",
        !is_dtxsid_flag
      ) %>%
      dplyr::select(
        synonym_text,
        synonym_formal = compound,
        chem_id_fk = chem_id
      ) %>%
      dplyr::distinct()

    if (nrow(synonym_batch) > 0) {
      # Check for duplicates with existing synonyms
      existing_syns <- current.table$synonyms %>%
        dplyr::semi_join(synonym_batch, by = c("synonym_text", "chem_id_fk"))

      new_syns <- synonym_batch %>%
        dplyr::anti_join(existing_syns, by = c("synonym_text", "chem_id_fk"))

      if (nrow(new_syns) > 0) {
        current.table$synonyms <- dplyr::bind_rows(
          current.table$synonyms,
          new_syns
        )
      }
    }
  }

  # VECTORIZED PROPERTY-BASED PROCESSING
  # Initialize counters
  physchem_added <- 0L
  physchem_ignored <- 0L
  invitro_added <- 0L
  invitro_ignored <- 0L

  # Step 1: Extract reference and species vectors (do this FIRST before creating any mappings)
  # Get reference for all rows at once
  refs_vec <- if (is.null(reference)) {
    if ("Reference" %in% names(data.list)) {
      used_data_list_keys <- c(used_data_list_keys, "Reference")
      ref_col <- data.list[["Reference"]]
      if (ref_col %in% colnames(new.table)) {
        as.character(new.table[[ref_col]])
      } else {
        rep(NA_character_, nrow(new.table))
      }
    } else {
      rep(NA_character_, nrow(new.table))
    }
  } else {
    rep(reference, nrow(new.table))
  }

  # Get species for all rows at once
  species_vec <- if (is.null(species)) {
    if ("Species" %in% names(data.list)) {
      used_data_list_keys <- c(used_data_list_keys, "Species")
      sp_col <- data.list[["Species"]]
      if (sp_col %in% colnames(new.table)) {
        sapply(
          as.character(new.table[[sp_col]]),
          capitalize_species,
          USE.NAMES = FALSE
        )
      } else {
        rep(NA_character_, nrow(new.table))
      }
    } else {
      rep(NA_character_, nrow(new.table))
    }
  } else {
    rep(capitalize_species(species), nrow(new.table))
  }

  # Step 2: Create immutable mapping of row_idx to chem_id (this never changes)
  row_to_chem_mapping <- new.table_working %>%
    dplyr::filter(!is.na(chem_id)) %>%
    dplyr::select(row_idx, chem_id)

  # Step 3: Create working table with all needed columns
  new.table_with_ids <- row_to_chem_mapping %>%
    dplyr::mutate(
      reference = refs_vec[row_idx],
      species = species_vec[row_idx]
    )

  # Step 4: Add all references in batch and create mapping
  unique_refs <- new.table_with_ids %>%
    dplyr::filter(!is.na(reference), reference != "") %>%
    dplyr::distinct(reference) %>%
    dplyr::pull(reference)

  ref_mapping <- tibble::tibble(reference = character(), ref_id = integer())
  for (ref_text in unique_refs) {
    ref_result <- add_reference(current.table$refs, ref_text)
    current.table$refs <- ref_result$ref_list
    ref_mapping <- dplyr::bind_rows(
      ref_mapping,
      tibble::tibble(reference = ref_text, ref_id = ref_result$ref_id)
    )
  }

  # Step 5: Join to get ref_id for each row
  new.table_with_ids <- new.table_with_ids %>%
    dplyr::left_join(ref_mapping, by = "reference")

  # PHYSCHEM PROPERTIES: Process by property (vectorized)
  phys_chem_props <- c(
    "MW",
    "logP",
    "logPwa",
    "logHenry",
    "logWSol",
    "logVP",
    "MP",
    "pKa_Donor",
    "pKa_Accept",
    "logMA",
    "Chemical.Class"
  )

  for (prop in phys_chem_props) {
    if (prop %in% names(data.list)) {
      used_data_list_keys <- c(used_data_list_keys, prop)
      col_name <- data.list[[prop]]

      if (col_name %in% colnames(new.table)) {
        # Extract values using join instead of vectorized indexing for safety
        new_table_indexed <- tibble::tibble(
          row_idx = 1:nrow(new.table),
          prop_value = new.table[[col_name]]
        )

        # Extract all values for this property using immutable mapping
        prop_batch <- row_to_chem_mapping %>%
          dplyr::left_join(new_table_indexed, by = "row_idx") %>%
          dplyr::mutate(
            value = as.character(prop_value),
            property = prop
          )

        # For pKa properties, keep space-only strings; for others exclude empty strings
        if (prop %in% c("pKa_Donor", "pKa_Accept")) {
          prop_batch <- prop_batch %>%
            dplyr::filter(!is.na(value))
        } else {
          prop_batch <- prop_batch %>%
            dplyr::filter(!is.na(value), value != "")
        }

        prop_batch <- prop_batch %>%
          dplyr::select(chem_id, property, value, row_idx)

        if (nrow(prop_batch) > 0) {
          # Format numeric values
          if (
            !(prop %in%
              c(
                "pKa_Donor",
                "pKa_Accept",
                "SMILES.desalt",
                "Formula",
                "Chemical.Class"
              ))
          ) {
            prop_batch <- prop_batch %>%
              dplyr::mutate(
                value_numeric = suppressWarnings(as.numeric(value)),
                value = dplyr::if_else(
                  !is.na(value_numeric),
                  as.character(signif(value_numeric, sig.fig)),
                  as.character(value)
                )
              ) %>%
              dplyr::select(-value_numeric)
          }

          # Join with ref_mapping to get ref_id_fk
          prop_batch <- prop_batch %>%
            dplyr::left_join(
              new.table_with_ids %>% dplyr::select(row_idx, reference, ref_id),
              by = "row_idx"
            ) %>%
            dplyr::mutate(
              chem_id_fk = chem_id,
              units = default_units[[prop]],
              ref_id_fk = ref_id
            ) %>%
            dplyr::select(chem_id_fk, property, value, units, ref_id_fk)

          if (overwrite) {
            # Remove existing property-chemical combinations before adding
            current.table$chemprop <- current.table$chemprop %>%
              dplyr::filter(
                !(chem_id_fk %in% prop_batch$chem_id_fk & property == prop)
              )

            # When overwriting keep only the last value per chem_id-property within batch
            prop_batch_dedup <- prop_batch %>%
              dplyr::group_by(chem_id_fk) %>%
              dplyr::slice_tail(n = 1) %>%
              dplyr::ungroup()

            current.table$chemprop <- dplyr::bind_rows(
              current.table$chemprop,
              prop_batch
            )
            physchem_added <- physchem_added + nrow(prop_batch)
          } else {
            # When not overwriting, only keep first value per chem_id-property within batch
            prop_batch_dedup <- prop_batch %>%
              dplyr::group_by(chem_id_fk) %>%
              dplyr::slice(1L) %>%
              dplyr::ungroup()

            # Filter out values that already exist in current.table
            existing_chems <- current.table$chemprop %>%
              dplyr::filter(property == prop) %>%
              dplyr::pull(chem_id_fk)

            new_values <- prop_batch_dedup %>%
              dplyr::filter(!(chem_id_fk %in% existing_chems))

            ignored_within_batch <- nrow(prop_batch) - nrow(prop_batch_dedup)
            duplicate_against_existing <- nrow(prop_batch_dedup) -
              nrow(new_values)

            if (nrow(new_values) > 0) {
              current.table$chemprop <- dplyr::bind_rows(
                current.table$chemprop,
                new_values
              )
              physchem_added <- physchem_added + nrow(new_values)
            }

            physchem_ignored <- physchem_ignored +
              ignored_within_batch +
              duplicate_against_existing
          }
        }
      }
    }
  }

  # INVITRO PROPERTIES: Process by property (vectorized)
  invitro_props <- c(
    "Clint",
    "Clint.pValue",
    "Funbound.plasma",
    "Fabs",
    "Fgut",
    "Fhep",
    "Rblood2plasma",
    "Caco2.Pab",
    "Foral"
  )

  for (prop in invitro_props) {
    if (prop %in% names(data.list)) {
      used_data_list_keys <- c(used_data_list_keys, prop)
      col_name <- data.list[[prop]]

      if (col_name %in% colnames(new.table)) {
        # Extract values using join instead of vectorized indexing for safety
        new_table_indexed <- tibble::tibble(
          row_idx = 1:nrow(new.table),
          prop_value = new.table[[col_name]]
        )

        # Extract all values for this property using immutable mapping
        invitro_batch <- row_to_chem_mapping %>%
          dplyr::left_join(new_table_indexed, by = "row_idx") %>%
          dplyr::mutate(
            value = as.character(prop_value),
            parameter = prop,
            reference = refs_vec[row_idx],
            species = species_vec[row_idx]
          ) %>%
          dplyr::filter(!is.na(value), value != "") %>%
          dplyr::select(chem_id, parameter, value, reference, species, row_idx)

        if (nrow(invitro_batch) > 0) {
          # Join with ref_mapping to get ref_id_fk
          invitro_batch <- invitro_batch %>%
            dplyr::left_join(ref_mapping, by = "reference") %>%
            dplyr::mutate(
              chem_id_fk = chem_id,
              ref_id_fk = ref_id,
              type = type,
              units = default_units[[prop]]
            ) %>%
            dplyr::select(
              chem_id_fk,
              ref_id_fk,
              parameter,
              type,
              value,
              units,
              species
            )
          if (overwrite) {
            # Remove existing parameter-chemical-species combinations before adding
            current.table$invitrotk <- current.table$invitrotk %>%
              dplyr::anti_join(
                invitro_batch %>%
                  dplyr::distinct(chem_id_fk, parameter, species),
                by = c("chem_id_fk", "parameter", "species")
              )

            # When overwriting keep only the last value per chem_id-property within batch
            invitro_batch_dedup <- invitro_batch %>%
              dplyr::group_by(chem_id_fk, species) %>%
              dplyr::slice_tail(n = 1) %>%
              dplyr::ungroup()

            current.table$invitrotk <- dplyr::bind_rows(
              current.table$invitrotk,
              invitro_batch_dedup
            )
            invitro_added <- invitro_added + nrow(invitro_batch_dedup)
          } else {
            # When not overwriting, only keep first value per chem_id-species-parameter within batch
            invitro_batch_dedup <- invitro_batch %>%
              dplyr::group_by(chem_id_fk, species) %>%
              dplyr::slice(1L) %>%
              dplyr::ungroup()

            # Filter out values that already exist in current.table
            existing_combos <- current.table$invitrotk %>%
              dplyr::filter(parameter == prop) %>%
              dplyr::select(chem_id_fk, species) %>%
              dplyr::distinct()

            new_values <- invitro_batch_dedup %>%
              dplyr::anti_join(existing_combos, by = c("chem_id_fk", "species"))

            ignored_within_batch <- nrow(invitro_batch) -
              nrow(invitro_batch_dedup)
            duplicate_against_existing <- nrow(invitro_batch_dedup) -
              nrow(new_values)

            if (nrow(new_values) > 0) {
              current.table$invitrotk <- dplyr::bind_rows(
                current.table$invitrotk,
                new_values
              )
              invitro_added <- invitro_added + nrow(new_values)
            }

            invitro_ignored <- invitro_ignored +
              ignored_within_batch +
              duplicate_against_existing
          }
        }
      }
    }
  }

  if (!suppress.messages && (physchem_added > 0 || physchem_ignored > 0)) {
    cat(
      "add_chemtable: physico-chemical properties -",
      physchem_added,
      "values added,",
      physchem_ignored,
      "values ignored.\n"
    )
  }

  if (!suppress.messages && (invitro_added > 0 || invitro_ignored > 0)) {
    cat(
      "add_chemtable: in vitro toxicokinetics -",
      invitro_added,
      "values added,",
      invitro_ignored,
      "values ignored.\n"
    )
  }

  # Convert to tibbles and ensure consistent structure
  current.table$chemicals <- tibble::as_tibble(current.table$chemicals)
  current.table$synonyms <- tibble::as_tibble(current.table$synonyms)
  current.table$chemprop <- tibble::as_tibble(current.table$chemprop)
  current.table$refs <- tibble::as_tibble(current.table$refs)
  current.table$invitrotk <- tibble::as_tibble(current.table$invitrotk)

  # Report summary before returning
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
      cat("add_chemtable: Table changes -")
      if (chemical_change != 0) {
        cat(
          " chemicals: ",
          initial_counts$chemicals,
          " -> ",
          final_counts$chemicals,
          " (+",
          chemical_change,
          ")",
          sep = ""
        )
      }
      if (chemprop_change != 0) {
        cat(
          " chemprop: ",
          initial_counts$chemprop,
          " -> ",
          final_counts$chemprop,
          " (+",
          chemprop_change,
          ")",
          sep = ""
        )
      }
      if (invitrotk_change != 0) {
        cat(
          " invitrotk: ",
          initial_counts$invitrotk,
          " -> ",
          final_counts$invitrotk,
          " (+",
          invitrotk_change,
          ")",
          sep = ""
        )
      }
      cat("\n")
    }
  }

  # Check for unused keys in data.list
  all_data_list_keys <- names(data.list)
  unused_keys <- setdiff(all_data_list_keys, unique(used_data_list_keys))

  if (length(unused_keys) > 0) {
    warning(
      "add_chemtable: The following entries in 'data.list' were not used: ",
      paste(unused_keys, collapse = ", ")
    )
  }

  # FINAL CLEANUP: Remove any NA values and duplicates from chemprop and invitrotk
  # Remove rows with NA values in the value column
  current.table$chemprop <- current.table$chemprop %>%
    dplyr::filter(!is.na(value) & value != "") %>%
    dplyr::distinct(
      chem_id_fk,
      property,
      value,
      ref_id_fk,
      .keep_all = TRUE
    ) %>%
    tibble::as_tibble()

  # Remove rows with NA values in the value column
  current.table$invitrotk <- current.table$invitrotk %>%
    dplyr::filter(!is.na(value) & value != "") %>%
    dplyr::distinct(
      chem_id_fk,
      ref_id_fk,
      parameter,
      value,
      species,
      .keep_all = TRUE
    ) %>%
    tibble::as_tibble()

  # Ensure synonyms table doesn't have duplicate synonym_text for same chem_id
  current.table$synonyms <- current.table$synonyms %>%
    dplyr::filter(!is.na(synonym_text) & synonym_text != "") %>%
    dplyr::distinct(synonym_text, chem_id_fk, .keep_all = TRUE) %>%
    tibble::as_tibble()

  if (exists("good.chem.cache", envir = globalenv())) {
    cache <- get("good.chem.cache", envir = globalenv())
    rm(list = ls(envir = cache), envir = cache)
  }

  return(current.table)
}
