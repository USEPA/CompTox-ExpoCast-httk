#' Get physico-chemical parameters from chem.physical_and_invitro.data table
#'
#' This function retrieves physico-chemical properties ("param") for the
#' chemical specified by chem.name or chem.cas from the table
#' \code{\link{chem.physical_and_invitro.data}}. This
#' function is distinguished from \code{\link{get_invitroPK_param}} in that
#' there are no species-specific values. Physically meaningful values for
#' ionization equilibria are NA/none (that is, no ionization), a single value,
#' or a series of values separated by commas. If logMA (log10 membrane affinity)
#' is NA, we use calc_ma() to predict it later on in the model parameterization
#' functions.
#'
#' @details
#' Note that this function works with a local version of the
#' \code{\link{chem.physical_and_invitro.data}} table to allow users to
#' add/modify chemical
#' data (for example, adding new data via \code{\link{add_chemtable}} or
#' loading in silico predictions distributed with httk via
#' \code{\link{load_sipes2017}}, \code{\link{load_pradeep2020}},
#' \code{\link{load_dawson2021}}, or \code{\link{load_honda2023}}).
#'
#' User can request the following via argument param (case-insensitive):
#' \tabular{lll}{
#' \strong{Parameter} \tab \strong{Description} \tab \strong{Units} \cr
#' MW  \tab Molecular weight \tab g/mole \cr
#' pKa_Donor \tab Hydrogen donor ionization equilibria (acidic pKa) \tab pH \cr
#' pKa_Accept \tab Hyrdogen acceptor ionization equilibria (basic pKa \tab pH \cr
#' logMA \tab log10 Membrane Affinity \tab unitless \cr
#' logP \tab log10 Octanol:Water Partition Coefficient (hydrophobicity) \tab unitless \cr
#' logPwa \tab log10 Water:Air Partition Coefficient \tab unitless \cr
#' logHenry \tab log10 Henry's Law Constant \tab atm-m3/mole \cr
#' logWSol \tab log10 Water Solubility \tab moles/L: Water solubility at 25C \cr
#' MP \tab Melting point \tab  deg C \cr
#' }
#'
#' @param param The desired parameters, a vector or single value.
#' @param chem.name The chemical names that you want parameters for, a vector or single value
#' @param chem.cas The chemical CAS numbers that you want parameters for, a vector or single value
#' @param dtxsid EPA's 'DSSTox Structure ID (https://comptox.epa.gov/dashboard)
#' the chemical must be identified by either CAS, name, or DTXSIDs
#' @param cichem Internal chemical identifier code
#' the chemical must be identified by either CAS, name, DTXSIDs, or cichem
#'
#' @seealso \code{\link{chem.physical_and_invitro.data}}
#' @seealso \code{\link{get_invitroPK_param}}
#' @seealso \code{\link{add_chemtable}}
#'
#' @return The parameters, either a single value, a named list for a single chemical, or a list of lists
#'
#' @author John Wambaugh and Robert Pearce
#'
#' @concept model parameterization
#' @concept literature data retrieval
#' @concept physico-chemical properties
#'
#' @examples
#'
#' get_physchem_param(param = 'logP', chem.cas = '80-05-7')
#' get_physchem_param(param = c('logP','MW'), chem.cas = c('80-05-7','81-81-2'))
#' # This function should be case-insensitive:
#' try(get_physchem_param(chem.cas="80-05-7","LogP"))
#' # Asking for a parameter we "don't" have produces an error:
#' try(get_physchem_param(chem.cas="80-05-7","MA"))
#' get_physchem_param(chem.cas="80-05-7","logMA")
#' # Ionization equilibria can be NA/none, a single value, or a series of values
#' # separated by commas:
#' get_physchem_param(chem.cas="80-05-7","pKa_Donor")
#' get_physchem_param(chem.cas="80-05-7","pKa_Accept")
#' get_physchem_param(chem.cas="71751-41-2","pKa_Donor")
#' get_physchem_param(chem.cas="71751-41-2","pKa_Accept")
#' # If logMA (log10 membrane affinity) is NA, we use calc_ma() to predict it
#' # in the parameterization functions:
#' get_physchem_param(chem.cas="71751-41-2","logMA")
#' # 6-Desisopropylatrazine also has logMA==NA and has sufficient data for
#' # the 3compartmentss model, unlike Abamectin (71751-41-2) above:
#' parameterize_steadystate(chem.cas="1007-28-9")
#'
#' @export get_physchem_param
get_physchem_param <- function(
  param,
  chem.name = NULL,
  chem.cas = NULL,
  dtxsid = NULL,
  cichem = NULL
) {
  ## R CMD check errors ##
  chem_id_fk <- NULL
  property <- NULL
  value <- NULL
  input_index <- NULL
  ## End R CMD check errors ##

  # Define list of acceptable parameters
  GOOD.PARAMS <- c(
    "MW",
    "pKa_Donor",
    "pKa_Accept",
    "logMA",
    "logP",
    "logHenry",
    "logWSol",
    "MP",
    "logPwa",
    "Chemical.Class"
  )
  NON.NUMERIC.PARAMS <- c(
    "pKa_Donor",
    "pKa_Accept",
    "Chemical.Class"
  )
  ACCEPTABLE.NA.PARAMS <- c(
    "logMA",
    "pKa_Donor",
    "pKa_Accept",
    "Chemical.Class"
  )

  # Validate parameter requests
  if (!all(tolower(param) %in% tolower(GOOD.PARAMS))) {
    bad.param <- param[!tolower(param) %in% tolower(GOOD.PARAMS)][1]
    stop(paste(
      "Requested parameter \"",
      bad.param,
      "\" not among \"",
      paste(GOOD.PARAMS, collapse = "\", \""),
      "\".",
      sep = ""
    ))
  }

  # format param to match the capitalization in the data table
  param <- sapply(param, function(x) {
    GOOD.PARAMS[tolower(GOOD.PARAMS) %in% tolower(x)]
  })

  # Vectorize: convert inputs to character vectors
  chem.cas <- if (!is.null(chem.cas)) as.character(chem.cas) else NULL
  chem.name <- if (!is.null(chem.name)) as.character(chem.name) else NULL
  dtxsid <- if (!is.null(dtxsid)) as.character(dtxsid) else NULL
  cichem <- if (!is.null(cichem)) as.character(cichem) else NULL

  # Calculate input length for vectorization
  input_length <- max(c(
    if (!is.null(chem.cas)) length(chem.cas) else 0,
    if (!is.null(chem.name)) length(chem.name) else 0,
    if (!is.null(dtxsid)) length(dtxsid) else 0,
    if (!is.null(cichem)) length(cichem) else 0
  ))

  # Recycle shorter vectors to match input_length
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

  # If input_length == 1, use scalar fast path
  if (input_length == 1) {
    # get_chem_id() treats simultaneously supplying chem.cas, chem.name, and
    # dtxsid as a signal that all three are already known/validated, and in
    # that case it only matches on dtxsid/chem.cas (ignoring chem.name). Since
    # we pad unset identifiers with NA_character_ above (rather than leaving
    # them NULL) to simplify vectorization, we must convert any
    # all-NA identifier back to NULL here so get_chem_id() actually performs
    # a lookup using whichever identifier(s) were supplied by the caller.
    cas_arg <- if (is.na(chem.cas[1])) NULL else chem.cas[1]
    name_arg <- if (is.na(chem.name[1])) NULL else chem.name[1]
    dtxsid_arg <- if (is.na(dtxsid[1])) NULL else dtxsid[1]
    cichem_arg <- if (is.na(cichem[1])) NULL else cichem[1]
    chem_lookup <- get_chem_id(
      chem.cas = cas_arg,
      chem.name = name_arg,
      dtxsid = dtxsid_arg,
      cichem = cichem_arg,
      internal.chem.id = TRUE
    )
    chem_id <- chem_lookup$chem_id[1]

    param_value <- chem.physical_and_invitro.data$chemprop %>%
      dplyr::filter(chem_id_fk == !!chem_id, property %in% !!param) %>%
      dplyr::arrange(match(property, param)) %>%
      dplyr::pull(value)

    if (length(param_value) == 0) {
      # Parameter not found for this chemical
      if (tolower(param) %in% tolower(ACCEPTABLE.NA.PARAMS)) {
        if (tolower(param) %in% tolower(NON.NUMERIC.PARAMS)) {
          return(NA_character_)
        } else {
          return(NA_real_)
        }
      } else {
        stop(paste("Parameter", param, "not found for chemical"))
      }
    }

    # Clean empty strings
    #    param_value[param_value == "" | param_value == " "] <- NA

    # For numeric parameters, convert to numeric
    if (!any(tolower(param) %in% tolower(NON.NUMERIC.PARAMS))) {
      param_value <- as.numeric(param_value)
    }

    # For single param, return single value; for multiple, return as list
    if (length(param) == 1) {
      return(param_value[1])
    } else {
      return(as.list(param_value))
    }
  }

  # For vector inputs: get all chem_ids at once using vectorized get_chem_id
  chem_lookup <- get_chem_id(
    chem.cas = chem.cas,
    chem.name = chem.name,
    dtxsid = dtxsid,
    cichem = cichem,
    internal.chem.id = TRUE
  )

  chem_ids <- chem_lookup$chem_id

  # Use dplyr to filter all parameter values for all chemicals at once
  param_data <- chem.physical_and_invitro.data$chemprop %>%
    dplyr::filter(chem_id_fk %in% !!chem_ids, property %in% !!param) %>%
    dplyr::mutate(input_index = match(chem_id_fk, chem_ids)) %>%
    dplyr::arrange(input_index, match(property, param))

  # Reshape to get results organized by chemical
  if (length(param) == 1) {
    # Single parameter: return vector with one value per chemical (in input order)
    result <- rep(NA_real_, input_length)
    if (nrow(param_data) > 0) {
      for (i in seq_len(nrow(param_data))) {
        idx <- param_data$input_index[i]
        val <- param_data$value[i]
        # Convert to numeric if needed
        if (!any(tolower(param) %in% tolower(NON.NUMERIC.PARAMS))) {
          result[idx] <- as.numeric(val)
        } else {
          result[idx] <- val
        }
      }
    }
    return(result)
  } else {
    # Multiple parameters: return data.frame with columns per parameter
    # This allows as.list() in parameterize_IVD.R to work naturally
    result_df <- as.data.frame(matrix(
      NA,
      nrow = input_length,
      ncol = length(param)
    ))
    names(result_df) <- param

    if (nrow(param_data) > 0) {
      for (i in seq_len(nrow(param_data))) {
        idx <- param_data$input_index[i]
        prop <- param_data$property[i]
        val <- param_data$value[i]

        col_idx <- which(param == prop)
        if (!any(tolower(prop) %in% tolower(NON.NUMERIC.PARAMS))) {
          result_df[idx, col_idx] <- as.numeric(val)
        } else {
          result_df[idx, col_idx] <- val
        }
      }
    }
    return(result_df)
  }
}
