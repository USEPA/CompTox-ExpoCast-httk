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
#' When a requested parameter is missing for a chemical, behavior depends
#' on which parameter was requested: \code{logMA}, \code{pKa_Donor},
#' \code{pKa_Accept}, and \code{Chemical.Class} return \code{NA} (with a
#' warning, suppressible via \code{suppress.messages}) because a missing
#' value for these is an expected, handled case -- for example a missing
#' \code{logMA} is predicted downstream by \code{calc_ma()} in the model
#' parameterization functions. All other parameters (\code{MW}, \code{logP},
#' \code{logHenry}, \code{logWSol}, \code{MP}, \code{logPwa}) instead
#' \code{stop()} with an error, since there is no fallback prediction for a
#' missing value and silently returning \code{NA} could mask a data gap.
#'
#' @param param The desired parameters, a vector or single value.
#' @param chem.name The chemical names that you want parameters for, a vector or single value
#' @param chem.cas The chemical CAS numbers that you want parameters for, a vector or single value
#' @param dtxsid EPA's 'DSSTox Structure ID (https://comptox.epa.gov/dashboard)
#' the chemical must be identified by either CAS, name, or DTXSIDs
#' @param cichem Internal chemical identifier code
#' the chemical must be identified by either CAS, name, DTXSIDs, or cichem
#' @param suppress.messages Whether or not to suppress the warning message
#' issued when a requested parameter is missing (NA) for a chemical in
#' \code{ACCEPTABLE.NA.PARAMS} (default FALSE). Has no effect on parameters
#' that \code{stop()} when missing, nor on parameters in
#' \code{NA.PARAMS.NO.WARNING} (currently just \code{Chemical.Class}), which
#' never warn when missing regardless of this argument.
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
  cichem = NULL,
  suppress.messages = FALSE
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
  # Parameters in ACCEPTABLE.NA.PARAMS for which a missing (NA) value is
  # common enough/expected enough that we don't even warn about it (unlike
  # the other ACCEPTABLE.NA.PARAMS, which still warn unless suppress.messages
  # is set).
  NA.PARAMS.NO.WARNING <- c(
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
        if (
          !suppress.messages &&
            !(tolower(param) %in% tolower(NA.PARAMS.NO.WARNING))
        ) {
          warning(paste(
            "Parameter",
            param,
            "not found for chemical; returning NA."
          ))
        }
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

  # For vector inputs: get all chem_ids at once using vectorized get_chem_id.
  # get_chem_id() treats simultaneously supplying non-NULL chem.cas,
  # chem.name, and dtxsid as a signal that all three are already
  # known/validated (its "all three provided" fast path), which misbehaves
  # for vectorized input padded with NA_character_ above. Pass NULL for any
  # identifier that is entirely NA so get_chem_id() performs its normal
  # per-chemical lookup.
  chem_lookup <- get_chem_id(
    chem.cas = if (all(is.na(chem.cas))) NULL else chem.cas,
    chem.name = if (all(is.na(chem.name))) NULL else chem.name,
    dtxsid = if (all(is.na(dtxsid))) NULL else dtxsid,
    cichem = if (all(is.na(cichem))) NULL else cichem,
    internal.chem.id = TRUE
  )

  chem_ids <- chem_lookup$chem_id

  # Use dplyr to filter all parameter values for all chemicals at once
  param_data <- chem.physical_and_invitro.data$chemprop %>%
    dplyr::filter(chem_id_fk %in% !!chem_ids, property %in% !!param)

  # NOTE: chem_ids (one entry per *input* chemical) can contain duplicate
  # chem_ids when the caller passes the same chemical identifier more than
  # once in the input vectors. A single match(chem_id_fk, chem_ids) per
  # param_data row (the previous implementation) only ever returns the first
  # matching input position for a repeated chem_id, so later occurrences of
  # the same chemical in the input were silently left as NA. Instead, look up
  # each requested value directly from param_data for every input position,
  # keyed by (chem_id_fk, property), so repeated identifiers are each filled
  # in independently.

  # Reshape to get results organized by chemical
  if (length(param) == 1) {
    # Single parameter: return vector with one value per chemical (in input order)
    # Use a character NA vector for non-numeric parameters (e.g. pKa_Donor,
    # pKa_Accept, Chemical.Class) so values aren't silently coerced to NA by
    # being assigned into a numeric vector.
    if (tolower(param) %in% tolower(NON.NUMERIC.PARAMS)) {
      result <- rep(NA_character_, input_length)
    } else {
      result <- rep(NA_real_, input_length)
    }
    if (nrow(param_data) > 0) {
      value_by_chem_id <- stats::setNames(
        param_data$value,
        param_data$chem_id_fk
      )
      for (idx in seq_len(input_length)) {
        chem_id <- chem_ids[idx]
        if (
          !is.na(chem_id) && as.character(chem_id) %in% names(value_by_chem_id)
        ) {
          val <- value_by_chem_id[[as.character(chem_id)]]
          # Convert to numeric if needed
          if (!any(tolower(param) %in% tolower(NON.NUMERIC.PARAMS))) {
            result[idx] <- as.numeric(val)
          } else {
            result[idx] <- val
          }
        }
      }
    }
    if (!tolower(param) %in% tolower(ACCEPTABLE.NA.PARAMS) && anyNA(result)) {
      stop(paste(
        "Parameter",
        param,
        "not found for",
        sum(is.na(result)),
        "of",
        input_length,
        "chemicals."
      ))
    }
    if (
      !suppress.messages &&
        !(tolower(param) %in% tolower(NA.PARAMS.NO.WARNING)) &&
        anyNA(result)
    ) {
      warning(paste(
        "Parameter",
        param,
        "not found (returned NA) for",
        sum(is.na(result)),
        "of",
        input_length,
        "chemicals."
      ))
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
      for (col_idx in seq_along(param)) {
        prop <- param[col_idx]
        prop_data <- param_data[param_data$property == prop, ]
        if (nrow(prop_data) == 0) {
          next
        }
        value_by_chem_id <- stats::setNames(
          prop_data$value,
          prop_data$chem_id_fk
        )
        for (idx in seq_len(input_length)) {
          chem_id <- chem_ids[idx]
          if (
            !is.na(chem_id) &&
              as.character(chem_id) %in% names(value_by_chem_id)
          ) {
            val <- value_by_chem_id[[as.character(chem_id)]]
            if (!any(tolower(prop) %in% tolower(NON.NUMERIC.PARAMS))) {
              result_df[idx, col_idx] <- as.numeric(val)
            } else {
              result_df[idx, col_idx] <- val
            }
          }
        }
      }
    }
    return(result_df)
  }
}
