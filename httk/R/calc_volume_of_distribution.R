#' Calculate the plasma volume of distribution
#'
#' The effective volume of distribution is calculated by summing each tissue's
#' volume times its partition coefficient relative to plasma. Plasma, and the
#' partitioning into red blood cells (RBCs) are also added to get the
#' total volume of distribution in L/KG BW:
#' \ifelse{html}{\out{V<sub>dist</sub> = V<sub>plasma</sub> + K<sub>RBC2pu</sub>*f<sub>up</sub>*V<sub>RBC</sub> + &Sigma;<sub>tissue</sub>*K<sub>tissue2pu</sub>*f<sub>up</sub>*V<sub>tissue</sub>}}{\deqn{V_{dist} = V_{plasma} + K_{RBC2pu}*f_{up}*V_{RBC} + \sum_{tissue} K_{tissue}*f_{up}*V_{tissue}}}
#'
#' Plasma volume is taken from \code{\link{physiology.data}}. RBC volume is
#' calculated from the hematocrit and plasma volume as:
#' \ifelse{html}{\out{V<sub>RBC</sub> = V<sub>plasma</sub>*hematocrit/(1 - hematocrit)}}{\deqn{V_{RBC} = V_{plasma}*(hematocrit/(1-hematocrit))}}
#'
#' If the argument "parameters" is used, partition coefficients (parameters
#' starting in "K" and ending in "2pu" are match to volumes and summed.
#' When parameters are not given, partition coefficients are calculated using
#' \insertCite{schmitt2008general;textual}{httk}
#' method.  When species is specified as rabbit, dog, or mouse, the function
#' uses the appropriate physiological data(volumes and flows) but substitutes
#' human fraction unbound, partition coefficients, and intrinsic hepatic
#' clearance (if default.to.human=TRUE).
#'
#' @param chem.cas Either the DTXSID, CAS number, or the chemical name must be
#'   specified.
#'
#' @param chem.name Either the DTXSID, CAS number, or the chemical name must be
#'   specified.
#'
#' @param dtxsid EPA's 'DSSTox Structure ID
#'   (\url{https://comptox.epa.gov/dashboard})
#'   the chemical must be identified by either CAS, name, or DTXSIDs
#'
#' @param parameters List of HTTK toxicokinetic model parameters, overrides
#'   dtxsid, chem.name, and chem.cas.
#'
#' @param default.to.human Substitutes missing animal values with human values
#' if true.
#'
#' @param species Species desired (either "Rat", "Rabbit", "Dog", "Mouse", or
#' default "Human").
#'
#' @param suppress.messages Whether or not the output message is suppressed.
#'
#' @param adjusted.Funbound.plasma Uses the
#'   \insertCite{pearce2017evaluation;textual}{httk}
#'   lipid binding adjustment
#'   for Funbound.plasma (which impacts partition coefficients) when set to
#'   TRUE (Default).
#'
#' @param ... Additional parameters passed to \code{\link{parameterize_schmitt}}
#' and \code{\link{predict_partitioning_schmitt}}.
#'
#' @return \item{Volume of distribution}{Units of L/ kg BW.}
#'
#' @author John Wambaugh and Robert Pearce
#'
#' @references
#' \insertAllCited{}
#'
#' \insertRef{peyret2010unified}{httk}
#'
#' @concept basic toxicokinetic parameters
#' @concept 1compartment
#' @concept tissue partition coefficients
#' @concept standard model tools
#'
#' @seealso \code{\link{predict_partitioning_schmitt}}
#'
#' @seealso \code{\link{tissue.data}}
#'
#' @seealso \code{\link{physiology.data}}
#'
#' @examples
#'
#' calc_vdist(chem.cas="80-05-7")
#'
#' calc_vdist(chem.name="Ibuprofen")
#'
#' calc_vdist(chem.name="bisphenola")
#'
#' calc_vdist(chem.name="bisphenola",species="monkey", default.to.human=TRUE)
#' \donttest{
#' calc_vdist(chem.name="Bisphenol A",species="Rat")
#'
#' # Create a list of parameters (that you can potentially change):
#' p <- parameterize_schmitt(chem.name="propranolol")
#' # Need to use those parameters to predict partition coefficients:
#' PCs <- predict_partitioning_schmitt(parameters = p)
#' # Need the tissue volumes from tissue.data:
#' vols <- list()
#' for (this.tissue in gsub("2pu","",gsub("K","",names(PCs))))
#'   if (this.tissue != "rbc")
#'   {
#'     vols[[paste0("V", this.tissue, "c")]] <-
#'       subset(tissue.data,
#'              Tissue == this.tissue &
#'              tolower(Species) == "human" &
#'              variable=="Vol (L/kg)")$value
#'   }
#' # Lump the tissues into a single volume of distribution
#' calc_vdist(parameters=c(p,PCs,vols))
#' # Should be the same as chemical by name:
#' calc_vdist(chem.name="propranolol")
#'
#' # Different ways to give the arguments:
#' calc_vdist(chem.cas="80-05-7")
#'
#' params <- parameterize_3comp(chem.name="triclosan")
#' calc_vdist(parameters=params)
#'
#' params <- parameterize_pbtk(chem.name="triclosan")
#' calc_vdist(parameters=params)
#'
#' params <- parameterize_gas_pbtk(chem.name="triclosan")
#' calc_vdist(parameters=params)
#' }
#'
#' @export calc_vdist
calc_vdist <- function(
  chem.cas = NULL,
  chem.name = NULL,
  dtxsid = NULL,
  parameters = NULL,
  suppress.messages = FALSE,
  adjusted.Funbound.plasma = TRUE,
  species = "Human",
  default.to.human = FALSE,
  ...
) {
  ## R CMD check errors ##
  Tissue <- Species <- variable <- NULL
  ## End R CMD check errors ##

  physiology.data <- physiology.data

  # We need to describe the chemical to be simulated one way or another:
  if (
    is.null(chem.cas) &
      is.null(chem.name) &
      is.null(dtxsid) &
      is.null(parameters)
  ) {
    stop('Parameters, chem.name, chem.cas, or dtxsid must be specified.')
  }

  SCHMITT.PARAMS <- FALSE
  PARTITION.COEF <- FALSE
  # If we are given parameters, we need to have all the parameters for Schmitt or
  # the partition coefficients and volumes for a series of compartments:
  if (!is.null(parameters)) {
    # Check to see if we have all the parameters for Schmitt's method:
    if (all(model.list[["schmitt"]]$param.names %in% names(parameters))) {
      SCHMITT.PARAMS <- TRUE
    }

    # Partition coefficients end in "2pu" (to plasma unbound), so check to see
    # if we have any:
    if (any(regexpr("2pu", names(parameters)) != -1)) {
      PARTITION.COEF <- TRUE
    }
  }

  # If insufficient parameters given, then get the Schmitt parameters
  # (If the partition coefficients are given, we don't need to get the Schmitt
  # parameters)
  #
  # Three cases are handled here:
  # 1) SCHMITT.PARAMS == FALSE & PARTITION.COEF == FALSE: neither the Schmitt
  #    parameters nor partition coefficients were supplied, so look up the
  #    chemical and derive everything (schmitt.parameters, PCs, and tissue
  #    volumes) from scratch.
  # 2) SCHMITT.PARAMS == TRUE & PARTITION.COEF == FALSE: the caller supplied a
  #    full set of Schmitt parameters (e.g. from parameterize_schmitt(), or
  #    parameters built up alongside it, as in calc_elimination_rate()'s
  #    intermediate parameter tables) but hasn't yet computed partition
  #    coefficients/tissue volumes from them. Previously this case fell
  #    through to the "insufficient parameters" branch below and silently
  #    returned NA, even though we have everything needed to derive the PCs
  #    and volumes from the Schmitt parameters already in hand. Use the
  #    supplied parameters (rather than re-deriving Schmitt parameters from
  #    chem.cas/chem.name/dtxsid, which may not even be supplied) to compute
  #    PCs and volumes.
  # Case 3 (SCHMITT.PARAMS == FALSE/TRUE & PARTITION.COEF == TRUE) needs no
  # extra derivation here; it's handled by the lumping/direct-use logic below.
  if (SCHMITT.PARAMS == FALSE & PARTITION.COEF == FALSE) {
    # Look up the chemical name/CAS, depending on what was provided:
    out <- get_chem_id(
      chem.cas = chem.cas,
      chem.name = chem.name,
      dtxsid = dtxsid
    )
    chem.cas <- out$chem.cas
    chem.name <- out$chem.name
    dtxsid <- out$dtxsid

    schmitt.parameters <- do.call(
      parameterize_schmitt,
      args = purrr::compact(c(
        list(
          chem.cas = chem.cas,
          chem.name = chem.name,
          dtxsid = dtxsid,
          suppress.messages = suppress.messages,
          adjusted.Funbound.plasma = adjusted.Funbound.plasma,
          species = species,
          default.to.human = default.to.human
        ),
        # Send only the arguments in ... wanted by the function:
        list(...)[names(formals(parameterize_schmitt))]
      ))
    )
    PCs <- suppressWarnings(do.call(
      predict_partitioning_schmitt,
      args = purrr::compact(c(
        list(
          parameters = schmitt.parameters,
          suppress.messages = suppress.messages
        ),
        # Send only the arguments in ... wanted by the function:
        list(...)[names(formals(predict_partitioning_schmitt))]
      ))
    ))
    vols <- list()
    # Add in the volumes for the Schmitt compartments:
    for (this.tissue in gsub("2pu", "", gsub("K", "", names(PCs)))) {
      if (this.tissue != "rbc") {
        vols[[paste0("V", this.tissue, "c")]] <-
          subset(
            tissue.data,
            Tissue == this.tissue &
              tolower(Species) == tolower(species) &
              variable == "Vol (L/kg)"
          )$value
      }
    }
    parameters <- c(schmitt.parameters, PCs, vols)
  } else if (SCHMITT.PARAMS == TRUE & PARTITION.COEF == FALSE) {
    # We already have a full set of Schmitt parameters (just not partition
    # coefficients/volumes yet) -- use them directly instead of re-deriving
    # from chem.cas/chem.name/dtxsid (which the caller may not have supplied
    # at all when passing `parameters`):
    PCs <- suppressWarnings(do.call(
      predict_partitioning_schmitt,
      args = purrr::compact(c(
        list(
          parameters = parameters,
          suppress.messages = suppress.messages
        ),
        # Send only the arguments in ... wanted by the function:
        list(...)[names(formals(predict_partitioning_schmitt))]
      ))
    ))
    vols <- list()
    # Add in the volumes for the Schmitt compartments:
    for (this.tissue in gsub("2pu", "", gsub("K", "", names(PCs)))) {
      if (this.tissue != "rbc") {
        vols[[paste0("V", this.tissue, "c")]] <-
          subset(
            tissue.data,
            Tissue == this.tissue &
              tolower(Species) == tolower(species) &
              variable == "Vol (L/kg)"
          )$value
      }
    }
    parameters <- c(parameters, PCs, vols)
  }

  # Check to see if we have been given partition coefficients and volumes for
  # a series of compartments that we can lump together:
  # any parameters that starts with K
  possible.PCs <- grep('^K', names(parameters), value = TRUE)
  # any parameters that starts with V
  possible.vols <- grep('^V', names(parameters), value = TRUE)
  # Partition coefficients for httk end in "2pu", so get thetissue names from
  # the parameter names:
  possible.tissues <- unlist(lapply(
    strsplit(possible.PCs, split = "K"),
    function(x) gsub("2pu", "", x[[2]])
  ))
  # Only keep the tissues that also have volumes:
  tissues <- possible.tissues[
    paste0("V", possible.tissues, "c") %in% possible.vols
  ]

  # If we were given partition coefficients (e.g. from
  # predict_partitioning_schmitt()) but no matching per-tissue volumes, fall
  # back to lumping all the Schmitt tissue compartments into a single "rest
  # of body" compartment via lump_tissues() (as was done prior to the
  # refactor that introduced the explicit-volumes code path above). This
  # lets calc_vdist(parameters = c(pcs, Funbound.plasma = ...)) work without
  # requiring the caller to separately assemble tissue volumes.
  if (
    length(tissues) == 0 &&
      length(possible.PCs) > 0 &&
      "Funbound.plasma" %in% names(parameters)
  ) {
    PCs <- parameters[possible.PCs]
    lumped_params <- lump_tissues(
      PCs,
      tissuelist = NULL,
      species = species,
      model = "1compartment",
      suppress.messages = suppress.messages
    )
    parameters[["Vrestc"]] <- lumped_params$Vrestc
    parameters[["Krest2pu"]] <- lumped_params$Krest2pu
    possible.PCs <- grep('^K', names(parameters), value = TRUE)
    possible.vols <- grep('^V', names(parameters), value = TRUE)
    possible.tissues <- unlist(lapply(
      strsplit(possible.PCs, split = "K"),
      function(x) gsub("2pu", "", x[[2]])
    ))
    tissues <- possible.tissues[
      paste0("V", possible.tissues, "c") %in% possible.vols
    ]
  }

  # If we have both PC and vol then we have partition coefficients:
  if (length(tissues) > 0) {
    # Check the species argument for capitalization problems and whether or not it
    # is in the table:
    if (!(species %in% colnames(physiology.data))) {
      if (toupper(species) %in% toupper(colnames(physiology.data))) {
        phys.species <- colnames(physiology.data)[
          toupper(colnames(physiology.data)) == toupper(species)
        ]
      } else {
        stop(paste("Physiological PK data for", species, "not found."))
      }
    } else {
      phys.species <- species
    }

    # Load the physiological parameters for this species
    this.phys.data <- physiology.data[, phys.species]
    names(this.phys.data) <- physiology.data[, 1]

    if ("hematocrit" %in% names(parameters)) {
      hematocrit <- parameters[["hematocrit"]]
    } else {
      hematocrit <- this.phys.data["Hematocrit"]
    }

    plasma.vol <- this.phys.data["Plasma Volume"] / 1000 # L/kg BW

    Fup <- parameters[["Funbound.plasma"]]

    # Pearce (2017) Equation 14:
    # Start with the volume of plasma:
    vol.dist <- plasma.vol
    # Add the effective volume of each tissue:
    for (this.tissue in tissues) {
      vol.dist <- vol.dist +
        parameters[[paste0("V", this.tissue, "c")]] *
          parameters[[paste0("K", this.tissue, "2pu")]] *
          Fup
    }
    # Volume of the red blood cells may not necessarily be parameter we're given,
    # but we can calculate it if Krbc2pu is given and add that effective volume:
    if ("Krbc2pu" %in% names(parameters)) {
      RBC.vol <- plasma.vol / (1 - hematocrit) * hematocrit
      vol.dist <- vol.dist +
        RBC.vol * parameters[["Krbc2pu"]] * Fup
    }
  } else {
    warning(
      "Insufficient parameters to calculate volume of distribution. Returning NA."
    )
    vol.dist <- NA
  }

  if (!suppress.messages) {
    if (is.null(chem.name) & is.null(chem.cas)) {
      cat("Volume of distribution returned in units of L/kg BW.\n")
    } else {
      cat(
        paste(
          toupper(substr(species, 1, 1)),
          substr(species, 2, nchar(species)),
          sep = ''
        ),
        "volume of distribution returned in units of L/kg BW.\n"
      )
    }
  }

  return(set_httk_precision(as.numeric(vol.dist)))
}
