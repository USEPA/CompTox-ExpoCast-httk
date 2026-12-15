#' Retrieve species-specific in vitro data from chem.physical_and_invitro.data table
#'
#' This function retrieves in vitro PK data (for example, intrinsic metabolic clearance 
#' or fraction unbound in plasma) for the the chemical specified by argument "chem.name", "dtxsid", 
#' or chem.cas from the table \code{\link{chem.physical_and_invitro.data}}.
#' This function looks for species-specific values based on the argument "species".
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
#' User can request via argument param (case-insensitive):
#' \tabular{lll}{
#' \strong{Parameter} \tab \strong{Description} \tab \strong{Units} \cr
#'  [SPECIES].Clint \tab  (Primary hepatocyte suspension) 
#' intrinsic hepatic clearance. \emph{Entries with comma separated values are Bayesian estimates of
#' the Clint distribution - displayed as the median, 95th credible interval
#' (that is quantile 2.5 and 97.5, respectively), and p-value.} \tab  uL/min/10^6 hepatocytes \cr                   
#'  [SPECIES].Clint.pValue \tab  Probability that there is no clearance observed.
#'  Values close to 1 indicate clearance is not statistically significant. \tab  none \cr       
#'  [SPECIES].Caco2.Pab \tab  Caco-2 Apical-to-Basal Membrane Permeability \tab  10^-6 cm/s \cr            
#'  [SPECIES].Fabs \tab  In vivo measured fraction of an oral dose of chemical 
#' absorbed from the gut lumen into the gut \tab  unitless fraction \cr            
#'  [SPECIES].Fgut \tab  In vivo measured fraction of an oral dose of chemical 
#' that passes gut metabolism and clearance \tab  unitless fraction \cr          
#'  [SPECIES].Foral \tab  In vivo measued fractional systemic bioavailability of 
#' an oral dose, modeled as he product of Fabs * Fgut * Fhep (where Fhep is 
#' first pass hepatic metabolism). \tab  unitless fraction \cr
#'  [SPECIES].Funbound.plasma \tab  Chemical fraction unbound in presence of 
#' plasma proteins (fup). \emph{Entries with comma separated values are Bayesian estimates of
#' the fup distribution - displayed as the median and 95th credible interval
#' (that is quantile 2.5 and 97.5, respectively).} \tab  unitless fraction \cr
#'  [SPECIES].Rblood2plasma \tab  Chemical concentration blood to plasma ratio \tab  unitless ratio \cr       
#' }
#' 
#' @param param The desired parameters, a vector or single value.
#' 
#' @param chem.name The chemical names that you want parameters for, a vector or single value
#' 
#' @param chem.cas The chemical CAS numbers that you want parameters for, a vector or single value
#' 
#' @param dtxsid EPA's 'DSSTox Structure ID (https://comptox.epa.gov/dashboard)  
#' 
#' @param cichem Internal chemical identifier code
#' 
#' @param species Species desired (either "Rat", "Rabbit", "Dog", "Mouse", or
#' default "Human"). 
#' 
#' @seealso \code{\link{chem.physical_and_invitro.data}} 
#' 
#' @seealso \code{\link{get_physchem_param}} 
#' 
#' @seealso \code{\link{add_chemtable}} 
#'
#' @return The parameters, either a single value, a named list for a single chemical, or a list of lists
#' 
#' @author John Wambaugh and Robert Pearce
#'
#' @concept model parameterization
#' @concept literature data retrieval
#' @concept in vitro toxicokinetic properties
#' 
#' @import utils
#' 
#' @export get_invitroPK_param 
get_invitroPK_param <- function(
                    param,
                    species,
                    chem.name=NULL,
                    chem.cas=NULL,
                    dtxsid=NULL,
                    cichem=NULL)
{
  ## R CMD check errors ##
  chem_id_fk <- NULL
  parameter <- NULL
  value <- NULL
  synonym_formal <- NULL
  ## End R CMD check errors ##

  # Use get_chem_id for vectorized lookup
  chem_lookup <- get_chem_id(
    chem.cas = chem.cas,
    chem.name = chem.name,
    dtxsid = dtxsid,
    cichem = cichem,
    internal.chem.id = TRUE
  )

  chem_id <- chem_lookup$chem_id 
  
  # Format species:
  species <- trimws(tolower(species))
  species <- sub("(^.)", "\\U\\1", species, perl = TRUE)

  # Format param:
  PREFERRED_CAPITALIZATIION <- c("Clint", "Clint.pValue", "Caco2.Pab", "Fabs", "Fgut", "Foral", "Funbound.plasma", "Rblood2plasma")
  if (tolower(param) %in% tolower(PREFERRED_CAPITALIZATIION)) {
    param <- PREFERRED_CAPITALIZATIION[which(tolower(PREFERRED_CAPITALIZATIION) == tolower(param))]
  } else {
    stop(paste("Parameter", param, "not recognized. Please use one of the following: ", paste(PREFERRED_CAPITALIZATIION, collapse = ", "), "."))
  }

  # Attempt to get the parameter value
  param_value <-   chem.physical_and_invitro.data$invitrotk %>%
    dplyr::filter(chem_id_fk == chem_id,
      parameter == !!param,
      species == !!species) %>%
      dplyr::pull(value)
  
  if (length(param_value) == 0) {
    stop(paste("Parameter", param, "not found for chemical",
    chem.physical_and_invitro.data$synonyms %>%
      dplyr::filter(chem_id_fk == chem_id) %>%
      dplyr::first() %>%
      dplyr::pull(synonym_formal),
      "and species", species, "."))
  }
  
  # Handle multi-value parameters and convert to appropriate type
  # Check to see if the parameter is a Clint value with four values separated by
  # commas (median, l95, u95, pvalue):
  if (param == "Clint" & 
      (nchar(param_value) - nchar(gsub(",", "", param_value))) == 3) {
    return(param_value)
  } 
  # Check to see if the parameter is a Caco2.Pab or Funbound.plasma with three
  # values separated by commas (median, l95, u95):
  else if (param %in% c("Caco2.Pab", "Funbound.plasma") & 
           (nchar(param_value) - nchar(gsub(",", "", param_value))) == 2) {
    return(param_value)
  } 
  # Otherwise attempt to coerce the value to a numeric:
  else if (!is.na(as.numeric(param_value))) {
    return(as.numeric(param_value))
  } else {
    # Return as-is if not numeric
    return(param_value)
  }
}

