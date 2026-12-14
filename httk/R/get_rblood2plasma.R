#' Get ratio of the blood concentration to the plasma concentration.
#'
#' This function attempts to retrieve a measured species- and chemical-specific
#' blood:plasma concentration ratio.
#'
#' A value of NA is returned when the requested value is unavailable.  Values
#' are retrieved from chem.physical_and_invitro.data$invitrotk.
#'
#' @param chem.name Either the chemical name or the CAS number must be
#' specified.
#' @param chem.cas Either the CAS number or the chemical name must be
#' specified.
#' @param dtxsid EPA's 'DSSTox Structure ID (https://comptox.epa.gov/dashboard)
#' the chemical must be identified by either CAS, name, or DTXSIDs
#' @param species Species desired (either "Rat", "Rabbit", "Dog", "Mouse", or
#' default "Human").
#' @param default.to.human Substitutes missing animal values with human values
#' if true.
#'
#' @param suppress.messages Whether or not the output message is suppressed.
#'
#' @author Robert Pearce
#'
#' @concept model parameterization
#' @concept literature data retrieval
#' @concept physiological properties
#'
#' @return
#' A numeric value for the steady-state ratio of chemical concentration in blood
#' to plasma
#'
#' @examples
#'
#' get_rblood2plasma(chem.name="Bisphenol A")
#' get_rblood2plasma(chem.name="Bisphenol A",species="Rat")
#'
#' @export get_rblood2plasma

get_rblood2plasma <- function(
  chem.name = NULL,
  chem.cas = NULL,
  dtxsid = NULL,
  species = 'Human',
  default.to.human = FALSE,
  suppress.messages = FALSE
) {
  #R CMD CHECK throws notes about "no visible binding for global variable", for
  #each time a data.table column name is used without quotes. To appease R CMD
  #CHECK, a variable has to be created for each of these column names and set to
  #NULL. Note that within the data.table, these variables will not be NULL! Yes,
  #this is pointless and annoying.
  CAS <- NULL
  #End R CMD CHECK appeasement.

  # We need to describe the chemical to be simulated one way or another:
  if (
    is.null(chem.cas) &
      is.null(chem.name) &
      is.null(dtxsid)
  ) {
    stop('chem.name, chem.cas, or dtxsid must be specified.')
  }

  # Look up the chemical name/CAS, depending on what was provide:
  out <- get_chem_id(
    chem.cas = chem.cas,
    chem.name = chem.name,
    dtxsid = dtxsid
  )
  chem.cas <- out$chem.cas
  chem.name <- out$chem.name
  dtxsid <- out$dtxsid

  Rblood2plasma <-
    suppressWarnings(as.numeric(try(
      get_invitroPK_param(
        param = 'Rblood2plasma',
        species = species,
        chem.cas = chem.cas,
        chem.name = chem.name,
        dtxsid = dtxsid
      ),
      silent = TRUE
    )))

  if (
    default.to.human &
      is.na(Rblood2plasma) &
      tolower(species) != 'human'
  ) {
    Rblood2plasma <- as.numeric(try(
      get_invitroPK_param(
        param = 'Rblood2plasma',
        species = 'Human',
        chem.cas = chem.cas,
        chem.name = chem.name,
        dtxsid = dtxsid
      ),
      silent = TRUE
    ))
    if (!is.na(Rblood2plasma) & !suppress.messages) {
      warning('Human in vivo Rblood2plasma substituted for missing value.')
    }
  }

  return(Rblood2plasma)
}
