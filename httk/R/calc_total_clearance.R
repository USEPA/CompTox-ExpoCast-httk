#' Calculate the total plasma clearance
#' 
#' This function calculates the total clearance rate using the oral analytic
#' solution for the steady state plasma concentration (see 
#' \code{\link{calc_analytic_css}}) adjusted for oral
#' bioavailability (see \code{\link{calc_fbio.oral}}):
#' \ifelse{html}{\out{Cl<sub>tot</sub> = F<sub>bio</sub> / C<sub>ss</sub}}{\deqn{Cl_{tot} = F_{bio} / C_{ss}}}
#' 
#' \code{\link{calc_fbio.oral}} is only called if the parameters
#' "Fabsgut" and "hepatic.bioavailability" are not available in the parameter
#' list for the selected model.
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
#' @param model The model used to calculate total clearance 
#'   (defaults to "sumclearances")
#' 
#' @param species Species desired (either "Rat", "Rabbit", "Dog", "Mouse", or
#' default "Human"). 
#' 
#' @param suppress.messages Whether or not the output message is suppressed.
#' 
#' @param parameterize.args.list Additional parameters passed to the model
#'   parameterization function (other than chemical identifier, `species`,
#'   and `suppress.messages`)
#' 
#' @param ... Additional parameters passed to both
#'   \code{\link{calc_analytic_css}} and \code{\link{calc_fbio.oral}}.
#' 
#' @return \item{Total Clearance}{Units of L/h/kg BW.}
#' 
#' @author John Wambaugh
#' 
#' @concept basic toxicokinetic parameters
#' @concept standard model tools
#' @concept physiological parameters
#' 
#' @examples
#' calc_total_clearance(chem.name="Ibuprofen")
#' \donttest{ 
#' calc_total_clearance(chem.name="bisphenola")
#' 
#' calc_total_clearance(chem.name="bisphenola",species="monkey",
#'   parameterize.args.list=list(default.to.human=TRUE))
#'   
#' calc_total_clearance(dtxsid="DTXSID7040150",model="pfas1compartment")
#' 
#' calc_total_clearance(dtxsid="DTXSID7040150",model="pfas1compartment",species="Rat")
#' 
#' calc_total_clearance(dtxsid="DTXSID7040150",model="pfas1compartment",species="mouse")
#' 
#' calc_total_clearance(dtxsid="DTXSID7040150",model="pfas1compartment",species="monkey")
#' }
#' @export calc_total_clearance
calc_total_clearance <- function(chem.cas=NULL,
                                chem.name=NULL,
                                dtxsid=NULL,
                                parameters=NULL,
                                model="sumclearances",
                                suppress.messages=FALSE,
                                species="Human",
                                parameterize.args.list =list(),
                                ...
                                )

{
# get the parameters:
  if (is.null(parameters)) parameters <- do.call(
    parameterize_model,
    args=purrr::compact(c(
      list(
        chem.cas=chem.cas, 
        chem.name=chem.name, 
        dtxsid=dtxsid,
        model=model,
        species=species,
        suppress.messages=suppress.messages
        ),
      parameterize.args.list
      )
    ))

# For oral route of exposure total clearance is equal to f_bio/Css, 
# so calculate mg/L Css for 1 mg/kg/day dose:
  Css <- do.call(calc_analytic_css, 
                 args=purrr::compact(c(
                         list(parameters=parameters,
                              chem.cas=chem.cas, 
                              chem.name=chem.name, 
                              dtxsid=dtxsid,
                              model=model,
                              species=species,
                              output.units="mg/L",
                              suppress.messages=TRUE),
                          list(...)
                          )
                          )
                 ) # mg/L / mg/kg/day 
  if (all(c("Fabsgut","hepatic.bioavailability") %in% names(parameters)))
  {
    fbio <- parameters[["Fabsgut"]]*parameters[["hepatic.bioavailability"]]
  } else {
    fbio <- do.call(calc_fbio.oral,
                    args = c(list(parameters=parameters,
                                  chem.cas=chem.cas, 
                                  chem.name=chem.name, 
                                  dtxsid=dtxsid,
                                  model=model,
                                  species=species,
                                  suppress.messages=TRUE,
                                  class.exclude=FALSE,
                                  physchem.exclude=FALSE
                    ),
                    list(...)
                    )
    )
    fbio <- fbio$fbio.oral
  }
  clearance <- fbio/Css # L / kg / day
  
# Convert from 1/day to 1/h:
  clearance <- clearance/24

  if (!suppress.messages)
  {
    cat(paste(toupper(substr(species,1,1)),
      substr(species,2,nchar(species)),sep=''),
      "total clearance returned in units of L/h/kg BW.\n")
  }
  
  return(set_httk_precision(sapply(clearance, as.numeric)))
}
