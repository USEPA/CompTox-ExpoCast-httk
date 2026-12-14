#' Calculate the elimination rate for a toxicokinetic model
#' 
#' Elimination rate is calculated from the total clearance 
#' (\code{\link{calc_total_clearance}}) and the  
#' volume of distribution (\code{\link{calc_vdist}}):
#' \ifelse{html}{\out{k<sub>elim</sub> = Cl<sub>tot</sub> / V<sub>dist</sub}}{\deqn{k_{elim} = Cl_{tot} / V_{dist}}}
#' 
#' Total clearance is derived from the analytical 
#' steady-state solution (\code{\link{calc_analytic_css}}), 
#' therefore this function
#' only works for models with an analytic steady-state solution
#' (see \code{\link{list_models}}).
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
#' @param model The model used to calculate total clearance (defaults to 
#'   "sumclearances")
#'
#' @param species Species desired (either "Rat", "Rabbit", "Dog", "Mouse", or
#'   default "Human").
#' 
#' @param suppress.messages Whether or not the output message is suppressed.
#' 
#' @param parameterize.args.list Additional parameters passed to the model
#'   parameterization function (other than chemical identifier, `species`,
#'   and `suppress.messages`)
#' 
#' @param ... Additional parameters passed to \code{\link{calc_total_clearance}}.
#'
#' @return \item{Elimination rate}{Units of 1/h.}
#' 
#' @seealso \code{\link{calc_total_clearance}}
#' @seealso \code{\link{calc_analytic_css}}
#' @seealso \code{\link{calc_vdist}}
#' @seealso \code{\link{list_models}}
#' 
#' @author John Wambaugh
#' 
#' @references 
#' \insertRef{schmitt2008general}{httk}
#'
#' \insertRef{dawson2021qsar}{httk} 
#'
#' \insertRef{kilford2008hepatocellular}{httk} 
#'
#' @concept basic toxicokinetic parameters
#' @concept standard model tools
#' 
#' @examples
#' 
#' calc_elimination_rate(chem.name="Ibuprofen") 
#' 
#'\donttest{
#' calc_elimination_rate(chem.name="Bisphenol A")
#' 
#' calc_elimination_rate(chem.name="bisphenola",species="monkey",
#'   parameterize.args.list=list(default.to.human=TRUE))
#'   
#' calc_elimination_rate(dtxsid="DTXSID7040150",model="pfas1compartment")
#' 
#' calc_elimination_rate(dtxsid="DTXSID7040150",model="pfas1compartment",species="Rat")
#' 
#' calc_elimination_rate(dtxsid="DTXSID7040150",model="pfas1compartment",species="mouse")
#' 
#' calc_elimination_rate(dtxsid="DTXSID7040150",model="pfas1compartment",species="monkey")
#' 
#' calc_elimination_rate(chem.name="Bisphenol A",species="Rat")
#'
#' # non-restrictive clearance should be faster:
#' kelim1 <- calc_elimination_rate(chem.cas="80-05-7")
#' kelim2 <- calc_elimination_rate(chem.cas="80-05-7", 
#'                                 restrictive.clearance=FALSE)
#' if (!(kelim2 > kelim1)) stop("kelim2 is not faster than kelim1")
#'}
#'
#' @export calc_elimination_rate
calc_elimination_rate <- function(chem.cas=NULL,
                                  chem.name=NULL,
                                  dtxsid=NULL,
                                  parameters=NULL,
                                  species="Human",
                                  model="sumclearances",
                                  suppress.messages=FALSE,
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
  
  if ('Vdist' %in% names(parameters))
  {
    Vd <- parameters[['Vdist']]
  } else {
    Vd <- do.call(calc_vdist, 
                  args=c(list(parameters=parameters,
                              chem.cas=chem.cas, 
                              chem.name=chem.name, 
                              dtxsid=dtxsid,
                              model=model,
                              species=species,
                              suppress.messages=TRUE
                  )
                  )
    ) 
  } # L/kgBW 
    
  clearance <- do.call(calc_total_clearance, 
                       args = c(list(
                         parameters=parameters,
                         model=model,
                         suppress.messages=TRUE
                       ),
                       list(...)
                       ) 
  ) #L/h/kgBW
  elim_rate <- as.numeric(clearance/Vd)

  if (!suppress.messages) cat(paste(
      toupper(substr(species,1,1)),
      substr(species,2,nchar(species)),sep=''),
      "elimination rate returned in units of 1/h.\n")

  return(set_httk_precision(elim_rate))
}
