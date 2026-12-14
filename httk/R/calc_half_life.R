#' Calculate the half-life for a toxicokinetic model
#' 
#' This function calculates the whole model chemical elimination half life. 
#' Half life is calculated using the elimination
#' rate from \code{\link{calc_elimination_rate}}:
#' \ifelse{html}{\out{t<sub>1/2</sub> = ln(2) / k<sub>elim</sub}}{\deqn{t_{1/2} = ln(2) / k_{elim}}}
#' 
#' Half-life is calculated using the total clearance 
#' (from \code{\link{calc_total_clearance}} based on the analytic steady-state
#' concentration (see \code{\link{calc_analytic_css}}), therefore this function
#' only works for models with an analytic steady-state solution
#' (see \code{\link{list_models}}). Further, a total volume of distribution
#' must be calculable for half-life to be estimated from clearance
#' (see \code{\link{calc_vdist}}).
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
#' @param model The model used to calculate elimination rate 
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
#' @param ... Additional parameters passed to 
#'   \code{\link{calc_elimination_rate}}. 
#'
#' @return \item{Half life}{Units of h.}
#'
#' @seealso \code{\link{calc_elimination_rate}}
#' @seealso \code{\link{calc_total_clearance}}
#' @seealso \code{\link{calc_analytic_css}}
#' @seealso \code{\link{calc_vdist}}
#' @seealso \code{\link{list_models}}
#' 
#' @author Sarah E. Davidson and John Wambaugh
#' 
#' @concept basic toxicokinetic parameters
#' @concept standard model tools
#' 
#' @examples
#' calc_half_life(chem.cas="80-05-7")
#'\donttest{  
#' calc_half_life(chem.name="bisphenola",model="1compartment")
#'
#' calc_half_life(chem.name="Ibuprofen") 
#' 
#' calc_half_life(chem.name="bisphenola")
#' 
#' calc_half_life(chem.name="bisphenola",species="monkey",
#'   parameterize.args.list=list(default.to.human=TRUE))
#'   
#' calc_half_life(dtxsid="DTXSID7040150",model="pfas1compartment")
#' 
#' calc_half_life(dtxsid="DTXSID7040150",model="pfas1compartment",species="Rat")
#' 
#' calc_half_life(dtxsid="DTXSID7040150",model="pfas1compartment",species="mouse")
#' 
#' calc_half_life(dtxsid="DTXSID7040150",model="pfas1compartment",species="monkey")
#'
#' calc_half_life(chem.name="Bisphenol A",species="Rat")
#' 
#' calc_half_life(chem.cas="80-05-7")
#' 
#' # Volatiles are outside the domain of default model:
#' try(calc_half_life(
#'      chem.name="toluene",
#'      model="3compartmentss"))
#' 
#' # We can turn off physchem checking:
#' calc_half_life(
#'      chem.name="toluene",
#'      model="3compartmentss",
#'      parameterize.args.list=list(physchem.exclude=FALSE))
#'
#' # Or use an appropriate model for volatiles:
#' calc_half_life(
#'      chem.name="toluene",
#'      model="sumclearances")
#'
#' # PFAS are outside the domain:
#' try(calc_half_life(
#'      dtxsid="DTXSID8031865",
#'      model="sumclearances"))
#' 
#' # Can turn off chemical class checking:
#' calc_half_life(
#'   dtxsid="DTXSID8031865",
#'   model="sumclearances",
#'   parameterize.args.list=list(class.exclude=FALSE),
#'   suppress.messages=TRUE)
#' 
#' # For a metabolized compound, non-restrictive clearance should be faster:
#' h1 <- calc_half_life(
#'   chem.name="toluene",
#'   model="sumclearances",
#'   suppress.messages=TRUE)
#' h2 <- calc_half_life(
#'   chem.name="toluene",
#'   model="sumclearances",
#'   restrictive.clearance=FALSE,
#'   suppress.messages=TRUE)
#' # Check that h2 < h1:
#' if (!(h2 < h1)) stop("h2 not less than h1")
#' 
#' # Change species: 
#' calc_half_life(
#'   dtxsid="DTXSID8031865",
#'   species="rat",
#'   model="sumclearances",
#'   default.to.human=TRUE,
#'   parameterize.args.list=list(class.exclude=FALSE),
#'   suppress.messages=TRUE)
#'}
#'
#' @export calc_half_life
calc_half_life <- function(chem.cas = NULL, 
                            chem.name = NULL, 
                            dtxsid = NULL,
                            parameters = NULL,
                            species="Human",
                            model = "sumclearances", 
                            suppress.messages = FALSE,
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
  
  if ("kelim" %in% names(parameters))
  {
    elim_rate <- parameters[["kelim"]]
  } else {
    elim_rate <- do.call(calc_elimination_rate, 
                         args=c(list(parameters = parameters,
                                     chem.cas=chem.cas, 
                                     chem.name=chem.name, 
                                     dtxsid=dtxsid,
                                     model=model,
                                     species=species,
                                     suppress.messages = TRUE,
                                     parameterize.args.list = parameterize.args.list),
                                list(...))
    )
  }
  
  half_life <- log(2)/elim_rate # calculate the elimination rate
  
  if (!suppress.messages) cat(
      paste(toupper(substr(species,1,1)),
            substr(species,2,nchar(species)),sep=''),
            "half life returned in units of h.\n")
  
  return(set_httk_precision(as.numeric(half_life)))
}