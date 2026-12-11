#' Retrieve a parameter from a parameter list
#' 
#' This function throws an error is a needed parameter is missing from a
#' parameter list.
#' 
#' @param param.name Name of parameter whose value is to be returned.
#' 
#' @param Params List of parameters
#' 
#' @param calling,func Name of function in which get_param was invoked.
#' 
#' @param default A default value to be returned if parameter is unavailable. 
#' 
#' @keywords internal 
#' 
get_param <- function(param.name,
                      Params,
                      calling.func,
                      default=NULL)
{
  if (is.null(Params[[param.name]]))
  {
    if (is.null(default)) stop(paste("Parameter",
                                     param.name,
                                     "needed in",
                                     calling.func))
    else return(default)
  } else return(Params[[param.name]])
}