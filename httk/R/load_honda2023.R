#' Load Caco2 pereneability QSPR predictions from Honda et al. 2025
#'
#' This function returns an updated version of
#' \code{\link{chem.physical_and_invitro.data}}
#' that includes Caco2 Pab predictions from the Random Forest quantitative
#' structure-property relationship (QSPR) models developed and
#' presented in \insertCite{honda2025impact}{httk}, included in table
#' \code{\link{honda2023.qspr}}.
#'
#' Note that because Pab is not required for most HTTK models, changing
#' the number of chemicals for which a value is available will not change the
#' number of chemicals which are listed with the \code{\link{get_cheminfo}}
#' command. Use the command \code{\link{reset_httk}} to return to the initial
#' (measured only) \code{\link{chem.physical_and_invitro.data}} (for all
#' parameters).
#'
#' @param overwrite Only matters if load.image=FALSE. If overwrite=TRUE then
#' existing data in chem.physical_and_invitro.data will be replaced by any
#' prediction in \insertCite{honda2025impact}{httk} that is for the same chemical and
#' property. If overwrite=FALSE (DEFAULT) then new data for the same chemical
#' and property are ignored.
#'
#' @param exclude_oad Include the chemicals only within the applicability domain.
#' If exclude_oad=TRUE (DEFAULT) chemicals outside the applicability domain do not
#' have their predicted values loaded.
#'
#' @param chem_include A vector of CAS numbers indicating only the chemicals to
#' be included in the loading process. If set to `NULL` all applicable chemicals are
#' loaded. (Default is `NULL`.)
#'
#' @param target.env The environment where the new
#' \code{\link{chem.physical_and_invitro.data}} is loaded. Defaults to global environment.
#'
#' @param suppress.messages Logical. If TRUE, messages about the loading process are not printed to the console. Default is FALSE.
#'
#' @return \item{data.frame}{An updated version of
#' \code{\link{chem.physical_and_invitro.data}}.}
#'
#' @seealso \code{\link{reset_httk}}
#' @seealso \code{\link{get_cheminfo}}
#'
#' @author John Wambaugh
#'
#' @examples
#'
#' \donttest{
#' # For chemicals with Honda et al. (2025) Caco2 Pab QSPR predictions,
#' # add them to our chemical information wherever measured values are
#' # unavailable:
#' load_honda2025()
#'
#' # Or, for chemicals with Honda et al. (2025) QSPR predictions, add them to
#' # our chemical information but overwrite measured values where we had them:
#' load_honda2025(overwrite=TRUE)
#'
#' # Now let us reset the chemical data to the initial version:
#' reset_httk()
#' }
#'
#' @references
#' \insertAllCited{}
#'
#' @export load_honda2025
#' @export load_honda2023
load_honda2025 <- function(
  overwrite = FALSE,
  exclude_oad = TRUE,
  chem_include = NULL,
  target.env = .GlobalEnv,
  suppress.messages = FALSE
) {
  #R CMD CHECK throws notes about "no visible binding for global variable", for
  #each time a data.table column name is used without quotes. To appease R CMD
  #CHECK, a variable has to be created for each of these column names and set to
  #NULL. Note that within the data.table, these variables will not be NULL! Yes,
  #this is pointless and annoying.
  Pab.Pred.AD <- NULL
  #End R CMD CHECK appeasement.

  if (!suppress.messages) {
    cat("Loading Caco2 Pab QSPR predictions from Honda et al. (2025)...\n")
    cat(paste(
      "Chemicals outside the applicabilty domain will",
      ifelse(exclude_oad, "", " not"),
      " be excluded when predictions are loaded.\n",
      sep = ""
    ))
  }
  if (exclude_oad) {
    tmp_honda2023 <- subset(httk::honda2023.qspr, Pab.Pred.AD == 1)
    if (!suppress.messages) {
      cat(paste(
        nrow(httk::honda2023.qspr) - nrow(tmp_honda2023),
        "chemicals excluded.\n"
      ))
    }
  } else {
    tmp_honda2023 <- httk::honda2023.qspr
  }
  # check whether there is any information on specific chemicals to include
  if (!is.null(chem_include)) {
    tmp_honda2023 <- httk_chem_subset(
      tmp_honda2023,
      chem_include = chem_include
    )
  }

  if (!suppress.messages) {
    cat(paste("Loading predictions for", dim(tmp_honda2023)[1], "chemicals.\n"))
    cat(paste(
      "Existing data are",
      ifelse(overwrite, "", " not"),
      " being overwritten.\n",
      sep = ""
    ))
    cat("Please wait...\n")
  }
  assign(
    "chem.physical_and_invitro.data",
    add_chemtable(
      tmp_honda2023,
      current.table = chem.physical_and_invitro.data,
      data.list = list(
        DTXSID = 'DTXSID',
        CAS = "CAS",
        # Confidence intervals were calculated in Honda Vignette 3 from the ranges
        # of the bins in the training set:
        Caco2.Pab = "Pab.Quant.Pred"
      ),
      reference = 'Honda 2025 QSPR',
      species = "Human",
      overwrite = overwrite,
      type = "predicted",
      suppress.messages = TRUE
    ),
    envir = target.env
  )
}

#' @describeIn load_honda2025 Load Caco2 pereneability QSPR predictions from Honda et al. 2025
load_honda2023 <- function(
  overwrite = FALSE,
  exclude_oad = TRUE,
  chem_include = NULL,
  target.env = .GlobalEnv,
  suppress.messages = FALSE
) {
  if (!suppress.messages) {
    cat(
      "Honda et al. manuscript was originally submitted in December 2023 but was published in January 2025.\n"
    )
  }
  load_honda2025(
    overwrite = overwrite,
    exclude_oad = exclude_oad,
    chem_include = chem_include,
    target.env = target.env,
    suppress.messages = suppress.messages
  )
}
