#' Check for sufficient model parameters
#'
#' @description
#' This function halt model evaluation if not all the needed parameters
#' (as specified in the modelinfo_[MODEL].r file) are available. The function uses
#' \code{\link{get_cheminfo}}, so if the chemical has been checked against that
#' function already then evaluation should proceed as expected. If you do not
#' have the parameters you need and are using a non-human
#' species try default.to.human = TRUE (there are many more values for human than
#' any other species). If working in human, try first using
#' \code{\link{load_dawson2021}}, \code{\link{load_sipes2017}}, or
#' \code{\link{load_pradeep2020}}.
#'
#' @param chem.cas Chemical Abstract Services Registry Number (CAS-RN) -- if
#'  parameters is not specified then the chemical must be identified by either
#'  CAS, name, or DTXISD
#'
#' @param chem.name Chemical name (spaces and capitalization ignored) --  if
#'  parameters is not specified then the chemical must be identified by either
#'  CAS, name, or DTXISD
#'
#' @param dtxsid EPA's DSSTox Structure ID (\url{https://comptox.epa.gov/dashboard})
#'  -- if parameters is not specified then the chemical must be identified by
#' either CAS, name, or DTXSIDs
#'
#' @param species Species desired (either "Rat", "Rabbit", "Dog", "Mouse", or
#' default "Human").
#'
#' @param model Model to be checked, modelinfo files specify the requrements of each model.
#'
#' @param default.to.human Substitutes missing fraction of unbound plasma with
#' human values if true.
#'
#' @param class.exclude Exclude chemical classes identified as outside of
#' domain of applicability by relevant modelinfo_[MODEL] file (default TRUE).
#'
#' @param physchem.exclude Exclude chemicals on the basis of physico-chemical
#' properties (currently only Henry's law constant) as specified by
#' the relevant modelinfo_[MODEL] file (default TRUE).
#'
#' @param target.env The environment where the new
#' chem.physical_and_invitro.data is loaded. Defaults to global environment.
#'
#' @return Stops code from running if all parameters needed for model
#' are not available, otherwise does nothing.
#'
#' @author john Wambaugh
#'
#' @concept standard model tools
#'
#' @seealso \code{\link{get_cheminfo}}
check_model <- function(
  chem.name = NULL,
  chem.cas = NULL,
  dtxsid = NULL,
  model = NULL,
  species = NULL,
  class.exclude = TRUE,
  physchem.exclude = TRUE,
  default.to.human = FALSE,
  target.env = .GlobalEnv
) {
  out <- get_chem_id(
    dtxsid = dtxsid,
    chem.cas = chem.cas,
    chem.name = chem.name
  )
  dtxsid <- out$dtxsid
  chem.cas <- out$chem.cas
  chem.name <- out$chem.name

  # NOTE: check_model() used to maintain its own good.chems cache, keyed and
  # stored separately from the one used by get_cheminfo(). That duplicate
  # cache was not reliably invalidated when chem.physical_and_invitro.data
  # changed (e.g. via load_sipes2017()/add_chemtable()), which could cause
  # check_model() to report stale results for chemicals whose data had just
  # been updated. check_model() now relies entirely on get_cheminfo()'s own
  # cache (a single global-environment cache shared by both functions and
  # invalidated together -- see get_cheminfo(), add_chemtable(),
  # reset_httk(), get_2023pfasinfo(), and .onAttach()).
  good.chems <- get_cheminfo(
    info = c("Compound", "CAS", "DTXSID"),
    model = model,
    species = species,
    class.exclude = class.exclude,
    physchem.exclude = physchem.exclude,
    suppress.messages = TRUE
  )

  if (tolower(species) != "human" & default.to.human) {
    good.chems.human <- get_cheminfo(
      info = c("Compound", "CAS", "DTXSID"),
      model = model,
      species = "Human",
      class.exclude = class.exclude,
      physchem.exclude = physchem.exclude,
      suppress.messages = TRUE
    )
    good.chems <- dplyr::bind_rows(good.chems, good.chems.human) %>%
      dplyr::distinct()
  }

  if (
    any(c(
      dtxsid %in% dplyr::pull(good.chems, "DTXSID"),
      chem.cas %in% dplyr::pull(good.chems, "CAS"),
      chem.name %in% dplyr::pull(good.chems, "Compound")
    ))
  ) {
    return()
  }

  if (tolower(species) != "human" & !default.to.human) {
    good.chems.human <- get_cheminfo(
      info = c("Compound", "CAS", "DTXSID"),
      model = model,
      species = "Human",
      class.exclude = class.exclude,
      physchem.exclude = physchem.exclude,
      suppress.messages = TRUE
    )
    if (
      any(c(
        dtxsid %in% dplyr::pull(good.chems.human, "DTXSID"),
        chem.cas %in% dplyr::pull(good.chems.human, "CAS"),
        chem.name %in% dplyr::pull(good.chems.human, "Compound")
      ))
    ) {
      stop(paste0(
        "Chemical CAS: ",
        chem.cas,
        ", DTXSID: ",
        dtxsid,
        ", named: ",
        chem.name,
        " has insufficient parameters for model ",
        model,
        " in ",
        species,
        ". Try setting default.to.human=TRUE. See also help(get_cheminfo)"
      ))
    }
  }

  good.chems.nophyschem <- get_cheminfo(
    info = c("Compound", "CAS", "DTXSID"),
    model = model,
    species = species,
    class.exclude = class.exclude,
    physchem.exclude = FALSE,
    suppress.messages = TRUE
  )
  if (
    any(c(
      dtxsid %in% dplyr::pull(good.chems.nophyschem, "DTXSID"),
      chem.cas %in% dplyr::pull(good.chems.nophyschem, "CAS"),
      chem.name %in% dplyr::pull(good.chems.nophyschem, "Compound")
    ))
  ) {
    stop(paste0(
      "Chemical CAS: ",
      chem.cas,
      ", DTXSID: ",
      dtxsid,
      ", named: ",
      chem.name,
      " is outside the physico-chemical property domain for model ",
      model,
      ". See help(get_cheminfo)."
    ))
  }

  good.chems.noclass <- get_cheminfo(
    info = c("Compound", "CAS", "DTXSID"),
    model = model,
    species = species,
    class.exclude = FALSE,
    physchem.exclude = TRUE,
    suppress.messages = TRUE
  )
  if (
    any(c(
      dtxsid %in% dplyr::pull(good.chems.noclass, "DTXSID"),
      chem.cas %in% dplyr::pull(good.chems.noclass, "CAS"),
      chem.name %in% dplyr::pull(good.chems.noclass, "Compound")
    ))
  ) {
    stop(paste0(
      "Chemical CAS: ",
      chem.cas,
      ", DTXSID: ",
      dtxsid,
      ", named: ",
      chem.name,
      " is outside the chemical class domain for model ",
      model,
      ". See help(get_cheminfo)."
    ))
  }

  stop(paste0(
    "Chemical CAS: ",
    chem.cas,
    ", DTXSID: ",
    dtxsid,
    ", named: ",
    chem.name,
    " has insufficient parameters for model ",
    model,
    ". See help(get_cheminfo)."
  ))
}
#' Clear the get_cheminfo/check_model good.chems cache
#'
#' @description
#' Clears the cache of good.chems used by get_cheminfo() and check_model()
#' for faster lookups. This single cache (stored in the global environment
#' as \code{good.chem.cache}) is shared by both functions. Call this function
#' after loading new chemical data with functions like load_sipes2017(),
#' load_pradeep2020(), etc., if you have manually modified
#' chem.physical_and_invitro.data outside of add_chemtable() /
#' reset_httk() (both of which already clear this cache automatically).
#'
#' @keywords internal
#'
#' @return NULL (invisibly)
clear_chem_cache <- function() {
  if (exists("good.chem.cache", envir = globalenv())) {
    cache <- get("good.chem.cache", envir = globalenv())
    rm(list = ls(envir = cache), envir = cache)
  }
  invisible(NULL)
}
