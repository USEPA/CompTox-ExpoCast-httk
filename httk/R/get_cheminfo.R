#' Fast long-to-wide pivot taking the first value per id/name pair
#'
#' Internal helper used by \code{\link{get_cheminfo}} to replace
#' \code{tidyr::pivot_wider(..., values_fn = dplyr::first, values_fill = NA)}
#' with a much faster matrix-based implementation. tidyr's pivot_wider incurs
#' substantial overhead from its generic duplicate-handling/values_fn
#' machinery, which dominates runtime on httk's larger chemprop table
#' (~167k rows); this function gives an identical result (one row per
#' distinct id, one column per distinct name, first value kept for
#' duplicated id/name pairs, NA for missing combinations) much faster.
#'
#' @param data A long-format data frame with id, name, and value columns.
#' @param id_col Name of the column identifying each output row.
#' @param name_col Name of the column whose distinct values become output
#' column names.
#' @param value_col Name of the column supplying output cell values.
#'
#' @return A data frame with one row per distinct value of \code{id_col}
#' and one column per distinct value of \code{name_col}.
#'
#' @keywords internal
wide_pivot_first <- function(data, id_col, name_col, value_col) {
  ids <- unique(data[[id_col]])
  names_vec <- unique(data[[name_col]])
  # Keep only the first occurrence of each id/name pair (matches
  # values_fn = dplyr::first behavior):
  data <- data[!duplicated(data[c(id_col, name_col)]), ]
  id_idx <- match(data[[id_col]], ids)
  name_idx <- match(data[[name_col]], names_vec)
  m <- matrix(
    NA_character_,
    nrow = length(ids),
    ncol = length(names_vec),
    dimnames = list(NULL, names_vec)
  )
  m[cbind(id_idx, name_idx)] <- as.character(data[[value_col]])
  result <- data.frame(ids, m, stringsAsFactors = FALSE, check.names = FALSE)
  colnames(result)[1] <- id_col
  result
}

#' Retrieve chemical information available from HTTK package
#'
#' This function lists information on all the chemicals within HTTK for which
#' there are sufficient data for the specified model and species.
#' By default the function returns only CAS (that is, info="CAS").
#' The type of information available includes chemical identifiers
#' ("Compound", "CAS", "CICHEM", "DTXSID"), in vitro
#' measurements ("Clint", "Clint.pvalue", "Funbound plasma", "Rblood2plasma"),
#' and physico-chemical information ("Formula", "logMA", "logP", "MW",
#' "pKa_Accept", "pKa_Donor"). The argument "info" can be a single type of
#' information, "all" information, or a vector of specific types of information.
#' The argument "model" defaults to
#' "3compartmentss" and the argument "species" defaults to "human".
#' Since different models have different
#' requirements and not all chemicals have complete data, this function will
#' return different numbers of chemicals depending on the model specified. If
#' a chemical is not listed by get_cheminfo then either the in vitro or
#' physico-chemical data needed are currently missing (but could potentially
#' be added using \code{\link{add_chemtable}}.
#'
#' When default.to.human is set to TRUE, and the species-specific data,
#' Funbound.plasma and Clint, are missing from
#' \code{\link{chem.physical_and_invitro.data}}, human values are given instead.
#'
#' In some cases the rapid equilibrium dialysis method \insertCite{waters2008validation}{httk}
#' fails to yield detectable concentrations for the free fraction of chemical.
#' In those cases we assume the compound is highly bound (that is, Fup approaches
#' zero). For some calculations (for example, steady-state plasma concentration)
#' there is precedent \insertCite{rotroff2010incorporating}{httk} for using half the average limit
#' of detection, that is, 0.005. We do not recommend using other models where
#' quantities like partition coefficients must be predicted using Fup. We also
#' do not recommend including the value 0.005 in training sets for Fup predictive
#' models.
#'
#' \strong{Note} that in some cases the \strong{Funbound.plasma} (fup) and the
#' \strong{intrinsic clearance} (clint) are
#' \emph{provided as a series of numbers separated by commas}. These values are the
#' result of Bayesian analysis and characterize a distribution: the first value
#' is the median of the distribution, while the second and third values are the
#' lower and upper 95th percentile (that is quantile 2.5 and 97.5) respectively.
#' For intrinsic clearance a fourth value indicating a p-value for a decrease is
#' provided. Typically 4000 samples were used for the Bayesian analysis, such
#' that a p-value of "0" is equivalent to "<0.00025". See
#' \insertCite{wambaugh2019assessing;textual}{httk}
#' for more details. If argument median.only == TRUE then only the median is
#' reported for parameters with Bayesian analysis distributions. If the 95%
#' credible interval spans the range of 0.1 to 0.9 and fup.ci.cutoff is set to TRUE,
#' i.e., the default setting, then the Fup is treated as too uncertain and
#' the value NA is given.
#'
#' @param info A single character vector (or collection of character vectors)
#' from "Compound", "CAS", "CICHEM", "DTXSID", "logP", "pKa_Donor", "pKa_Accept", "MW", "Clint",
#' "Clint.pValue", "Funbound.plasma", "Formula", or "Substance_Type". info="all"
#' gives all information for the model and species.
#'
#' @param species Species desired (either "Rat", "Rabbit", "Dog", "Mouse", or
#' default "Human").
#'
#' @param model Model used in calculation, 'pbtk' for the multiple compartment
#' model, '1compartment' for the one compartment model, '3compartment' for
#' three compartment model, '3compartmentss' for the three compartment model
#' without partition coefficients, or 'schmitt' for chemicals with logP and
#' fraction unbound (used in predict_partitioning_schmitt).
#'
#' @param default.to.human Substitutes missing values with human values if
#' true.
#'
#' @param median.only Use median values only for fup and clint.  Default is FALSE.
#'
#' @param fup.ci.cutoff Boolean eliminating uncertain fup estimates.
#' If TRUE, fup values whose 95% credible interval
#' spans 0.1 to 0.9 (or more) are eliminated. (Default value is TRUE.)
#'
#' @param clint.pvalue.threshold Hepatic clearance for chemicals where the in
#' vitro clearance assay result has a p-values greater than the threshold are
#' set to zero.
#'
#' @param physchem.exclude Exclude chemicals on the basis of physico-chemical
#' properties (currently only Henry's law constant) as specified by
#' the relevant modelinfo_[MODEL] file (default TRUE).
#'
#' @param class.exclude Exclude chemical classes identified as outside of
#' domain of applicability by the relevant modelinfo_[MODEL] file (default TRUE).
#'
#' @param suppress.messages Whether or not the output messages are suppressed
#' (default FALSE).
#'
#' @return \item{vector/data.table}{Table (if info has multiple entries) or
#' vector containing a column for each valid entry
#' specified in the argument "info" and a row for each chemical with sufficient
#' data for the model specified by argument "model":
#' \tabular{lll}{
#' \strong{Column} \tab \strong{Description} \tab \strong{units} \cr
#' Compound \tab The preferred name of the chemical compound \tab none \cr
#' CAS \tab The preferred Chemical Abstracts Service Registry Number \tab none \cr
#' CICHEM \tab Chemical Inventory Catalog (CIC) identifier from EPA Dashboard \tab none \cr
#' DTXSID \tab DSSTox Structure ID
#' (\url{https://comptox.epa.gov/dashboard}) \tab none \cr
#' logP \tab The log10 octanol:water partition coefficient\tab log10 unitless ratio \cr
#' MW \tab The chemical compound molecular weight \tab g/mol \cr
#' pKa_Accept \tab The hydrogen acceptor equilibria concentrations
#' \tab logarithm \cr
#' pKa_Donor \tab The hydrogen donor equilibria concentrations
#'  \tab logarithm \cr
#' [SPECIES].Clint \tab (Primary hepatocyte suspension)
#' intrinsic hepatic clearance. \emph{Entries with comma separated values are Bayesian estimates of
#' the Clint distribution - displayed as the median, 95th credible interval
#' (that is quantile 2.5 and 97.5, respectively), and p-value.} \tab uL/min/10^6 hepatocytes \cr
#' [SPECIES].Clint.pValue \tab Probability that there is no clearance observed.
#' Values close to 1 indicate clearance is not statistically significant. \tab none \cr
#' [SPECIES].Funbound.plasma \tab Chemical fraction unbound in presence of
#' plasma proteins (fup). \emph{Entries with comma separated values are Bayesian estimates of
#' the fup distribution - displayed as the median and 95th credible interval
#' (that is quantile 2.5 and 97.5, respectively).} \tab unitless fraction \cr
#' [SPECIES].Rblood2plasma \tab Chemical concentration blood to plasma ratio \tab unitless ratio \cr
#' }
#' }
#'
#' @author John Wambaugh, Robert Pearce, and Sarah E. Davidson
#'
#' @concept cheminformatics
#' @concept standard model tools
#'
#'@references
#' \insertRef{rotroff2010incorporating}{httk}
#'
#' \insertRef{waters2008validation}{httk}
#'
#' \insertRef{wambaugh2019assessing}{httk}
#'
#' @examples
#'
#' \donttest{
#' # List all CAS numbers for which the 3compartmentss model can be run in humans:
#' get_cheminfo()
#'
#' get_cheminfo(info=c('compound','funbound.plasma','logP'),model='pbtk')
#' # See all the data for humans:
#' get_cheminfo(info="all")
#'
#' TPO.cas <- c("741-58-2", "333-41-5", "51707-55-2", "30560-19-1", "5598-13-0",
#' "35575-96-3", "142459-58-3", "1634-78-2", "161326-34-7", "133-07-3", "533-74-4",
#' "101-05-3", "330-54-1", "6153-64-6", "15299-99-7", "87-90-1", "42509-80-8",
#' "10265-92-6", "122-14-5", "12427-38-2", "83-79-4", "55-38-9", "2310-17-0",
#' "5234-68-4", "330-55-2", "3337-71-1", "6923-22-4", "23564-05-8", "101-02-0",
#' "140-56-7", "120-71-8", "120-12-7", "123-31-9", "91-53-2", "131807-57-3",
#' "68157-60-8", "5598-15-2", "115-32-2", "298-00-0", "60-51-5", "23031-36-9",
#' "137-26-8", "96-45-7", "16672-87-0", "709-98-8", "149877-41-8", "145701-21-9",
#' "7786-34-7", "54593-83-8", "23422-53-9", "56-38-2", "41198-08-7", "50-65-7",
#' "28434-00-6", "56-72-4", "62-73-7", "6317-18-6", "96182-53-5", "87-86-5",
#' "101-54-2", "121-69-7", "532-27-4", "91-59-8", "105-67-9", "90-04-0",
#' "134-20-3", "599-64-4", "148-24-3", "2416-94-6", "121-79-9", "527-60-6",
#' "99-97-8", "131-55-5", "105-87-3", "136-77-6", "1401-55-4", "1948-33-0",
#' "121-00-6", "92-84-2", "140-66-9", "99-71-8", "150-13-0", "80-46-6", "120-95-6",
#' "128-39-2", "2687-25-4", "732-11-6", "5392-40-5", "80-05-7", "135158-54-2",
#' "29232-93-7", "6734-80-1", "98-54-4", "97-53-0", "96-76-4", "118-71-8",
#' "2451-62-9", "150-68-5", "732-26-3", "99-59-2", "59-30-3", "3811-73-2",
#' "101-61-1", "4180-23-8", "101-80-4", "86-50-0", "2687-96-9", "108-46-3",
#' "95-54-5", "101-77-9", "95-80-7", "420-04-2", "60-54-8", "375-95-1", "120-80-9",
#' "149-30-4", "135-19-3", "88-58-4", "84-16-2", "6381-77-7", "1478-61-1",
#' "96-70-8", "128-04-1", "25956-17-6", "92-52-4", "1987-50-4", "563-12-2",
#' "298-02-2", "79902-63-9", "27955-94-8")
#' httk.TPO.rat.table <- subset(get_cheminfo(info="all",species="rat"),
#'  CAS %in% TPO.cas)
#'
#' httk.TPO.human.table <- subset(get_cheminfo(info="all",species="human"),
#'  CAS %in% TPO.cas)
#'
#' # create a data.frame with all the Fup values, we ask for model="schmitt" since
#' # that model only needs fup, we ask for "median.only" because we don't care
#' # about uncertainty intervals here:
#' fup.tab <- get_cheminfo(info="all",median.only=TRUE,model="schmitt")
#' # calculate the median, making sure to convert to numeric values:
#' median(as.numeric(fup.tab$Human.Funbound.plasma),na.rm=TRUE)
#' # calculate the mean:
#' mean(as.numeric(fup.tab$Human.Funbound.plasma),na.rm=TRUE)
#' # count how many non-NA values we have (should be the same as the number of
#' # rows in the table but just in case we ask for non NA values:
#' sum(!is.na(fup.tab$Human.Funbound.plasma))
#'
#' result1 <- length(get_cheminfo(suppress.messages = TRUE))
#' result1a <- length(get_cheminfo(class.exclude=FALSE, suppress.messages = TRUE))
#' # Does class filtering work?
#' result1a > result1
#' result1b <- length(get_cheminfo(physchem.exclude=FALSE, suppress.messages = TRUE))
#' # Does physchem filtering work?
#' result1b > result1
#' result1c <- length(get_cheminfo(fup.ci.cutoff=FALSE, suppress.messages = TRUE))
#' # Does fup.ci.cutoff filtering work?
#' result1c > result1
#' result2 <- dim(get_cheminfo(info=c("CAS", "Compound"), suppress.messages = TRUE))
#' result3 <- dim(get_cheminfo(info="all", suppress.messages = TRUE))
#' # Can I get a table with all the information for a model and species?
#' result3[2] > 1
#' result4 <- length(get_cheminfo(model="pfas1compartment", suppress.messages = TRUE))
#' result5 <- dim(get_cheminfo(model="pfas1compartment", info="all", suppress.messages = TRUE))
#' result6 <- dim(get_cheminfo(model="pbtk", info="all", suppress.messages = TRUE))
#' result7 <- length(get_cheminfo(model="pbtk", suppress.messages = TRUE))
#'
#' }
#'
#' @export get_cheminfo
get_cheminfo <- function(
  info = 'CAS',
  species = 'Human',
  model = '3compartmentss',
  default.to.human = FALSE,
  fup.ci.cutoff = 0.5,
  clint.pvalue.threshold = 0.05,
  physchem.exclude = TRUE,
  class.exclude = TRUE,
  median.only = FALSE,
  suppress.messages = FALSE
) {
  #R CMD CHECK throws notes about "no visible binding for global variable", for
  #each time a data.table column name is used without quotes. To appease R CMD
  #CHECK, a variable has to be created for each of these column names and set to
  #NULL. Note that within the data.table, these variables will not be NULL!
  chem_id_fk <- parameter <- property <- .data <- chem_id <- DTXSID <- CASRN <- NULL
  cichem <- synonym_formal <- value <- all_of <- logP <- logMA <- logHenry <- NULL
  #End R CMD CHECK appeasement.

  # Create cache if needed. The cache is always kept in the global
  # environment (rather than parent.frame()) so that every function which
  # invalidates it on data changes -- add_chemtable(), reset_httk(),
  # get_2023pfasinfo(), check_model(), and .onAttach() -- is guaranteed to be
  # clearing the same cache that get_cheminfo() reads from and writes to.
  # Previously get_cheminfo() cached into parent.frame(), which could differ
  # from the global-environment cache those other functions clear, leading to
  # stale results after chem.physical_and_invitro.data was modified.
  target.env <- globalenv()
  if (!exists('good.chem.cache', envir = target.env)) {
    assign('good.chem.cache', new.env(), envir = target.env)
  }
  cache <- get('good.chem.cache', envir = target.env)

  is_single_column_request <- (length(info) == 1 && toupper(info) != 'ALL')

  # Define consistent column order
  consistent.column.order <- c(
    'Compound',
    'CAS',
    'cichem',
    'DTXSID',
    paste0(species, '.Clint'),
    paste0(species, '.Clint.pValue'),
    paste0(species, '.Caco2.Pab'),
    paste0(species, '.Funbound.plasma'),
    paste0(species, '.Rblood2plasma'),
    'MW',
    'Formula',
    'logMA',
    'logP',
    'pKa_Donor',
    'pKa_Accept',
    'logHenry',
    'Chemical.Class'
  )

  # Expand 'all'
  if (any(toupper(info) == 'ALL')) {
    info <- consistent.column.order
  }

  # Create cache key
  filtered.cache.key <- paste(
    tolower(species),
    tolower(model),
    default.to.human,
    median.only,
    physchem.exclude,
    class.exclude,
    fup.ci.cutoff,
    sep = '||'
  )

  # Check cache
  if (exists(filtered.cache.key, envir = cache)) {
    filtered_result <- get(filtered.cache.key, envir = cache)
    cols_to_select <- c()
    for (col_req in info) {
      # Match column names case-insensitively (e.g. info="dtxsid" should
      # match the "DTXSID" column). Species-specific parameters (Clint,
      # Clint.pValue, Funbound.plasma, Rblood2plasma, Caco2.Pab) are stored
      # with a species prefix (e.g. "Human.Clint"), so fall back to matching
      # "<species>.<col_req>" when a bare name like "Clint" doesn't match
      # any column exactly:
      match_index <- which(
        toupper(colnames(filtered_result)) == toupper(col_req)
      )
      if (length(match_index) == 0) {
        match_index <- which(
          toupper(colnames(filtered_result)) ==
            toupper(paste0(species, '.', col_req))
        )
      }
      if (length(match_index) > 0) {
        cols_to_select <- c(
          cols_to_select,
          colnames(filtered_result)[match_index[1]]
        )
      }
    }
    if (length(cols_to_select) == 0) {
      return(NULL)
    }
    result <- filtered_result %>% dplyr::select(dplyr::all_of(cols_to_select))
    if (is_single_column_request && length(cols_to_select) == 1) {
      return(unlist(result[, 1]))
    } else {
      return(as.data.frame(result))
    }
  }

  # GET REQUIRED PARAMS FROM MODEL FIRST
  model_lower <- tolower(model)
  if (!(model_lower %in% names(model.list))) {
    stop(paste("Model", model, "not available"))
  }
  required_params <- model.list[[model_lower]]$required.params
  if (is.null(required_params)) {
    stop(paste(
      "Necessary parameters for model",
      model,
      "have not been defined."
    ))
  }

  # Remove pKa and Dow74 from required params
  required_params <- required_params[
    !(tolower(required_params) %in%
      tolower(c("pKa_Donor", "pKa_Accept", "Dow74")))
  ]

  # Map Pow to logP and MA to logMA
  required_params[tolower(required_params) == "pow"] <- "logP"
  required_params[tolower(required_params) == "ma"] <- "logMA"

  # FILTER invitrotk FIRST for chemicals with ALL required in-vitro params
  invitro_required <- required_params[
    required_params %in%
      c(
        "Clint",
        "Clint.pValue",
        "Funbound.plasma",
        "Rblood2plasma",
        "Caco2.Pab"
      )
  ]

  # Build the "effective" in vitro data set for this species. When
  # default.to.human is TRUE and the requested species is not human, any
  # chemical/parameter combination that is missing species-specific data is
  # backfilled with the human value for that chemical/parameter (if
  # available). This is done once here and reused both for determining which
  # chemicals have sufficient data (below) and for the actual values merged
  # into the returned table (further down), so that a chemical is listed
  # if and only if the value that will actually be reported (species-specific
  # or, when applicable, human) is available.
  invitrotk_species <- chem.physical_and_invitro.data$invitrotk %>%
    dplyr::filter(tolower(species) == tolower(!!species))
  if (isTRUE(default.to.human) && tolower(species) != 'human') {
    invitrotk_human <- chem.physical_and_invitro.data$invitrotk %>%
      dplyr::filter(tolower(species) == 'human')
    # Only use human data to fill in chemical/parameter combinations that are
    # not already provided by the species-specific data:
    invitrotk_human_fill <- invitrotk_human %>%
      dplyr::anti_join(
        invitrotk_species,
        by = c('chem_id_fk', 'parameter')
      )
    invitrotk_effective <- dplyr::bind_rows(
      invitrotk_species,
      invitrotk_human_fill
    )
  } else {
    invitrotk_effective <- invitrotk_species
  }

  # For pfas1compartment, skip invitro filtering (no invitro params required)
  if (tolower(model) == 'pfas1compartment') {
    invitro_chem_ids <- unique(chem.physical_and_invitro.data$chemicals$chem_id)
  } else if (length(invitro_required) > 0) {
    # A row "having" a required in vitro parameter is not sufficient -- some
    # literature values are reported as non-numeric strings (e.g. "No
    # analytical method", "Unstable. Could not be determined", or an
    # inequality like "<0.01") rather than as a usable point value or
    # comma-separated distribution. Such rows must not count toward
    # satisfying a required parameter, or chemicals with no usable value
    # incorrectly pass this filter (e.g. 1117-86-8, whose only
    # Funbound.plasma row is "No analytical method", previously passed for
    # model="schmitt").
    usable_value <- vapply(
      invitrotk_effective$value,
      function(x) {
        !is.na(suppressWarnings(as.numeric(strsplit(x, ",")[[1]][1])))
      },
      logical(1)
    )
    filtered_invitro <- invitrotk_effective[usable_value, ] %>%
      dplyr::group_by(chem_id_fk) %>%
      dplyr::filter(all(invitro_required %in% parameter)) %>%
      dplyr::ungroup()
    invitro_chem_ids <- unique(filtered_invitro$chem_id_fk)
  } else {
    invitro_chem_ids <- unique(
      chem.physical_and_invitro.data$invitrotk$chem_id_fk
    )
  }

  # FILTER chemprop FIRST for chemicals with ALL required chem-prop params
  chemprop_required <- required_params[
    required_params %in%
      c(
        "logP",
        "logMA",
        "pKa_Donor",
        "pKa_Accept",
        "MW",
        "logHenry",
        "Chemical.Class"
      )
  ]

  if (length(chemprop_required) > 0) {
    filtered_chemprop <- chem.physical_and_invitro.data$chemprop %>%
      dplyr::group_by(chem_id_fk) %>%
      dplyr::filter(all(chemprop_required %in% property)) %>%
      dplyr::ungroup()
    chemprop_chem_ids <- unique(filtered_chemprop$chem_id_fk)
  } else {
    chemprop_chem_ids <- unique(
      chem.physical_and_invitro.data$chemprop$chem_id_fk
    )
  }

  # Get intersection of chemicals that have ALL required params
  # For pfas1compartment, get all chem_ids
  # For other models, use intersection of invitro and chemprop
  if (tolower(model) == 'pfas1compartment') {
    # pfas1compartment uses chemicals from dawson2023 where ClassModDomain == 1
    if (!is.null(httk::dawson2023)) {
      pfas_dtxsids <- httk::dawson2023 %>%
        dplyr::filter(tolower(.data$Species) %in% tolower(species)) %>%
        dplyr::filter(.data$ClassModDomain == 1) %>%
        dplyr::pull(.data$DTXSID) %>%
        unique()
      valid_chem_ids <- chem.physical_and_invitro.data$chemicals %>%
        dplyr::filter(.data$DTXSID %in% pfas_dtxsids) %>%
        dplyr::pull(.data$chem_id) %>%
        unique()
    } else {
      valid_chem_ids <- chem.physical_and_invitro.data$chemicals %>%
        dplyr::pull(.data$chem_id) %>%
        unique()
    }
  } else {
    # Other models use intersection of invitro and chemprop requirements
    valid_chem_ids <- intersect(invitro_chem_ids, chemprop_chem_ids)
  }
  # NOW BUILD MERGED TABLE with ONLY valid chemicals
  merged_result <- chem.physical_and_invitro.data$chemicals %>%
    dplyr::filter(chem_id %in% valid_chem_ids) %>%
    dplyr::select(chem_id, DTXSID, CASRN, cichem) %>%
    dplyr::rename(CAS = CASRN)

  # Add first synonym  as Compound name
  if (!is.null(chem.physical_and_invitro.data$synonyms)) {
    synonyms_data <- chem.physical_and_invitro.data$synonyms %>%
      dplyr::group_by(chem_id_fk) %>%
      dplyr::select(chem_id = chem_id_fk, Compound = synonym_formal) %>%
      dplyr::slice(1) %>%
      dplyr::ungroup()
    merged_result <- merged_result %>%
      dplyr::left_join(synonyms_data, by = 'chem_id')
  }

  # Add chemprop (remove duplicates by taking first value). This is done
  # with a manual matrix-based pivot rather than tidyr::pivot_wider(), which
  # is substantially faster (tidyr's generic values_fn/duplicate-handling
  # machinery dominates runtime on this ~167k-row table) and produces an
  # identical result for this data (one row per chem_id_fk/property pair,
  # after deduplication, with NA for missing combinations).
  if (!is.null(chem.physical_and_invitro.data$chemprop)) {
    chemprop_wide <- wide_pivot_first(
      chem.physical_and_invitro.data$chemprop,
      id_col = 'chem_id_fk',
      name_col = 'property',
      value_col = 'value'
    )
    merged_result <- merged_result %>%
      dplyr::left_join(chemprop_wide, by = c('chem_id' = 'chem_id_fk'))
  }

  # Add invitrotk (remove duplicates by taking first value)
  if (!is.null(chem.physical_and_invitro.data$invitrotk)) {
    invitro_data <- invitrotk_effective %>%
      dplyr::select(chem_id_fk, parameter, value)
    if (nrow(invitro_data) > 0) {
      invitro_wide <- wide_pivot_first(
        invitro_data,
        id_col = 'chem_id_fk',
        name_col = 'parameter',
        value_col = 'value'
      )
      # Rename columns to species-prefixed names
      invitro_cols <- setdiff(colnames(invitro_wide), 'chem_id_fk')
      if (length(invitro_cols) > 0) {
        invitro_wide <- invitro_wide %>%
          dplyr::rename_with(
            ~ paste0(species, '.', .x),
            all_of(invitro_cols)
          )
      }
      merged_result <- merged_result %>%
        dplyr::left_join(invitro_wide, by = c('chem_id' = 'chem_id_fk'))
    }
  }

  # ADD PARAMETER TRANSFORMATIONS
  # Calculate Pow from logP if needed
  if (
    "logP" %in% colnames(merged_result) && !"Pow" %in% colnames(merged_result)
  ) {
    merged_result <- merged_result %>%
      dplyr::mutate(
        logP = as.numeric(ifelse(
          is.list(logP),
          vapply(
            logP,
            function(x) if (length(x) > 0) x[1] else NA_real_,
            numeric(1)
          ),
          logP
        )),
        Pow = 10^logP
      )
  }

  # Calculate MA from logMA if needed
  if (
    "logMA" %in% colnames(merged_result) && !"MA" %in% colnames(merged_result)
  ) {
    merged_result <- merged_result %>%
      dplyr::mutate(
        logMA = as.numeric(ifelse(
          is.list(logMA),
          vapply(
            logMA,
            function(x) if (length(x) > 0) x[1] else NA_real_,
            numeric(1)
          ),
          logMA
        )),
        MA = 10^logMA
      )
  }

  # FILTER BY MODEL
  if (tolower(model) == 'pfas1compartment') {
    valid_dtxsids <- httk::dawson2023 %>%
      dplyr::filter(tolower(.data$Species) %in% tolower(species)) %>%
      dplyr::pull(.data$DTXSID) %>%
      unique()
    filtered_result <- merged_result %>%
      dplyr::filter(.data$DTXSID %in% valid_dtxsids)
  } else {
    # Get required parameters from model definition. Use model_lower (not
    # the raw model argument) here because model.list is keyed by lowercase
    # model names -- using the raw argument silently returns NULL for any
    # mixed-case model name (e.g. "PBTK"), which skips this filter entirely
    # and lets chemicals lacking the required parameters slip through.
    if (
      exists('model.list') &&
        !is.null(model.list[[model_lower]]) &&
        !is.null(model.list[[model_lower]]$required.params)
    ) {
      required <- model.list[[model_lower]]$required.params
    } else {
      required <- NULL
    }
    if (!is.null(required)) {
      keep_rows <- rep(TRUE, nrow(merged_result))
      for (param in required) {
        # NA allowed only for logMA/MA - these can be NA
        if (param %in% c('logMA', 'MA')) {
          next
        }

        if (
          param %in%
            c(
              'Clint',
              'Funbound.plasma',
              'Rblood2plasma',
              'Clint.pValue',
              'Caco2.Pab'
            )
        ) {
          col_name <- paste0(species, '.', param)
        } else {
          col_name <- param
        }
        if (col_name %in% colnames(merged_result)) {
          keep_rows <- keep_rows & !is.na(merged_result[[col_name]])
        } else {
          keep_rows <- rep(FALSE, nrow(merged_result))
          break
        }
      }
      filtered_result <- merged_result %>% dplyr::filter(keep_rows)
    } else {
      filtered_result <- merged_result
    }
  }

  # FILTER BY CLASS.EXCLUDE (step 1.4)
  if (
    isTRUE(class.exclude) && !is.null(model.list[[model_lower]]$chem.class.filt)
  ) {
    chem.class.filt <- unlist(model.list[[model_lower]]$chem.class.filt)
    # obtain the chemical classifications
    bad.chem.class <- regexpr(
      tolower(chem.class.filt),
      tolower(unlist(filtered_result[, "Chemical.Class"]))
    ) !=
      -1
    bad.chem.class[is.na(bad.chem.class)] <- FALSE
    # Filter to keep only chemicals NOT in restricted classes
    filtered_result <- filtered_result %>%
      dplyr::filter(!bad.chem.class)
  }

  # FILTER BY PHYS.CHEM.EXCLUDE (step 1.5)
  if (
    isTRUE(physchem.exclude) &&
      !is.null(model.list[[model_lower]]$log.henry.threshold)
  ) {
    log.henry.threshold <- model.list[[model_lower]]$log.henry.threshold
    # keep compounds with logHenry less than threshold or NA
    filtered_result <- filtered_result %>%
      dplyr::filter(
        is.na(logHenry) |
          is.infinite(as.numeric(logHenry)) |
          as.numeric(logHenry) < log.henry.threshold
      )
  }

  # FILTER BY FUP CI.CUTOFF (step 1.6)
  if (fup.ci.cutoff) {
    species.fup <- paste0(species, '.Funbound.plasma')
    if (species.fup %in% colnames(filtered_result)) {
      # Extract CI interval width (upper - lower) for fup values
      fup_values <- strsplit(as.character(filtered_result[[species.fup]]), ",")
      fup_ci_pass <- vapply(
        fup_values,
        function(x) {
          if (length(x) >= 3) {
            # Has confidence intervals - check width
            lower <- suppressWarnings(as.numeric(x[2]))
            upper <- suppressWarnings(as.numeric(x[3]))
            if (!is.na(lower) && !is.na(upper)) {
              return((upper - lower) <= 0.9) # Keep if width <= 0.9
            }
          }
          return(TRUE) # Keep if single value or NA
        },
        logical(1)
      )
      filtered_result <- filtered_result %>%
        dplyr::filter(fup_ci_pass)
    }
  }

  # FILTER BY EXCLUDE.FUP.ZERO (step 1.7)
  if (
    !is.null(model.list[[model_lower]]$exclude.fup.zero) &&
      model.list[[model_lower]]$exclude.fup.zero
  ) {
    species.fup <- paste0(species, '.Funbound.plasma')
    if (species.fup %in% colnames(filtered_result)) {
      # Extract median fup values
      fup_median <- suppressWarnings(
        as.numeric(
          sapply(
            strsplit(as.character(filtered_result[[species.fup]]), ","),
            function(x) x[1]
          )
        )
      )
      # Keep rows where fup is not 0 (or is NA)
      filtered_result <- filtered_result %>%
        dplyr::filter(is.na(fup_median) | fup_median != 0)
    }
  }

  if (!suppress.messages) {
    message(sprintf(
      '%s: %d chemicals with %d required parameters.',
      model_lower,
      nrow(filtered_result),
      length(model.list[[model_lower]]$required.params)
    ))
  }

  # CACHE and RETURN
  assign(filtered.cache.key, filtered_result, envir = cache)

  cols_to_select <- c()
  for (col_req in info) {
    # Match column names case-insensitively (e.g. info="dtxsid" should
    # match the "DTXSID" column). Species-specific parameters (Clint,
    # Clint.pValue, Funbound.plasma, Rblood2plasma, Caco2.Pab) are stored
    # with a species prefix (e.g. "Human.Clint"), so fall back to matching
    # "<species>.<col_req>" when a bare name like "Clint" doesn't match any
    # column exactly:
    match_index <- which(toupper(colnames(filtered_result)) == toupper(col_req))
    if (length(match_index) == 0) {
      match_index <- which(
        toupper(colnames(filtered_result)) ==
          toupper(paste0(species, '.', col_req))
      )
    }
    if (length(match_index) > 0) {
      cols_to_select <- c(
        cols_to_select,
        colnames(filtered_result)[match_index[1]]
      )
    }
  }
  if (length(cols_to_select) == 0) {
    return(NULL)
  }
  result <- filtered_result %>% dplyr::select(dplyr::all_of(cols_to_select))
  if (is_single_column_request && length(cols_to_select) == 1) {
    return(unlist(result[, 1]))
  } else {
    return(as.data.frame(result))
  }
}
