# Converted from tests/cheminfo_test.R
#
# NOTE: Many of these assertions are exact counts/values from the chemical
# database (chem.physical_and_invitro.data) as of the time this test was
# written. The original .R/.Rout.save version of this test existed
# specifically to flag when these counts changed as the database was
# updated -- if the underlying chemical data table is intentionally updated,
# these expected values will need to be refreshed to match.

test_that("chem.physical_and_invitro.data has unique CASRN, compound, and DTXSID identifiers", {
  skip_on_cran()
  n_unique_casrn <- chem.physical_and_invitro.data$chemicals |>
    dplyr::filter(!is.na(CASRN)) |>
    dplyr::summarize(count = dplyr::n()) |>
    dplyr::pull(count)
  expect_equal(n_unique_casrn, 21636)

  expect_equal(nrow(chem.physical_and_invitro.data$synonyms), 22160)

  n_unique_dtxsid <- chem.physical_and_invitro.data$chemicals |>
    dplyr::filter(!is.na(DTXSID)) |>
    dplyr::summarize(count = dplyr::n()) |>
    dplyr::pull(count)
  expect_equal(n_unique_dtxsid, 21636)
})

test_that("get_cheminfo is insensitive to the case of the model argument", {
  skip_on_cran()

  # model.list is keyed by lowercase model names. Several filtering steps in
  # get_cheminfo() previously looked up model.list using the raw (unaltered
  # case) model argument rather than its lowercased form. For a mixed-case
  # model name such as "PBTK" those lookups silently returned NULL, which
  # skipped the required-parameter, class-exclude, physchem-exclude, and
  # exclude-fup-zero filters entirely -- letting chemicals that should have
  # been excluded appear in the results.
  lower_result <- get_cheminfo(
    model = "pbtk",
    species = "human",
    info = "DTXSID",
    suppress.messages = TRUE
  )
  mixed_result <- get_cheminfo(
    model = "PBTK",
    species = "human",
    info = "DTXSID",
    suppress.messages = TRUE
  )

  expect_setequal(unname(lower_result), unname(mixed_result))
})

test_that("get_cheminfo returns expected chemical counts by model and species", {
  skip_on_cran()
  # NOTE: default.to.human defaults to FALSE, so species = "rat" counts here
  # reflect only chemicals with rat-specific data for all required
  # parameters (no human fallback). See the "default.to.human" test below
  # for a direct comparison against default.to.human = TRUE.
  #
  # NOTE: these lower bounds were reduced from their prior values after a bug
  # fix in get_cheminfo() that excludes chemicals whose only value for a
  # required in vitro parameter (e.g. Funbound.plasma) is a non-numeric
  # string ("No analytical method", "Unstable. Could not be determined", an
  # inequality like "<0.01") rather than a usable point value or
  # distribution -- such chemicals previously passed this filter incorrectly
  # (see test_cheminfo_regression.R for a direct regression test of that fix).
  expect_gte(length(get_cheminfo(suppress.messages = TRUE)), 1190)
  expect_gte(
    length(get_cheminfo(species = "rat", suppress.messages = TRUE)),
    203
  )
  expect_gte(
    length(get_cheminfo(model = "pbtk", suppress.messages = TRUE)),
    1125
  )
  expect_gte(
    length(get_cheminfo(
      model = "pbtk",
      species = "rat",
      suppress.messages = TRUE
    )),
    176
  )
  expect_gte(length(get_cheminfo(info = "all", suppress.messages = TRUE)), 16)
  expect_gte(
    length(get_cheminfo(model = "schmitt", suppress.messages = TRUE)),
    1732
  )
  expect_gte(
    length(get_cheminfo(
      model = "schmitt",
      species = "rat",
      suppress.messages = TRUE
    )),
    322
  )
  expect_gte(
    length(get_cheminfo(model = "1compartment", suppress.messages = TRUE)),
    1125
  )
  expect_gte(
    length(get_cheminfo(
      model = "1compartment",
      species = "rat",
      suppress.messages = TRUE
    )),
    176
  )
})

test_that("default.to.human adds chemicals with human-only data for non-human species", {
  skip_on_cran()

  # With default.to.human = FALSE, only chemicals with rat-specific data for
  # all required parameters are listed.
  rat_no_default <- get_cheminfo(
    species = "rat",
    default.to.human = FALSE,
    suppress.messages = TRUE
  )

  # With default.to.human = TRUE, chemicals missing rat-specific data are
  # included if human data are available to fill the gap, so this should be
  # a superset of the FALSE case -- and therefore strictly more chemicals,
  # since human fallback data are available for at least some chemicals.
  rat_default <- get_cheminfo(
    species = "rat",
    default.to.human = TRUE,
    suppress.messages = TRUE
  )

  expect_true(all(rat_no_default %in% rat_default))
  expect_gt(length(rat_default), length(rat_no_default))

  # Chemicals that should only appear when default.to.human = TRUE -- that
  # is, chemicals lacking sufficient rat-specific data that are rescued by
  # falling back to human data:
  human_only_chems <- setdiff(rat_default, rat_no_default)
  expect_true(length(human_only_chems) > 0)
  expect_false(any(human_only_chems %in% rat_no_default))
})

test_that("class.exclude removes chemicals in restricted chemical classes", {
  skip_on_cran()

  # With class.exclude = TRUE (the default), chemicals in classes flagged by
  # the model (e.g. PFAS for 3compartmentss) are removed.
  excluded <- get_cheminfo(class.exclude = TRUE, suppress.messages = TRUE)

  # With class.exclude = FALSE, those chemicals are retained, so this should
  # be a superset of the TRUE case -- and therefore strictly more chemicals,
  # since at least one chemical belongs to a restricted class.
  included <- get_cheminfo(class.exclude = FALSE, suppress.messages = TRUE)

  expect_true(all(excluded %in% included))
  expect_gt(length(included), length(excluded))
})

test_that("physchem.exclude removes chemicals on the basis of physico-chemical properties", {
  skip_on_cran()

  # With physchem.exclude = TRUE (the default), chemicals whose
  # physico-chemical properties (e.g. Henry's law constant) fail the
  # model's threshold are removed.
  excluded <- get_cheminfo(physchem.exclude = TRUE, suppress.messages = TRUE)

  # With physchem.exclude = FALSE, those chemicals are retained, so this
  # should be a superset of the TRUE case -- and therefore strictly more
  # chemicals, since at least one chemical fails the physico-chemical
  # threshold.
  included <- get_cheminfo(physchem.exclude = FALSE, suppress.messages = TRUE)

  expect_true(all(excluded %in% included))
  expect_gt(length(included), length(excluded))
})

test_that("get_cheminfo resolves bare species-parameter names to species-prefixed columns", {
  skip_on_cran()

  # Species-specific in vitro parameters (Clint, Funbound.plasma, etc.) are
  # stored internally with a species prefix, e.g. "Human.Clint". Requesting
  # the bare parameter name (as documented in @param info) should resolve to
  # the species-prefixed column rather than being silently dropped. This
  # covers both the "cold" path (first call, result not yet cached) and the
  # "warm" path (subsequent call hitting good.chem.cache), since the column
  # matching logic is duplicated across both code paths.
  bare_cold <- get_cheminfo(
    info = c("Compound", "CAS", "DTXSID", "Clint", "Funbound.plasma"),
    suppress.messages = TRUE
  )
  expect_true(all(
    c("Human.Clint", "Human.Funbound.plasma") %in% colnames(bare_cold)
  ))
  expect_false(any(c("Clint", "Funbound.plasma") %in% colnames(bare_cold)))

  # Second call with the same arguments should hit the cache and resolve
  # identically.
  bare_warm <- get_cheminfo(
    info = c("Compound", "CAS", "DTXSID", "Clint", "Funbound.plasma"),
    suppress.messages = TRUE
  )
  expect_true(all(
    c("Human.Clint", "Human.Funbound.plasma") %in% colnames(bare_warm)
  ))
  expect_equal(bare_cold, bare_warm)

  # Requesting the fully-qualified species-prefixed names directly should
  # give the same values.
  prefixed <- get_cheminfo(
    info = c(
      "Compound",
      "CAS",
      "DTXSID",
      "Human.Clint",
      "Human.Funbound.plasma"
    ),
    suppress.messages = TRUE
  )
  expect_equal(
    bare_cold[, c(
      "Compound",
      "CAS",
      "DTXSID",
      "Human.Clint",
      "Human.Funbound.plasma"
    )],
    prefixed[, c(
      "Compound",
      "CAS",
      "DTXSID",
      "Human.Clint",
      "Human.Funbound.plasma"
    )]
  )

  # A single bare species-parameter request should also resolve (exercises
  # the is_single_column_request / unlist() branch).
  clint_only <- get_cheminfo(info = "Clint", suppress.messages = TRUE)
  expect_true(
    is.numeric(suppressWarnings(as.numeric(clint_only))) ||
      is.character(clint_only)
  )
  expect_gt(length(clint_only), 0)
})

test_that("get_cheminfo parameter values for a spot-checked set of chemicals are unchanged", {
  skip_on_cran()
  info <- subset(
    get_cheminfo(info = "all", suppress.messages = TRUE),
    CAS %in% c("80-05-7", "335-67-1", "1912-24-9", "2921-88-2", "117-81-7")
  )

  # Only 4 of the 5 requested CAS numbers are present in this model's chemical
  # list (335-67-1 is absent).
  expect_setequal(info$CAS, c("80-05-7", "1912-24-9", "2921-88-2", "117-81-7"))

  bpa <- info[info$CAS == "80-05-7", ]
  expect_equal(as.numeric(bpa$MW), 228.3, tolerance = 1e-3)
  expect_equal(bpa$Human.Rblood2plasma, "0.77023925854574404")

  atrazine <- info[info$CAS == "1912-24-9", ]
  expect_equal(as.numeric(atrazine$MW), 215.7, tolerance = 1e-3)

  chlorpyrifos <- info[info$CAS == "2921-88-2", ]
  expect_equal(as.numeric(chlorpyrifos$MW), 350.6, tolerance = 1e-3)

  dehp <- info[info$CAS == "117-81-7", ]
  expect_equal(as.numeric(dehp$MW), 390.6, tolerance = 1e-3)
})
