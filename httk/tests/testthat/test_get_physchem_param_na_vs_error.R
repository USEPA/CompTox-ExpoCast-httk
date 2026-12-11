# Regression tests locking in get_physchem_param()'s NA-vs-error behavior
# for missing parameter values (restored to match v2.7.4): a chemical
# missing a requested parameter returns NA (with a warning, suppressible via
# suppress.messages) only if that parameter is in the internal
# ACCEPTABLE.NA.PARAMS list (logMA, pKa_Donor, pKa_Accept, Chemical.Class);
# any other parameter (e.g. MP) stops with an error instead. See AGENTS.md
# "get_physchem_param() / get_invitroPK_param() missing-value behavior" for
# background.

test_that("missing value for a parameter in ACCEPTABLE.NA.PARAMS returns NA with a warning", {
  skip_on_cran()

  # Abamectin (CAS 71751-41-2) is missing logMA, which is in
  # ACCEPTABLE.NA.PARAMS (a missing value here is an expected case handled
  # downstream by calc_ma()).
  expect_warning(
    result <- get_physchem_param(chem.cas = "71751-41-2", "logMA"),
    regexp = "not found"
  )
  expect_true(is.na(result))

  # suppress.messages=TRUE silences the warning but still returns NA.
  result_quiet <- expect_no_warning(
    get_physchem_param(
      chem.cas = "71751-41-2",
      "logMA",
      suppress.messages = TRUE
    )
  )
  expect_true(is.na(result_quiet))
})

test_that("missing value for a parameter not in ACCEPTABLE.NA.PARAMS errors", {
  skip_on_cran()

  # Abamectin (CAS 71751-41-2) is also missing MP (melting point), which is
  # not in ACCEPTABLE.NA.PARAMS, so this should stop with an error rather
  # than returning NA, even with suppress.messages=TRUE.
  expect_error(
    get_physchem_param(chem.cas = "71751-41-2", "MP"),
    regexp = "not found"
  )
  expect_error(
    get_physchem_param(
      chem.cas = "71751-41-2",
      "MP",
      suppress.messages = TRUE
    ),
    regexp = "not found"
  )
})

test_that("vectorized requests preserve the same NA-vs-error distinction", {
  skip_on_cran()

  # Bisphenol A (CAS 80-05-7) has logMA; Abamectin (CAS 71751-41-2) does
  # not. Requesting both together exercises the vectorized code path and
  # should return one NA (for Abamectin) with a warning, not an error.
  expect_warning(
    logma <- get_physchem_param(
      param = "logMA",
      chem.cas = c("80-05-7", "71751-41-2")
    ),
    regexp = "not found"
  )
  expect_length(logma, 2)
  expect_false(is.na(logma[1]))
  expect_true(is.na(logma[2]))

  # The same pair requested for MP (not in ACCEPTABLE.NA.PARAMS) should
  # error instead, since Abamectin lacks MP too.
  expect_error(
    get_physchem_param(param = "MP", chem.cas = c("80-05-7", "71751-41-2")),
    regexp = "not found"
  )
})
