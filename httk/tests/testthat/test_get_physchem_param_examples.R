# Regression tests for the get_physchem_param() documentation examples.
#
# The original example used parameterize_steadystate(chem.cas="71751-41-2")
# (Abamectin) to illustrate that a chemical with logMA==NA still
# parameterizes successfully (calc_ma() predicts logMA). However Abamectin
# actually lacks sufficient data for the 3compartmentss model and this
# example call errored during R CMD check. It was replaced with
# 6-Desisopropylatrazine (CAS 1007-28-9), which also has logMA==NA but does
# have sufficient data for this model. These tests lock in that example.

test_that("get_physchem_param example values are unchanged", {
  skip_on_cran()
  expect_equal(
    get_physchem_param(param = "logP", chem.cas = "80-05-7"),
    3.32,
    tolerance = 1e-3
  )

  result <- get_physchem_param(
    param = c("logP", "MW"),
    chem.cas = c("80-05-7", "81-81-2")
  )
  expect_equal(result$logP, c(3.32, 2.70), tolerance = 1e-3)
  expect_equal(result$MW, c(228.3, 308.3), tolerance = 1e-3)

  # Case-insensitive parameter names:
  expect_equal(
    get_physchem_param(chem.cas = "80-05-7", "LogP"),
    3.32,
    tolerance = 1e-3
  )

  # Requesting an unsupported parameter errors:
  expect_error(get_physchem_param(chem.cas = "80-05-7", "MA"))

  expect_equal(
    get_physchem_param(chem.cas = "80-05-7", "logMA"),
    3.918,
    tolerance = 1e-3
  )

  expect_equal(
    get_physchem_param(chem.cas = "80-05-7", "pKa_Donor"),
    "9.78,10.4"
  )
  expect_equal(get_physchem_param(chem.cas = "80-05-7", "pKa_Accept"), " ")

  expect_equal(
    get_physchem_param(chem.cas = "71751-41-2", "pKa_Donor"),
    "12.5,13.2,13.8"
  )
  expect_equal(get_physchem_param(chem.cas = "71751-41-2", "pKa_Accept"), " ")

  # logMA is NA for Abamectin (71751-41-2); calc_ma() will predict it later:
  expect_true(is.na(get_physchem_param(chem.cas = "71751-41-2", "logMA")))
})

test_that("parameterize_steadystate example chemical (6-Desisopropylatrazine) has sufficient data", {
  skip_on_cran()
  # Confirms the replacement example chemical both has logMA==NA (preserving
  # the original documentation point) and successfully parameterizes for the
  # 3compartmentss model (unlike Abamectin, CAS 71751-41-2, which does not).
  expect_true(is.na(get_physchem_param(chem.cas = "1007-28-9", "logMA")))

  p <- expect_no_error(
    suppressWarnings(parameterize_steadystate(chem.cas = "1007-28-9", suppress.messages = TRUE))
  )
  expect_equal(p[["MW"]], 173.6, tolerance = 1e-3)
  expect_equal(p[["BW"]], 70)
})

test_that("parameterize_steadystate still errors for Abamectin (71751-41-2) with the 3compartmentss model", {
  skip_on_cran()
  # Guards against silently "fixing" the documentation by masking this
  # pre-existing data limitation; if this ever starts passing, the original
  # CAS could be restored in the get_physchem_param() example.
  expect_error(
    suppressWarnings(parameterize_steadystate(chem.cas = "71751-41-2", suppress.messages = TRUE)),
    regexp = "insufficient parameters"
  )
})
