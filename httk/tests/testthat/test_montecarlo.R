# Converted from tests/montecarlo_tests.R

# Reduce the number of samples used by Monte Carlo to decrease runtime
# (never use predictions with only ten draws for actual inference):
NSAMP <- 5

test_that("calc_mc_css unit conversion between uM and mg/L uses the correct molecular weight", {
  skip_on_cran()
  # Molecular weight of Acifluorfen is 361.66:
  set.seed(1234)
  uM <- suppressWarnings(suppressMessages(
    calc_mc_css(chem.cas = "50594-66-6", samples = NSAMP, output.units = "uM", suppress.messages = TRUE)
  ))
  set.seed(1234)
  mgpL <- suppressWarnings(suppressMessages(
    calc_mc_css(chem.cas = "50594-66-6", samples = NSAMP, output.units = "mg/L", suppress.messages = TRUE)
  ))

  expect_equal(unname(signif(mgpL / uM * 1000, 3)), 362, tolerance = 1e-2)
})

test_that("calc_mc_css runs for a chemical with Human.Clint.pvalue > 0.05 and no measured Rblood2plasma", {
  skip_on_cran()
  set.seed(1234)
  result <- suppressWarnings(suppressMessages(
    calc_mc_css(chem.cas = "116-06-3", samples = NSAMP, suppress.messages = TRUE)
  ))
  expect_equal(unname(result), 1.494, tolerance = 1e-2)
})

test_that("calc_mc_css runs for a chemical with Human.Funbound.plasma below the limit of detection", {
  skip_on_cran()
  set.seed(1234)
  result <- suppressWarnings(suppressMessages(
    calc_mc_css(chem.cas = "101-05-3", samples = NSAMP, suppress.messages = TRUE)
  ))
  expect_equal(unname(result), 2.369, tolerance = 1e-2)
})

test_that("calc_mc_css runs for a well-behaved chemical with a measured Rblood2plasma", {
  skip_on_cran()
  set.seed(1234)
  result <- suppressWarnings(suppressMessages(
    calc_mc_css(chem.cas = "15972-60-8", samples = NSAMP, suppress.messages = TRUE)
  ))
  expect_equal(unname(result), 0.1354, tolerance = 1e-2)
})

test_that("calc_mc_css runs for a chemical where median fup is 0 but the upper 95th percentile is non-zero", {
  skip_on_cran()
  set.seed(1234)
  result <- suppressWarnings(suppressMessages(
    calc_mc_css(dtxsid = "DTXSID5041726", samples = NSAMP, suppress.messages = TRUE)
  ))
  expect_equal(unname(result), 1901, tolerance = 1e-2)
})
