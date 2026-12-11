# Converted from tests/caco2_test.R

test_that("parameterize_pbtk returns expected MW, BW, and Fabsgut for bisphenol A", {
  skip_on_cran()
  p <- suppressWarnings(parameterize_pbtk(chem.cas = "80-05-7", suppress.messages = TRUE))

  expect_equal(p[["MW"]], 228.3, tolerance = 1e-3)
  expect_equal(p[["BW"]], 70)
  expect_equal(p[["Fabsgut"]], 0.6441, tolerance = 1e-3)
})

test_that("calc_mc_css Css is lower when a chemical is not fully absorbed (Caco2.options keepit100)", {
  skip_on_cran()
  # Reduce the number of samples used by Monte Carlo to decrease runtime
  # (never use predictions with only ten draws for actual inference):
  NSAMP <- 10

  set.seed(1234)
  Css1.caco <- suppressWarnings(suppressMessages(
    calc_mc_css(
      chem.cas = "15972-60-8",
      model = "3compartment",
      samples = NSAMP
    , suppress.messages = TRUE)
  ))
  # The Monte Carlo Css should be higher with keepit100=TRUE, since 100%
  # absorption is assumed rather than the chemical-specific Caco2 estimate.
  set.seed(1234)
  Css1.100 <- suppressWarnings(suppressMessages(
    calc_mc_css(
      chem.cas = "15972-60-8",
      model = "3compartment",
      samples = NSAMP,
      Caco2.options = list(keepit100 = TRUE)
    , suppress.messages = TRUE)
  ))

  expect_true(unname(Css1.caco < Css1.100))
})

test_that("calc_mc_css Css is lower for a chemical identified by dtxsid without keepit100", {
  skip_on_cran()
  NSAMP <- 10

  set.seed(1234)
  Css2.caco <- suppressWarnings(suppressMessages(
    calc_mc_css(dtxsid = "DTXSID6034392", samples = NSAMP, which.quantile = 0.5, suppress.messages = TRUE)
  ))
  set.seed(1234)
  Css2.100 <- suppressWarnings(suppressMessages(
    calc_mc_css(
      dtxsid = "DTXSID6034392",
      samples = NSAMP,
      Caco2.options = list(keepit100 = TRUE),
      which.quantile = 0.5
    , suppress.messages = TRUE)
  ))

  expect_true(unname(Css2.caco < Css2.100))
})
