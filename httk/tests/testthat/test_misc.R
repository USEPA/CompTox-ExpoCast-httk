# Converted from tests/other_tests.R

test_that("calc_css and calc_tkstats run without error for nicotine", {
  skip_on_cran()
  expect_no_error(suppressWarnings(suppressMessages(calc_css(
    chem.name = "nicotine"
  , suppress.messages = TRUE))))
  expect_no_error(suppressWarnings(suppressMessages(calc_tkstats(
    chem.name = "nicotine",
    days = 10
  , suppress.messages = TRUE))))
})

test_that("calc_analytic_css runs for rabbit liver tissue with regression-based Funbound.plasma", {
  skip_on_cran()
  result <- suppressWarnings(suppressMessages(
    calc_analytic_css(
      chem.name = "Bisphenol-A",
      tissue = "liver",
      species = "rabbit",
      parameterize.args.list = list(
        default.to.human = TRUE,
        adjusted.Funbound.plasma = TRUE,
        regression = TRUE,
        minimum.Funbound.plasma = 1e-4
      ),
      daily.dose = 2
    , suppress.messages = TRUE)
  ))
  expect_true(is.numeric(result))
  expect_length(result, 1)
})

test_that("predict_partitioning_schmitt runs without error for nicotine", {
  skip_on_cran()
  expect_no_error(suppressWarnings(suppressMessages(
    predict_partitioning_schmitt(chem.name = "nicotine", suppress.messages = TRUE)
  )))
})
