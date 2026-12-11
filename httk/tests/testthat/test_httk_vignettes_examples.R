context("httk_vignettes examples")

test_that("httk_vignettes topic example runs", {
  skip_on_cran()

  expect_no_error(
    calc_analytic_css(chem.name = "Bisphenol-A", output.units = "mg/L",
                      model = "3compartment", concentration = "blood", suppress.messages = TRUE)
  )
})
