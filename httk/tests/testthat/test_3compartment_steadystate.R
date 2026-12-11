# Converted from tests/3compss_test.R

test_that("calc_analytic_css agrees across chem.name, chem.cas, and parameters inputs (3compartmentss)", {
  skip_on_cran()
  css_by_name <- suppressWarnings(
    calc_analytic_css(chem.name = "bisphenol a", model = "3compartmentss", suppress.messages = TRUE)
  )
  css_by_cas <- suppressWarnings(
    calc_analytic_css(chem.cas = "80-05-7", model = "3compartmentss", suppress.messages = TRUE)
  )
  css_by_params <- suppressWarnings(
    calc_analytic_css(
      parameters = parameterize_steadystate(chem.cas = "80-05-7", suppress.messages = TRUE),
      model = "3compartmentss"
    , suppress.messages = TRUE)
  )

  expect_equal(css_by_name, 0.9429, tolerance = 1e-3, ignore_attr = TRUE)
  expect_equal(css_by_cas, css_by_name, tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(css_by_params, css_by_name, tolerance = 1e-6, ignore_attr = TRUE)
})

test_that("parameterize_steadystate returns expected parameters for Aminopterin", {
  skip_on_cran()
  p <- suppressWarnings(parameterize_steadystate(chem.name = "Aminopterin", suppress.messages = TRUE))

  expected <- list(
    BW = 70,
    Caco2.Pab = 1.6,
    Clint = 0,
    Dow74 = 0.0008903,
    Fabsgut = 0.6448,
    Fhep.assay.correction = 0.8798,
    Funbound.plasma = 0.75,
    Funbound.plasma.adjustment = 1,
    hepatic.bioavailability = 1,
    liver.density = 1.05,
    million.cells.per.gliver = 110,
    MW = 440.4,
    Qgfrc = 0.3099,
    Qtotal.liverc = 3.595,
    Rblood2plasma = 0.8587,
    Vliverc = 0.02448
  )

  for (this.param in names(expected)) {
    expect_equal(
      p[[this.param]],
      expected[[this.param]],
      tolerance = 1e-3,
      info = paste("parameter:", this.param)
    )
  }

  expect_true(is.na(p[["Caco2.Pab.dist"]]))
  expect_true(is.na(p[["Clint.dist"]]))
  expect_true(is.na(p[["Funbound.plasma.dist"]]))
})
