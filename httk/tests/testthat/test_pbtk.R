# Converted from tests/pbtk_test.R

test_that("calc_analytic_css matches reference value for the pbtk model", {
  skip_on_cran()
  expect_equal(
    suppressWarnings(calc_analytic_css(
      chem.name = "bisphenol a",
      model = "pbtk"
    , suppress.messages = TRUE)),
    0.9432,
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
})

test_that("solve_pbtk runs without error and returns expected initial output structure", {
  skip_on_cran()
  out <- suppressWarnings(suppressMessages(
    head(solve_pbtk(chem.name = "bisphenol a", days = 1, suppress.messages = TRUE))
  ))

  expect_true(is.matrix(out) || is.data.frame(out))
  expect_true(all(c("time", "Cplasma", "AUC") %in% colnames(out)))
  expect_equal(unname(out[1, "time"]), 0)
  expect_true(all(out[, "AUC"] >= 0))
})

test_that("parameterize_pbtk returns expected parameters for Aminopterin", {
  skip_on_cran()
  p <- suppressWarnings(parameterize_pbtk(chem.name = "Aminopterin", suppress.messages = TRUE))

  expected <- list(
    BW = 70,
    Caco2.Pab = 1.6,
    Clint = 0,
    Fabsgut = 0.6448,
    Fhep.assay.correction = 0.8798,
    Funbound.plasma = 0.75,
    Funbound.plasma.adjustment = 1,
    hematocrit = 0.44,
    Kgut2pu = 1.713,
    kgutabs = 0.3711,
    Kkidney2pu = 3.522,
    Kliver2pu = 3.72,
    Klung2pu = 1.331,
    Krbc2pu = 0.9051,
    Krest2pu = 0.9473,
    liver.density = 1.05,
    MA = 19,
    million.cells.per.gliver = 110,
    MW = 440.4,
    Pow = 0.8903,
    Qcardiacc = 13.88,
    Qgfrc = 0.3099,
    Qgutf = 0.2054,
    Qkidneyf = 0.2214,
    Qliverf = 0.0535,
    Rblood2plasma = 0.8587,
    Vartc = 0.03827,
    Vdist = 0.7243,
    Vgutc = 0.0158,
    Vkidneyc = 0.00419,
    Vliverc = 0.02448,
    Vlungc = 0.007235,
    Vrestc = 0.7765,
    Vvenc = 0.03827
  )

  for (this.param in names(expected)) {
    expect_equal(
      p[[this.param]],
      expected[[this.param]],
      tolerance = 1e-3,
      info = paste("parameter:", this.param)
    )
  }

  expect_equal(p[["pKa_Donor"]], "3.38,4.18")
  expect_equal(p[["pKa_Accept"]], "2.25,1.57")
})
