# Converted from tests/solve_dermal_test.R
#
# Rationale for use of signif(): required for consistent results across
# operating systems due to floating point precision differences.

test_that("solve_dermal_pbtk runs without error and returns expected initial output structure", {
  skip_on_cran()
  out <- suppressWarnings(suppressMessages(
    signif(head(solve_dermal_pbtk(chem.name = "propylparaben", suppress.messages = TRUE)), 2)
  ))

  expect_true(is.matrix(out) || is.data.frame(out))
  expect_true(all(c("time", "Cplasma", "AUC", "Cvehicle") %in% colnames(out)))
  expect_equal(unname(out[1, "time"]), 0)
  # Vehicle concentration should not increase over time (chemical leaves the
  # vehicle to be absorbed):
  expect_true(all(diff(out[, "Cvehicle"]) <= 0))
})

test_that("parameterize_dermal_pbtk returns expected parameters for propylparaben", {
  skip_on_cran()
  p <- suppressWarnings(parameterize_dermal_pbtk(chem.name = "propylparaben", suppress.messages = TRUE))

  expected <- list(
    BW = 70,
    Caco2.Pab = 1.6,
    Clint = 50.59,
    Fabsgut = 0.64,
    Fhep.assay.correction = 0.7511,
    Fskin_exposed = 0.1,
    Funbound.plasma = 0.04892,
    Funbound.plasma.adjustment = 0.6404,
    hematocrit = 0.44,
    InfiniteDose = 0,
    kgutabs = 2.18,
    liver.density = 1.05,
    MA = 164.8,
    million.cells.per.gliver = 110,
    MW = 180.2,
    Pow = 1086,
    Qcardiacc = 13.88,
    Qgfrc = 0.3099,
    Qgutf = 0.2054,
    Qkidneyf = 0.2214,
    Qliverf = 0.0535,
    Qskinf = 0.05359,
    Rblood2plasma = 0.9073,
    skin_depth = 0.118,
    totalSA = 18450
  )

  for (this.param in names(expected)) {
    expect_equal(
      p[[this.param]],
      expected[[this.param]],
      tolerance = 1e-2,
      info = paste("parameter:", this.param)
    )
  }

  expect_equal(p[["pKa_Donor"]], "8.5")
})
