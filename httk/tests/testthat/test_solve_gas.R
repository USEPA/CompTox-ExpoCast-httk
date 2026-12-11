# Converted from tests/solve_gas_test.R
#
# Rationale for use of signif(): required for consistent results across
# operating systems due to floating point precision differences.

test_that("solve_gas_pbtk runs without error and returns expected initial output structure", {
  skip_on_cran()
  out <- suppressWarnings(suppressMessages(
    signif(
      head(solve_gas_pbtk(
        chem.name = "pyrene",
        times = seq(0, 0.1, 0.01),
        method = "lsode",
        mf = 10
      , suppress.messages = TRUE)),
      2
    )
  ))

  expect_true(is.matrix(out) || is.data.frame(out))
  expect_true(all(c("time", "Cplasma", "AUC") %in% colnames(out)))
  expect_equal(unname(out[1, "time"]), 0)
  expect_true(all(out[, "AUC"] >= 0))
})

test_that("solve_gas_pbtk runs without error and returns expected initial output structure for non-inhalation dose", {
  skip_on_cran()
  out <- suppressWarnings(suppressMessages(
    signif(
      head(solve_gas_pbtk(
        chem.cas="80-05-7",
        exp.conc=0,
        iv.dose=TRUE, 
        dose=1, 
        input.units="mg/kg", 
        suppress.messages = TRUE)),
      2
    )
  ))

  expect_true(is.matrix(out) || is.data.frame(out))
  expect_true(all(c("time", "Cplasma", "AUC") %in% colnames(out)))
  expect_equal(unname(out[1, "time"]), 0)
  expect_true(all(out[, "AUC"] >= 0))
})

test_that("parameterize_gas_pbtk returns expected parameters for styrene", {
  skip_on_cran()
  p <- suppressWarnings(parameterize_gas_pbtk(chem.name = "styrene", suppress.messages = TRUE))

  expected <- list(
    BW = 70,
    Caco2.Pab = 1.6,
    Clint = 11.17,
    Clmetabolismc = 1.895,
    Fabsgut = 0.6418,
    Fhep.assay.correction = 0.7622,
    Funbound.plasma = 0.08292,
    Funbound.plasma.adjustment = 0.4604,
    hematocrit = 0.44,
    kgutabs = 0.3711,
    liver.density = 1.05,
    logHenry = -2.561,
    MA = 155.2,
    million.cells.per.gliver = 110,
    MW = 104.2,
    Pow = 891.3,
    Qcardiacc = 13.88,
    Qgfrc = 0.3099,
    Qgutf = 0.2054,
    Qkidneyf = 0.2214,
    Qliverf = 0.0535,
    Qlungf = 0.025,
    Rblood2plasma = 0.7098,
    km = 1,
    vmax = 0
  )

  for (this.param in names(expected)) {
    expect_equal(
      p[[this.param]],
      expected[[this.param]],
      tolerance = 1e-2,
      info = paste("parameter:", this.param)
    )
  }
})
