# Converted from tests/fetal_pbtk_testing.R

test_that("solve_fetal_pbtk runs without error and returns expected initial output structure", {
  skip_on_cran()
  out <- suppressWarnings(suppressMessages(
    head(solve_fetal_pbtk(
      chem.name = "bisphenol a",
      daily.dose = 1,
      doses.per.day = 3
    , suppress.messages = TRUE))
  ))

  expect_true(is.matrix(out) || is.data.frame(out))
  expect_true(all(
    c("time", "Cplasma", "Cfplasma", "AUC", "fAUC") %in% colnames(out)
  ))
  # Simulation should start at 91 weeks and end with non-negative cumulative
  # metrics (AUC, fAUC, Atubules, Ametabolized).
  expect_equal(unname(out[1, "time"]), 91, tolerance = 1e-6)
  expect_true(all(out[, "AUC"] >= 0))
  expect_true(all(out[, "fAUC"] >= 0))
})

test_that("parameterize_fetal_pbtk returns expected parameters for bisphenol A", {
  skip_on_cran()
  p <- suppressWarnings(parameterize_fetal_pbtk(chem.name = "bisphenol a", suppress.messages = TRUE))

  expect_equal(p[["MW"]], 228.3, tolerance = 1e-3)
  expect_equal(p[["BW"]], 61.1, tolerance = 1e-3)
  expect_equal(p[["Clint"]], 29.53, tolerance = 1e-2)
  expect_equal(p[["Funbound.plasma"]], 0.02429, tolerance = 1e-3)
  expect_equal(p[["term"]], 40)
  expect_equal(p[["pre_pregnant_BW"]], 61.1, tolerance = 1e-3)
})
