# Converted from old/tests/httk2.0_test.R (an early, pre-testthat smoke-test
# script that ran a handful of solve_pbtk()/solve_model()/solve_3comp()/
# calc_analytic_css() calls to confirm the package still worked, with no
# assertions beyond "runs without error"). These cover combinations of
# chemical/model/dosing-argument not exercised by other existing tests:
# solve_pbtk()/solve_model() with a dosing matrix, solve_model()'s "dosing="
# list interface producing output identical to the corresponding model
# wrapper, solve_3comp() (the plain, non-lifestage/non-"2" variant), and
# calc_analytic_css() across several distinct chemical/model combinations.

context("httk2.0_test (converted from old/tests/httk2.0_test.R)")

test_that("solve_pbtk and solve_model agree on default initial-dose output (Terbufos)", {
  skip_on_cran()

  out.pbtk <- suppressWarnings(head(solve_pbtk(
    chem.name = "Terbufos",
    days = 1,
    suppress.messages = TRUE
  )))
  out.model <- suppressWarnings(head(solve_model(
    chem.name = "Terbufos",
    model = "pbtk",
    days = 1,
    dosing = list(
      initial.dose = 1,
      doses.per.day = NULL,
      dosing.matrix = NULL,
      daily.dose = NULL
    ),
    suppress.messages = TRUE
  )))

  expect_true(is.matrix(out.pbtk) || is.data.frame(out.pbtk))
  expect_true(all(c("time", "Cplasma", "AUC") %in% colnames(out.pbtk)))
  expect_equal(out.pbtk, out.model, tolerance = 1e-6)
})

test_that("solve_pbtk and solve_model agree on dosing-matrix output (Methenamine)", {
  skip_on_cran()

  dm <- matrix(c(0, 1, 2, 5, 5, 5), nrow = 3)
  colnames(dm) <- c("time", "dose")

  out.pbtk <- suppressWarnings(solve_pbtk(
    chem.name = "Methenamine",
    dosing.matrix = dm,
    dose = NULL,
    daily.dose = NULL,
    days = 2.5,
    suppress.messages = TRUE
  )[190:201, ])
  out.model <- suppressWarnings(solve_model(
    chem.name = "Methenamine",
    model = "pbtk",
    days = 2.5,
    dosing = list(
      initial.dose = NULL,
      doses.per.day = NULL,
      daily.dose = NULL,
      dosing.matrix = dm
    ),
    suppress.messages = TRUE
  )[190:201, ])

  expect_equal(out.pbtk, out.model, tolerance = 1e-6)
  # The dose at time ~2 (from the dosing matrix's second row) should produce
  # a jump in gut lumen amount:
  expect_true(out.pbtk[11, "Agutlumen"] > out.pbtk[10, "Agutlumen"])
})

test_that("calc_analytic_css runs for several chemical/model combinations", {
  skip_on_cran()

  expect_equal(
    suppressWarnings(calc_analytic_css(
      chem.name = "Betaxolol",
      suppress.messages = TRUE
    )),
    0.4134,
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
  expect_equal(
    suppressWarnings(calc_analytic_css(
      chem.name = "Tacrine",
      model = "pbtk",
      suppress.messages = TRUE
    )),
    0.001053,
    tolerance = 1e-2,
    ignore_attr = TRUE
  )
  expect_equal(
    suppressWarnings(calc_analytic_css(
      chem.name = "Dicofol",
      model = "1compartment",
      suppress.messages = TRUE
    )),
    19.99,
    tolerance = 1e-2,
    ignore_attr = TRUE
  )
  expect_equal(
    suppressWarnings(calc_analytic_css(
      chem.name = "Diflubenzuron",
      model = "3compartment",
      suppress.messages = TRUE
    )),
    69.65,
    tolerance = 1e-2,
    ignore_attr = TRUE
  )
  expect_equal(
    suppressWarnings(calc_analytic_css(
      chem.name = "Theobromine",
      model = "3compartmentss",
      suppress.messages = TRUE
    )),
    0.0003378,
    tolerance = 1e-2,
    ignore_attr = TRUE
  )
})

test_that("solve_3comp runs for Terbufos (default initial dose) and Methenamine (dosing matrix)", {
  skip_on_cran()

  out <- suppressWarnings(head(solve_3comp(
    chem.name = "Terbufos",
    daily.dose = NULL,
    dose = 1,
    days = 1,
    suppress.messages = TRUE
  )))
  expect_true(is.matrix(out) || is.data.frame(out))
  expect_true(all(c("time", "Cplasma", "AUC") %in% colnames(out)))
  expect_equal(unname(out[1, "time"]), 0)
  expect_true(all(out[, "AUC"] >= 0))

  dm <- matrix(c(0, 1, 2, 5, 5, 5), nrow = 3)
  colnames(dm) <- c("time", "dose")
  out2 <- suppressWarnings(solve_3comp(
    chem.name = "Methenamine",
    dosing.matrix = dm,
    dose = NULL,
    daily.dose = NULL,
    days = 2.5,
    suppress.messages = TRUE
  )[190:201, ])
  expect_true(out2[11, "Aintestine"] > out2[10, "Aintestine"])
})
