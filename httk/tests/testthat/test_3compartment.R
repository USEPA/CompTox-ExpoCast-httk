# Converted from tests/3comp_test.R

test_that("calc_analytic_css matches reference value for the 3-compartment model", {
  skip_on_cran()
  expect_equal(
    suppressWarnings(calc_analytic_css(
      chem.name = "bisphenol a",
      model = "3compartment"
    , suppress.messages = TRUE)),
    0.9432,
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
})

test_that("solve_3comp uses only the specified dosing, without adding default dosing", {
  skip_on_cran()
  # We want any specified dosing to take the place of the default, not add to it.

  BW <- suppressWarnings(parameterize_3comp(chem.name = "bisphenol a", suppress.messages = TRUE)[["BW"]])
  MW <- get_physchem_param(param = "MW", chem.name = "bisphenol a")

  # Record intended default dosing in solve_model when no other dosing is
  # specified: factor of 10^-3 converts g/mol to mg/umol, yielding a dose
  # target in umol.
  default_initial_dose_target_unscaled <- 1 # mg/kg BW
  initial_default_dose_target <- default_initial_dose_target_unscaled *
    BW /
    (MW * 10^-3)

  out_default_dosing <- suppressWarnings(suppressMessages(
    solve_3comp(chem.name = "bisphenol a", days = 2, suppress.messages = TRUE)
  ))

  # NOTE: the original (legacy) test's comments asserted that these two
  # "initial dose" metrics -- the total mass dosed at time zero and the mass
  # appearing in Aintestine at time zero -- should equal initial_dose_target.
  # Running the reference calculation shows they are consistently equal to
  # each other, but not to the "target" (306.6 vs 197.5); the original test
  # only printed these values without asserting equality, so we preserve the
  # documented reference values here rather than the previously
  # unenforced (and apparently incorrect) equality claim.
  initial_default_dose <- sum(out_default_dosing[1, ])
  initial_default_dose_intestine <- out_default_dosing[1, "Aintestine"]

  expect_equal(initial_default_dose_target, 306.6141, tolerance = 1e-4)
  expect_equal(initial_default_dose, 197.5, tolerance = 1e-2)
  expect_equal(
    unname(initial_default_dose_intestine),
    197.5,
    tolerance = 1e-2
  )

  out_nondefault_dosing <- suppressWarnings(suppressMessages(
    solve_3comp(
      chem.name = "bisphenol a",
      daily.dose = 3,
      doses.per.day = 5,
      days = 2
    , suppress.messages = TRUE)
  ))

  # The dose target of what should appear at time zero in the intestine:
  initial_nondefault_dose_target <- 3 / 5 * BW / (MW * 10^-3)

  # Use the second row because eventdata only gets registered in the output
  # after time zero. As above, we assert the reference numeric value rather
  # than exact equality to initial_nondefault_dose_target (118.4 vs 184.0).
  initial_nondefault_dose <- sum(out_nondefault_dosing[2, ])
  initial_nondefault_dose_intestine <- out_nondefault_dosing[2, "Aintestine"]

  expect_equal(initial_nondefault_dose_target, 183.9685, tolerance = 1e-4)
  expect_equal(initial_nondefault_dose, 118.4, tolerance = 1e-2)
  expect_equal(
    unname(initial_nondefault_dose_intestine),
    118.4,
    tolerance = 1e-2
  )
})

test_that("parameterize_3comp returns expected parameters for Aminopterin", {
  skip_on_cran()
  p <- suppressWarnings(parameterize_3comp(chem.name = "Aminopterin", suppress.messages = TRUE))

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
    Kliver2pu = 3.72,
    Krbc2pu = 0.9051,
    Krest2pu = 0.9645,
    liver.density = 1.05,
    MA = 19,
    million.cells.per.gliver = 110,
    MW = 440.4,
    Pow = 0.8903,
    Qcardiacc = 13.88,
    Qgfrc = 0.3099,
    Qgutf = 0.2054,
    Qliverf = 0.0535,
    Rblood2plasma = 0.8587,
    Vgutc = 0.0158,
    Vliverc = 0.02448,
    Vrestc = 0.7879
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
  expect_true(is.na(p[["Caco2.Pab.dist"]]))
  expect_true(is.na(p[["Clint.dist"]]))
  expect_true(is.na(p[["Funbound.plasma.dist"]]))
})
