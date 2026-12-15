context(
  "calc_total_clearance / calc_half_life parameterize.args.list forwarding"
)

# Regression tests for a bug where calc_total_clearance() and calc_half_life()
# forwarded their `...` argument directly into the initial parameterize_model()
# call. Per the documented contract, `...` is forwarded only to
# calc_analytic_css()/calc_fbio.oral() (calc_total_clearance) or
# calc_elimination_rate() (calc_half_life); only parameterize.args.list should
# reach parameterize_model(). These tests confirm:
#   1. parameterize.args.list correctly reaches parameterization (so the
#      intended functionality works), and
#   2. passing the same arguments directly via `...` does NOT reach
#      parameterize_model() (so a reversion to `...`-forwarding would be
#      caught by these tests changing behavior/failing).

test_that("calc_half_life: parameterize.args.list reaches parameterize_model, bare ... does not", {
  skip_on_cran()

  # PFAS are outside the sumclearances chemical-class domain by default.
  expect_error(
    calc_half_life(
      dtxsid = "DTXSID8031865",
      model = "sumclearances",
      suppress.messages = TRUE
    )
  )
  # class.exclude=FALSE via parameterize.args.list should let it through.
  expect_no_error(
    calc_half_life(
      dtxsid = "DTXSID8031865",
      model = "sumclearances",
      parameterize.args.list = list(class.exclude = FALSE),
      suppress.messages = TRUE
    )
  )
  # The same argument passed directly (bare ...) must NOT reach
  # parameterize_model/check_model -- it should still error.
  expect_error(
    calc_half_life(
      dtxsid = "DTXSID8031865",
      model = "sumclearances",
      class.exclude = FALSE,
      suppress.messages = TRUE
    )
  )

  # Toluene is outside the physchem domain for 3compartmentss by default.
  expect_error(
    calc_half_life(
      chem.name = "toluene",
      model = "3compartmentss",
      suppress.messages = TRUE
    )
  )
  # physchem.exclude=FALSE via parameterize.args.list bypasses the check
  # (parameterization itself may still return NA half-life, but it must not
  # error out of check_model).
  expect_no_error(
    calc_half_life(
      chem.name = "toluene",
      model = "3compartmentss",
      parameterize.args.list = list(physchem.exclude = FALSE),
      suppress.messages = TRUE
    )
  )
  # Passed directly (bare ...), it must NOT reach parameterize_model, so the
  # domain-check error should still occur.
  expect_error(
    calc_half_life(
      chem.name = "toluene",
      model = "3compartmentss",
      physchem.exclude = FALSE,
      suppress.messages = TRUE
    )
  )
})

test_that("calc_total_clearance: parameterize.args.list reaches parameterize_model, bare ... does not", {
  skip_on_cran()

  # Bisphenol-A lacks sufficient monkey-specific parameters by default.
  expect_error(
    calc_total_clearance(
      chem.name = "bisphenola",
      species = "monkey",
      suppress.messages = TRUE
    )
  )
  # default.to.human=TRUE via parameterize.args.list should let it through.
  expect_no_error(
    calc_total_clearance(
      chem.name = "bisphenola",
      species = "monkey",
      parameterize.args.list = list(default.to.human = TRUE),
      suppress.messages = TRUE
    )
  )
  # The same argument passed directly (bare ...) must NOT reach
  # parameterize_model/check_model -- it should still error.
  expect_error(
    calc_total_clearance(
      chem.name = "bisphenola",
      species = "monkey",
      default.to.human = TRUE,
      suppress.messages = TRUE
    )
  )
})
