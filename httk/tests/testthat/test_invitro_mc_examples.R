context("invitro_mc examples")

test_that("invitro_mc runs on documentation examples", {
  skip_on_cran()

  set.seed(42)

  # Pull mean chemical-specific values:
  chem.props <- parameterize_pbtk(chem.name = "bisphenolb", suppress.messages = TRUE)

  # Convert to data.table with one row per sample:
  parameters.dt <- monte_carlo(chem.props, samples = 100, suppress.messages = TRUE)

  # Use httk-pop to generate a population:
  pop <- httkpop_generate(method = "direct resampling", nsamp = 100)

  # Overwrite parameters specified by httk-pop:
  parameters.dt[, names(pop) := pop]

  # Vary in vitro parameters:
  expect_no_error(invitro_mc(parameters.dt, samples = 100, suppress.messages = TRUE))
})
