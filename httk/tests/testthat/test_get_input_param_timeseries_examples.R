context("get_input_param_timeseries examples")

test_that("get_input_param_timeseries runs on documentation examples", {
  skip_on_cran()

  params <- parameterize_pbtk(
    chem.name = "Bisphenol A",
    suppress.messages = TRUE
  )

  pop.phys <- httkpop_generate(
    method = "virtual individuals",
    nsamp = 2500,
    agelim_years = c(18, 79),
    weight_category = c("Normal")
  )
  pop.params <- create_mc_samples(
    chem.name = "Bisphenol A",
    model = "pbtk",
    httkpop.dt = pop.phys,
    suppress.messages = TRUE
  )
  ref.params <- cbind(pop.params, age_months = pop.phys$age_months)

  expect_no_error(
    get_input_param_timeseries(
      model = "pbtk_lifestage",
      chem.name = "Bisphenol A",
      initial.params = params,
      start.age = 600, # age fifty
      days = 365,
      ref.params = ref.params,
      suppress.messages = TRUE
    )
  )
})
