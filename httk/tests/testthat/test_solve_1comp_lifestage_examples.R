context("solve_1comp_lifestage examples")

test_that("solve_1comp_lifestage runs on documentation examples", {
  skip_on_cran()

  params <- parameterize_1comp(chem.name = "Bisphenol A", suppress.messages = TRUE)

  pop.phys <- httkpop_generate(method = "virtual individuals",
                               nsamp = 2500,
                               agelim_years = c(18, 79),
                               weight_category = c("Normal"))
  pop.params <- create_mc_samples(chem.name = "Bisphenol A",
                                  model = "1compartment",
                                  httkpop.dt = pop.phys, suppress.messages = TRUE)
  ref.params <- cbind(pop.params,
                      age_months = pop.phys$age_months)

  expect_no_error(
    solve_1comp_lifestage(chem.name = "Bisphenol A",
                          parameters = params,
                          days = 365,
                          start.age = 600, # age fifty
                          ref.params = ref.params,
                          doses.per.day = 3,
                          daily.dose = 1, suppress.messages = TRUE)
  )
})
