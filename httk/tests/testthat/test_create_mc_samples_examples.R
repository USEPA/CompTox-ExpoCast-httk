context("create_mc_samples examples")

test_that("create_mc_samples runs on documentation examples", {
  skip_on_cran()

  # We can use the Monte Carlo functions by passing a table
  # where each row represents a different Monte Carlo draw of parameters:
  p <- create_mc_samples(chem.cas = "80-05-7", suppress.messages = TRUE)

  expect_no_error(calc_mc_css(parameters = p, suppress.messages = TRUE))
  expect_no_error(calc_mc_css(parameters = p, suppress.messages = TRUE))
  expect_no_error(15 / calc_mc_css(parameters = p, output.units = "uM", suppress.messages = TRUE))
  expect_no_error(calc_mc_oral_equiv(15, parameters = p, suppress.messages = TRUE))

  set.seed(42)
  mypop <- httkpop_generate(method = "virtual individuals",
                            gendernum = list(Female = 80, Male = 20),
                            agelim_years = c(20, 65),
                            reths = c("Mexican American", "Non-Hispanic Black"),
                            weight_category = c("Underweight", "Normal", "Overweight"))

  expect_no_error(
    create_mc_samples(chem.name = "bisphenola", httkpop = FALSE, httkpop.dt = mypop, suppress.messages = TRUE)
  )
  expect_no_error(
    create_mc_samples(chem.name = "bisphenola", httkpop.dt = mypop, suppress.messages = TRUE)
  )
  expect_no_error(
    create_mc_samples(chem.name = "bisphenola", httkpop = FALSE, suppress.messages = TRUE)
  )
})
