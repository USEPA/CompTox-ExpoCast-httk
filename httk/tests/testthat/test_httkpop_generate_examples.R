context("httkpop_generate examples")

test_that("httkpop_generate runs on documentation examples", {
  skip_on_cran()

  set.seed(42)
  expect_no_error(httkpop_generate(method = "direct resampling", nsamp = 100))

  set.seed(42)
  mypop <- httkpop_generate(method = "virtual individuals",
                            gendernum = list(Female = 80, Male = 20),
                            agelim_years = c(20, 65),
                            reths = c("Mexican American", "Non-Hispanic Black"),
                            weight_category = c("Underweight", "Normal", "Overweight"))
  expect_true(nrow(mypop) == 100)

  samps1 <- create_mc_samples(chem.name = "bisphenola",
                              httkpop = FALSE,
                              httkpop.dt = mypop, suppress.messages = TRUE)
  samps2 <- create_mc_samples(chem.name = "bisphenola",
                              httkpop.dt = mypop, suppress.messages = TRUE)
  samps3 <- create_mc_samples(chem.name = "bisphenola",
                              httkpop = FALSE, suppress.messages = TRUE)
  expect_no_error(samps1)
  expect_no_error(samps2)
  expect_no_error(samps3)

  expect_no_error(
    calc_mc_oral_equiv(conc = 10,
                       chem.name = "bisphenola",
                       httkpop.dt = mypop,
                       return.samples = TRUE, suppress.messages = TRUE)
  )
  expect_no_error(
    calc_mc_oral_equiv(conc = 2,
                       chem.name = "triclosan",
                       httkpop.dt = mypop,
                       return.samples = TRUE, suppress.messages = TRUE)
  )
})
