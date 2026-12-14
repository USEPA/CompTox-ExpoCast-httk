context("parameterize_3comp2 examples")

test_that("parameterize_3comp2 runs on documentation examples", {
  skip_on_cran()

  parameters <- parameterize_3comp2(chem.name = "Bisphenol-A", species = "Rat", suppress.messages = TRUE)
  expect_no_error(parameters)

  parameters2 <- parameterize_3comp2(chem.cas = "80-05-7",
                                     species = "rabbit", default.to.human = TRUE, suppress.messages = TRUE)
  expect_no_error(solve_3comp2(parameters = parameters2, plots = FALSE, suppress.messages = TRUE))
})
