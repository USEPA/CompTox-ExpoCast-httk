context("parameterize_sumclearances examples")

test_that("parameterize_sumclearances/parameterize_steadystate topic examples run", {
  skip_on_cran()

  expect_no_error(
    parameterize_steadystate(chem.name = "Bisphenol-A", species = "Rat", suppress.messages = TRUE)
  )
  expect_no_error(
    parameterize_steadystate(chem.cas = "80-05-7", suppress.messages = TRUE)
  )
})
