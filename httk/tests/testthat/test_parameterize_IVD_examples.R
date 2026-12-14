context("parameterize_IVD examples")

test_that("parameterize_IVD runs on documentation examples", {
  skip_on_cran()

  output <- parameterize_IVD(casrn.vector = c("15687-27-1"))
  expect_no_error(print(output))
})
