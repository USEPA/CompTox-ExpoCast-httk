context("get_modelinfo examples")

test_that("get_modelinfo runs on documentation examples", {
  skip_on_cran()

  expect_no_error(get_modelinfo("param.names", suppress.messages = TRUE))
  expect_no_error(get_modelinfo("DOI", model = "dermal_1subcomp", suppress.messages = TRUE))
})
