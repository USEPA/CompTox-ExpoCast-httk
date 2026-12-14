context("get_lit_cheminfo / get_wetmore_cheminfo examples")

test_that("get_lit_cheminfo runs on documentation examples", {
  skip_on_cran()

  expect_no_error(get_lit_cheminfo(suppress.messages = TRUE))
  expect_no_error(get_lit_cheminfo(
    info = c("CAS", "MW"),
    suppress.messages = TRUE
  ))
})

test_that("get_wetmore_cheminfo runs on documentation examples", {
  skip_on_cran()

  expect_no_error(get_wetmore_cheminfo(suppress.messages = TRUE))
  expect_no_error(get_wetmore_cheminfo(
    info = c("CAS", "MW"),
    suppress.messages = TRUE
  ))
})
