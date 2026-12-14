context("honda.ivive examples")

test_that("honda.ivive runs on documentation examples", {
  skip_on_cran()

  expect_no_error(honda.ivive(method = "Honda1", tissue = NULL))
  expect_no_error(honda.ivive(
    method = "Honda1",
    tissue = NULL,
    suppress.messages = TRUE
  ))
})
