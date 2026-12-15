context("load_honda2025 examples")

test_that("load_honda2025 runs on documentation examples", {
  skip_on_cran()

  expect_no_error(load_honda2025(suppress.messages = TRUE))
  expect_no_error(load_honda2025(overwrite = TRUE, suppress.messages = TRUE))
  reset_httk()
})
