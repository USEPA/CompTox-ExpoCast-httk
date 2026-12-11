context("get_lit_css / get_wetmore_css examples")

test_that("get_lit_css runs on documentation examples", {
  skip_on_cran()

  expect_no_error(get_lit_css(
    chem.cas = "34256-82-1",
    suppress.messages = TRUE
  ))
  expect_no_error(
    get_lit_css(
      chem.cas = "34256-82-1",
      species = "Rat",
      which.quantile = 0.5,
      suppress.messages = TRUE
    )
  )
  expect_no_error(
    get_lit_css(
      chem.cas = "80-05-7",
      daily.dose = 1,
      which.quantile = 0.5,
      output.units = "uM",
      suppress.messages = TRUE
    )
  )
})

test_that("get_wetmore_css runs on documentation examples", {
  skip_on_cran()

  expect_no_error(get_wetmore_css(
    chem.cas = "34256-82-1",
    suppress.messages = TRUE
  ))
  expect_no_error(
    get_wetmore_css(
      chem.cas = "34256-82-1",
      species = "Rat",
      which.quantile = 0.5,
      suppress.messages = TRUE
    )
  )
  expect_no_error(
    get_wetmore_css(
      chem.cas = "80-05-7",
      daily.dose = 1,
      which.quantile = 0.5,
      output.units = "uM",
      suppress.messages = TRUE
    )
  )
})
