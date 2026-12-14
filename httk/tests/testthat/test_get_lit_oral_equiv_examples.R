context("get_lit_oral_equiv / get_wetmore_oral_equiv examples")

test_that("get_lit_oral_equiv runs on documentation examples", {
  skip_on_cran()

  set.seed(3821)
  table <- NULL
  for (this.cas in sample(get_lit_cheminfo(suppress.messages = TRUE), 5)) {
    table <- rbind(
      table,
      cbind(
        as.data.frame(this.cas),
        as.data.frame(get_lit_oral_equiv(
          conc = 1,
          chem.cas = this.cas,
          suppress.messages = TRUE
        ))
      )
    )
  }
  expect_true(nrow(table) == 5)

  expect_no_error(get_lit_oral_equiv(
    0.1,
    chem.cas = "34256-82-1",
    suppress.messages = TRUE
  ))
  expect_no_error(
    get_lit_oral_equiv(
      0.1,
      chem.cas = "34256-82-1",
      which.quantile = c(0.05, 0.5, 0.95),
      suppress.messages = TRUE
    )
  )
})

test_that("get_wetmore_oral_equiv runs on documentation examples", {
  skip_on_cran()

  expect_no_error(get_wetmore_oral_equiv(
    0.1,
    chem.cas = "34256-82-1",
    suppress.messages = TRUE
  ))
  expect_no_error(
    get_wetmore_oral_equiv(
      0.1,
      chem.cas = "34256-82-1",
      which.quantile = c(0.05, 0.5, 0.95),
      suppress.messages = TRUE
    )
  )
})
