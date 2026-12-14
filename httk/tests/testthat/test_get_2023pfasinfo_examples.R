context("get_2023pfasinfo examples")

test_that("get_2023pfasinfo runs on documentation examples", {
  skip_on_cran()

  ids <- get_2023pfasinfo(info = "dtxsid", suppress.messages = TRUE)
  expect_true(length(ids) > 0)

  PFASCssTable <- NULL
  for (this.id in ids) {
    PFASCssTable <- rbind(PFASCssTable, data.frame(
      DTXSID = this.id,
      Css = try(calc_analytic_css(dtxsid = this.id,
                                   model = "sumclearancespfas",
                                   suppress.messages = TRUE))))
  }

  expect_true(nrow(PFASCssTable) == length(ids))
})
