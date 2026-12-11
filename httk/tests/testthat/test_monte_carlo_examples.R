context("monte_carlo examples")

test_that("monte_carlo runs on documentation examples", {
  skip_on_cran()

  # Set up means:
  params <- parameterize_pbtk(chem.name = "zoxamide", suppress.messages = TRUE)
  # Nothing changes:
  expect_no_error(monte_carlo(params, suppress.messages = TRUE))

  vary.params <- NULL
  for (this.param in names(params)[!(names(params) %in%
    c("Funbound.plasma", "pKa_Donor", "pKa_Accept")) &
    !is.na(as.numeric(params))]) vary.params[this.param] <- 0.2

  # Most everything varies with CV of 0.2:
  expect_no_error(
    monte_carlo(parameters = params, cv.params = vary.params, suppress.messages = TRUE)
  )

  censored.params <- list(Funbound.plasma = list(cv = 0.2, lod = 0.01))
  # Fup is censored below 0.01:
  expect_no_error(
    monte_carlo(
      parameters = params,
      cv.params = vary.params,
      censored.params = censored.params, suppress.messages = TRUE)
  )
})
