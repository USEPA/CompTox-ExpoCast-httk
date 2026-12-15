context("parameterize_1comp examples")

test_that("parameterize_1comp runs on documentation examples", {
  skip_on_cran()

  parameters1 <- parameterize_1comp(chem.name = "Bisphenol-A", species = "Rat", suppress.messages = TRUE)
  expect_no_error(
    parameterize_1comp(chem.cas = "80-05-7",
                       restrictive.clearance = FALSE,
                       species = "rabbit",
                       default.to.human = TRUE, suppress.messages = TRUE)
  )

  # This will not work because Diquat dibromide monohydrate's
  # Henry's Law Constant is above the default domain:
  expect_error(
    parameterize_1comp(chem.cas = "6385-62-2", suppress.messages = TRUE),
    class = NULL
  )

  # But we can turn off checking for phys-chem properties:
  expect_no_error(
    parameterize_1comp(chem.cas = "6385-62-2", physchem.exclude = FALSE, suppress.messages = TRUE)
  )

  expect_no_error(solve_1comp(parameters = parameters1, days = 1, suppress.messages = TRUE))
})
