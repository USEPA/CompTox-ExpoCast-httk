context("available_rblood2plasma examples")

test_that("available_rblood2plasma runs on documentation examples", {
  skip_on_cran()

  expect_no_error(
    available_rblood2plasma(chem.name = "Bisphenol A", adjusted.Funbound.plasma = FALSE, suppress.messages = TRUE)
  )
  expect_no_error(
    available_rblood2plasma(chem.name = "Bisphenol A", species = "Rat", suppress.messages = TRUE)
  )
})
