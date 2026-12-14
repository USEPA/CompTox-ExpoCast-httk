context("calc_rblood2plasma examples")

test_that("calc_rblood2plasma runs on documentation examples", {
  skip_on_cran()

  expect_no_error(calc_rblood2plasma(chem.name = "Bisphenol A", suppress.messages = TRUE))
  expect_no_error(calc_rblood2plasma(chem.name = "Bisphenol A", species = "Rat", suppress.messages = TRUE))
})
