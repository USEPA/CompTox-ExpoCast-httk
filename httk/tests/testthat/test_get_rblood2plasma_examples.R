context("get_rblood2plasma examples")

test_that("get_rblood2plasma runs on documentation examples", {
  skip_on_cran()

  expect_no_error(get_rblood2plasma(
    chem.name = "Bisphenol A",
    suppress.messages = TRUE
  ))
  expect_no_error(get_rblood2plasma(
    chem.name = "Bisphenol A",
    species = "Rat",
    suppress.messages = TRUE
  ))
})
