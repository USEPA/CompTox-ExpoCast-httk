context("calc_half_life examples")

test_that("calc_half_life runs on documentation examples", {
  skip_on_cran()

  expect_no_error(calc_half_life(chem.cas = "80-05-7", suppress.messages = TRUE))
  expect_no_error(calc_half_life(chem.name = "bisphenola", model = "1compartment", suppress.messages = TRUE))
  expect_no_error(calc_half_life(chem.name = "Ibuprofen", suppress.messages = TRUE))
  expect_no_error(calc_half_life(chem.name = "bisphenola", suppress.messages = TRUE))
  expect_no_error(
    calc_half_life(chem.name = "bisphenola", species = "monkey",
      parameterize.args.list = list(default.to.human = TRUE), suppress.messages = TRUE)
  )
  expect_no_error(
    calc_half_life(dtxsid = "DTXSID7040150", model = "pfas1compartment", suppress.messages = TRUE)
  )
  expect_no_error(
    calc_half_life(dtxsid = "DTXSID7040150", model = "pfas1compartment", species = "Rat", suppress.messages = TRUE)
  )
  expect_no_error(
    calc_half_life(dtxsid = "DTXSID7040150", model = "pfas1compartment", species = "mouse", suppress.messages = TRUE)
  )
  expect_no_error(
    calc_half_life(dtxsid = "DTXSID7040150", model = "pfas1compartment", species = "monkey", suppress.messages = TRUE)
  )
  expect_no_error(calc_half_life(chem.name = "Bisphenol A", species = "Rat", suppress.messages = TRUE))

  # Volatiles are outside the domain of default model:
  expect_no_error(
    try(calc_half_life(chem.name = "toluene", model = "3compartmentss", suppress.messages = TRUE), silent = TRUE)
  )
})
