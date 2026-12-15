context("calc_elimination_rate examples")

test_that("calc_elimination_rate runs on documentation examples", {
  skip_on_cran()

  expect_no_error(calc_elimination_rate(chem.name = "Ibuprofen", suppress.messages = TRUE))
  expect_no_error(calc_elimination_rate(chem.name = "Bisphenol A", suppress.messages = TRUE))
  expect_no_error(
    calc_elimination_rate(chem.name = "bisphenola", species = "monkey",
      parameterize.args.list = list(default.to.human = TRUE), suppress.messages = TRUE)
  )
  expect_no_error(
    calc_elimination_rate(dtxsid = "DTXSID7040150", model = "pfas1compartment", suppress.messages = TRUE)
  )
  expect_no_error(
    calc_elimination_rate(dtxsid = "DTXSID7040150", model = "pfas1compartment", species = "Rat", suppress.messages = TRUE)
  )
  expect_no_error(
    calc_elimination_rate(dtxsid = "DTXSID7040150", model = "pfas1compartment", species = "mouse", suppress.messages = TRUE)
  )
  expect_no_error(
    calc_elimination_rate(dtxsid = "DTXSID7040150", model = "pfas1compartment", species = "monkey", suppress.messages = TRUE)
  )
  expect_no_error(
    calc_elimination_rate(chem.name = "Bisphenol A", species = "Rat", suppress.messages = TRUE)
  )

  # Non-restrictive clearance should be faster:
  kelim1 <- calc_elimination_rate(chem.cas = "80-05-7", suppress.messages = TRUE)
  kelim2 <- calc_elimination_rate(chem.cas = "80-05-7",
                                  restrictive.clearance = FALSE, suppress.messages = TRUE)
  expect_true(kelim2 > kelim1)
})
