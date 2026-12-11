context("calc_total_clearance examples")

test_that("calc_total_clearance runs on documentation examples", {
  skip_on_cran()

  expect_no_error(calc_total_clearance(chem.name = "Ibuprofen", suppress.messages = TRUE))
  expect_no_error(calc_total_clearance(chem.name = "bisphenola", suppress.messages = TRUE))
  expect_no_error(
    calc_total_clearance(chem.name = "bisphenola", species = "monkey",
      parameterize.args.list = list(default.to.human = TRUE), suppress.messages = TRUE)
  )
  expect_no_error(
    calc_total_clearance(dtxsid = "DTXSID7040150", model = "pfas1compartment", suppress.messages = TRUE)
  )
  expect_no_error(
    calc_total_clearance(dtxsid = "DTXSID7040150", model = "pfas1compartment", species = "Rat", suppress.messages = TRUE)
  )
  expect_no_error(
    calc_total_clearance(dtxsid = "DTXSID7040150", model = "pfas1compartment", species = "mouse", suppress.messages = TRUE)
  )
  expect_no_error(
    calc_total_clearance(dtxsid = "DTXSID7040150", model = "pfas1compartment", species = "monkey", suppress.messages = TRUE)
  )
})
