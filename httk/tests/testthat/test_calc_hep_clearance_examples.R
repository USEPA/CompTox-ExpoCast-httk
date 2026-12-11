context("calc_hep_clearance / calc_hepatic_clearance examples")

test_that("calc_hep_clearance runs on documentation examples", {
  skip_on_cran()

  expect_no_error(
    calc_hep_clearance(chem.name = "Ibuprofen", hepatic.model = "unscaled", suppress.messages = TRUE)
  )
  expect_no_error(
    calc_hep_clearance(chem.name = "Ibuprofen", well.stirred.correction = FALSE, suppress.messages = TRUE)
  )
})
