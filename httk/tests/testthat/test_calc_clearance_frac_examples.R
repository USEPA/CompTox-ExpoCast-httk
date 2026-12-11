context("calc_clearance_frac examples")

test_that("calc_clearance_frac runs on documentation examples", {
  skip_on_cran()

  expect_no_error(
    calc_clearance_frac(chem.name = "bisphenola", suppress.messages = TRUE)
  )

  expect_no_error(
    calc_clearance_frac(chem.name = "bisphenola",
                        model = "pbtk",
                        fraction.params = c("Qgfrc", "Clmetabolismc"), suppress.messages = TRUE)
  )

  expect_no_error(
    calc_clearance_frac(chem.name = "bisphenola",
                        model = "sumclearances",
                        fraction.params = c("Clint", "Qgfrc", "Qalvc"), suppress.messages = TRUE)
  )

  expect_no_error(
    calc_clearance_frac(chem.name = "toluene",
                        model = "sumclearances",
                        fraction.params = c("Clint", "Qgfrc", "Qalvc"), suppress.messages = TRUE)
  )

  expect_no_error(
    calc_clearance_frac(chem.name = "toluene",
                        model = "3compartment2",
                        fraction.params = c("Clmetabolismc", "Qgfrc", "Qalvc"), suppress.messages = TRUE)
  )
})
