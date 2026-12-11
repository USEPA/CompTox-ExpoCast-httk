context("solve_1tri_pbtk examples")

test_that("solve_1tri_pbtk runs on documentation examples", {
  skip_on_cran()

  expect_no_error(
    solve_1tri_pbtk(chem.name = "Bisphenol-A", daily.dose = 1, doses.per.day = 3, suppress.messages = TRUE)
  )
})
