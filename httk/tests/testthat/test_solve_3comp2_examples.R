context("solve_3comp2 examples")

test_that("solve_3comp2 runs on documentation examples", {
  skip_on_cran()

  expect_no_error(
    solve_3comp2(dtxsid = "DTXSID0020573", route = "inhalation",
                dose = 1, input.units = "ppmv", suppress.messages = TRUE)
  )
})
