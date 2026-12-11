context("convert_solve_x examples")

test_that("convert_solve_x runs on documentation examples", {
  skip_on_cran()

  output.mat <- solve_1comp(dtxsid = "DTXSID0020573", days = 1, suppress.messages = TRUE)
  expect_no_error(
    convert_solve_x(output.units = "mg",
                    model.output.mat = output.mat,
                    model = "1compartment",
                    dtxsid = "DTXSID0020573", suppress.messages = TRUE)
  )
})
