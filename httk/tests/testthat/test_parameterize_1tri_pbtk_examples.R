context("parameterize_1tri_pbtk examples")

test_that("parameterize_1tri_pbtk runs on documentation examples", {
  skip_on_cran()

  expect_no_error(parameterize_1tri_pbtk(dtxsid = "DTXSID7020182", suppress.messages = TRUE))
  expect_no_error(parameterize_1tri_pbtk(chem.name = "Bisphenol-A", suppress.messages = TRUE))
})
