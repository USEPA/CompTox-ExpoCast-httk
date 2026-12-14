context("parameterize_pfas1comp examples")

test_that("parameterize_pfas1comp runs on documentation examples", {
  skip_on_cran()

  # Human elimination rate for PFOA:
  expect_no_error(parameterize_pfas1comp(dtxsid = "DTXSID8031865", suppress.messages = TRUE)$kelim)
  # Female rat is much faster than human:
  expect_no_error(
    parameterize_pfas1comp(dtxsid = "DTXSID8031865", species = "rat", suppress.messages = TRUE)$kelim
  )
  # Male rat is slower than female but faster than humans:
  expect_no_error(
    parameterize_pfas1comp(dtxsid = "DTXSID8031865", species = "rat", sex = "male", suppress.messages = TRUE)$kelim
  )
})
