context("load_dawson2021 examples")

test_that("load_dawson2021 runs on documentation examples", {
  skip_on_cran()

  num.chems <- length(get_cheminfo(suppress.messages = TRUE))

  load_dawson2021(suppress.messages = TRUE)
  load_dawson2021(overwrite = TRUE, suppress.messages = TRUE)

  expect_true(length(get_cheminfo(suppress.messages = TRUE)) >= num.chems)

  reset_httk()
  expect_equal(num.chems, length(get_cheminfo(suppress.messages = TRUE)))

  chem1 <- "32598-13-3"
  chem2 <- "2971-36-0"
  a1 <- suppressWarnings(parameterize_steadystate(chem.cas = chem1, suppress.messages = TRUE))
  a2 <- suppressWarnings(parameterize_steadystate(chem.cas = chem2, suppress.messages = TRUE))

  # chem1 already has a *measured* Funbound.plasma = 0 (not a missing value),
  # so with overwrite=FALSE, load_dawson2021() will not touch it -- add_chemtable
  # only fills genuinely missing values when overwrite=FALSE. Clint is likewise
  # a pre-existing measured value and is unaffected either way.
  load_dawson2021(chem_include = chem1, suppress.messages = TRUE)
  a3 <- suppressWarnings(parameterize_steadystate(chem.cas = chem1, suppress.messages = TRUE))
  a4 <- suppressWarnings(parameterize_steadystate(chem.cas = chem2, suppress.messages = TRUE))
  expect_equal(a1[["Clint"]], a3[["Clint"]])
  expect_equal(a1[["Funbound.plasma"]], a3[["Funbound.plasma"]])
  expect_equal(a2[["Clint"]], a4[["Clint"]])
  expect_equal(a2[["Funbound.plasma"]], a4[["Funbound.plasma"]])

  # With overwrite=TRUE, chem1's existing measured Clint and Funbound.plasma
  # are replaced by the Dawson et al. (2021) QSPR predictions:
  reset_httk()
  load_dawson2021(chem_include = chem1, overwrite = TRUE, suppress.messages = TRUE)
  a5 <- suppressWarnings(parameterize_steadystate(chem.cas = chem1, suppress.messages = TRUE))
  a6 <- suppressWarnings(parameterize_steadystate(chem.cas = chem2, suppress.messages = TRUE))
  expect_false(isTRUE(all.equal(a1[["Clint"]], a5[["Clint"]])))
  expect_false(isTRUE(all.equal(a1[["Funbound.plasma"]], a5[["Funbound.plasma"]])))
  # chem2 was excluded via chem_include, so it should remain unaffected:
  expect_equal(a2[["Clint"]], a6[["Clint"]])
  expect_equal(a2[["Funbound.plasma"]], a6[["Funbound.plasma"]])

  reset_httk()
})
