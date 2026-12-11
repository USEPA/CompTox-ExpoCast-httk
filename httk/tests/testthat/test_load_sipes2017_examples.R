context("load_sipes2017 examples")

test_that("load_sipes2017 runs on documentation examples", {
  skip_on_cran()

  num.chems <- length(get_cheminfo(suppress.messages = TRUE))

  load_sipes2017(suppress.messages = TRUE)

  # Here's a chemical we didn't have before:
  expect_no_error(calc_css(chem.cas = "26040-51-7", suppress.messages = TRUE))

  expect_true(length(get_cheminfo(suppress.messages = TRUE)) >= num.chems)

  reset_httk()
  expect_equal(num.chems, length(get_cheminfo(suppress.messages = TRUE)))

  chem1 <- "101-05-3"
  chem2 <- "2971-36-0"
  a1 <- suppressWarnings(parameterize_steadystate(chem.cas = chem1, suppress.messages = TRUE))
  a2 <- suppressWarnings(parameterize_steadystate(chem.cas = chem2, suppress.messages = TRUE))

  # chem1 already has measured Clint and Funbound.plasma (Funbound.plasma = 0),
  # so with overwrite=FALSE, load_sipes2017() will not touch either value --
  # add_chemtable only fills genuinely missing values when overwrite=FALSE. A
  # measured Fup = 0 is still a real (if unusable-by-Schmitt) measured value,
  # not a missing one, so it is preserved rather than replaced.
  load_sipes2017(chem_include = chem1, suppress.messages = TRUE)
  a3 <- suppressWarnings(parameterize_steadystate(chem.cas = chem1, suppress.messages = TRUE))
  a4 <- suppressWarnings(parameterize_steadystate(chem.cas = chem2, suppress.messages = TRUE))
  expect_equal(a1[["Clint"]], a3[["Clint"]])
  expect_equal(a1[["Funbound.plasma"]], a3[["Funbound.plasma"]])
  expect_equal(a2[["Clint"]], a4[["Clint"]])
  expect_equal(a2[["Funbound.plasma"]], a4[["Funbound.plasma"]])

  # With overwrite=TRUE, chem1's existing measured Clint and Funbound.plasma
  # (including the measured Fup = 0) are replaced by the Sipes et al. (2017)
  # QSPR predictions:
  reset_httk()
  load_sipes2017(chem_include = chem1, overwrite = TRUE, suppress.messages = TRUE)
  a5 <- suppressWarnings(parameterize_steadystate(chem.cas = chem1, suppress.messages = TRUE))
  a6 <- suppressWarnings(parameterize_steadystate(chem.cas = chem2, suppress.messages = TRUE))
  expect_false(isTRUE(all.equal(a1[["Clint"]], a5[["Clint"]])))
  expect_false(isTRUE(all.equal(a1[["Funbound.plasma"]], a5[["Funbound.plasma"]])))
  # chem2 was excluded via chem_include, so it should remain unaffected:
  expect_equal(a2[["Clint"]], a6[["Clint"]])
  expect_equal(a2[["Funbound.plasma"]], a6[["Funbound.plasma"]])

  reset_httk()
})
