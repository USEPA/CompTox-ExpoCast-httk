context("load_pradeep2020 examples")

test_that("load_pradeep2020 runs on documentation examples", {
  skip_on_cran()

  num.chems <- length(get_cheminfo(suppress.messages = TRUE))

  load_pradeep2020(suppress.messages = TRUE)
  load_pradeep2020(overwrite = TRUE, suppress.messages = TRUE)

  expect_true(length(get_cheminfo(suppress.messages = TRUE)) >= num.chems)

  reset_httk()
  expect_equal(num.chems, length(get_cheminfo(suppress.messages = TRUE)))

  chem1 <- "101-05-3"
  chem2 <- "2971-36-0"
  a1 <- parameterize_steadystate(chem.cas = chem1, suppress.messages = TRUE)
  a2 <- parameterize_steadystate(chem.cas = chem2, suppress.messages = TRUE)

  load_pradeep2020(chem_include = chem1, suppress.messages = TRUE)
  a3 <- parameterize_steadystate(chem.cas = chem1, suppress.messages = TRUE)
  expect_equal(a1[["Clint"]], a3[["Clint"]])

  load_pradeep2020(chem_include = chem1, overwrite = TRUE, suppress.messages = TRUE)
  a5 <- parameterize_steadystate(chem.cas = chem1, suppress.messages = TRUE)
  expect_false(isTRUE(all.equal(a1[["Clint"]], a5[["Clint"]])))

  reset_httk()
})
