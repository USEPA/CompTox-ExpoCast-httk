context("lump_tissues examples")

test_that("lump_tissues runs on documentation examples", {
  skip_on_cran()

  pcs <- predict_partitioning_schmitt(chem.name = "bisphenola", suppress.messages = TRUE)
  tissuelist <- list(
    liver = c("liver"),
    rapid = c("lung", "kidney", "muscle", "brain"),
    fat = c("adipose"),
    slow = c("bone"))

  expect_no_error(lump_tissues(pcs, tissuelist = tissuelist, suppress.messages = TRUE))
})
