context("parameterize_schmitt examples")

test_that("parameterize_schmitt runs on documentation examples", {
  skip_on_cran()

  # Create a list of parameters (that you can potentially change):
  p <- parameterize_schmitt(chem.name = "bisphenola", suppress.messages = TRUE)

  # Predict the partition coefficients using a list of parameters:
  PCs <- predict_partitioning_schmitt(parameters = p, suppress.messages = TRUE)

  # Lump the tissues into the compartments for model "pbtk":
  expect_no_error(lump_tissues(PCs, suppress.messages = TRUE))

  # Lump the tissues into a single volume of distribution
  # (Note: without tissue volumes supplied, this hits calc_vdist's
  # "insufficient parameters" fallback and returns NA by design -- this
  # matches the documented example as written.)
  expect_no_error(calc_vdist(parameters = c(p, PCs), suppress.messages = TRUE))
})
