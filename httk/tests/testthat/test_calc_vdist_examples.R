context("calc_vdist examples")

test_that("calc_vdist runs on documentation examples", {
  skip_on_cran()

  expect_no_error(calc_vdist(chem.cas = "80-05-7", suppress.messages = TRUE))
  expect_no_error(calc_vdist(chem.name = "Ibuprofen", suppress.messages = TRUE))
  expect_no_error(calc_vdist(
    chem.name = "bisphenola",
    suppress.messages = TRUE
  ))
  expect_no_error(
    calc_vdist(
      chem.name = "bisphenola",
      species = "monkey",
      default.to.human = TRUE,
      suppress.messages = TRUE
    )
  )
  expect_no_error(calc_vdist(
    chem.name = "Bisphenol A",
    species = "Rat",
    suppress.messages = TRUE
  ))

  # Create a list of parameters (that you can potentially change):
  p <- parameterize_schmitt(chem.name = "propranolol", suppress.messages = TRUE)
  # Need to use those parameters to predict partition coefficients:
  PCs <- predict_partitioning_schmitt(parameters = p, suppress.messages = TRUE)
  # Need the tissue volumes from tissue.data:
  vols <- list()
  for (this.tissue in gsub("2pu", "", gsub("K", "", names(PCs)))) {
    if (this.tissue != "rbc") {
      vols[[paste0("V", this.tissue, "c")]] <-
        subset(
          tissue.data,
          Tissue == this.tissue &
            tolower(Species) == "human" &
            variable == "Vol (L/kg)"
        )$value
    }
  }
  # Lump the tissues into a single volume of distribution
  expect_no_error(calc_vdist(
    parameters = c(p, PCs, vols),
    suppress.messages = TRUE
  ))
})
