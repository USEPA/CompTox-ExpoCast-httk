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

test_that("calc_vdist derives volume of distribution from Schmitt parameters alone (no PCs/volumes yet)", {
  skip_on_cran()

  # Regression test for a bug where calc_vdist() would silently return NA
  # (with a "insufficient parameters" warning) when given a full set of
  # Schmitt parameters that had not yet been used to derive partition
  # coefficients ("K*2pu") or tissue volumes ("V*c") -- e.g. the
  # intermediate parameter tables built up by calc_elimination_rate() before
  # it has computed partition coefficients. This scenario (full Schmitt
  # parameters, no PCs/volumes) previously fell through to the
  # "insufficient parameters" branch instead of deriving PCs/volumes from
  # the Schmitt parameters already in hand.
  p <- parameterize_schmitt(chem.cas = "80-05-7", suppress.messages = TRUE)
  expect_true(all(model.list[["schmitt"]]$param.names %in% names(p)))
  expect_false(any(grepl("2pu", names(p))))

  vd_from_schmitt_params <- suppressWarnings(
    calc_vdist(parameters = p, species = "Human", suppress.messages = TRUE)
  )
  expect_false(is.na(vd_from_schmitt_params))
  expect_true(vd_from_schmitt_params > 0)

  # Should agree with the standard chem.cas-driven calculation (which derives
  # the same Schmitt parameters, PCs, and volumes internally):
  vd_from_chem_cas <- calc_vdist(chem.cas = "80-05-7", suppress.messages = TRUE)
  expect_equal(vd_from_schmitt_params, vd_from_chem_cas, tolerance = 1e-6)
})

test_that("calc_vdist derives volume of distribution from a parameterize_steadystate + parameterize_schmitt parameter table (no PCs/volumes yet)", {
  skip_on_cran()

  # Regression test reproducing the exact scenario that originally surfaced
  # this bug: a vignette-style Monte Carlo helper (httkexamples'
  # Vg_Wambaugh2019.Rmd hlfun_u()) builds up a combined parameter data.table
  # from parameterize_steadystate() (for Clint/BW/etc.) plus the non-pKa
  # fields of parameterize_schmitt() (for Pow/MA/Fprotein.plasma/etc.), then
  # calls calc_elimination_rate(parameters=..., model="3compartmentss")
  # before ever computing partition coefficients or tissue volumes from that
  # table. CAS 23593-75-1 (a chemical with low Funbound.plasma) is what
  # surfaced this in the vignette, but the bug applied to any chemical with
  # a full Schmitt parameter set and no PCs/volumes -- it is not specific to
  # low Funbound.plasma values.
  for (this.cas in c("23593-75-1", "80-05-7")) {
    params.steadystate <- parameterize_steadystate(
      chem.cas = this.cas,
      clint.pvalue.threshold = 1,
      minimum.Funbound.plasma = 0,
      suppress.messages = TRUE
    )
    params.schmitt <- parameterize_schmitt(
      chem.cas = this.cas,
      suppress.messages = TRUE
    )
    # As in hlfun_u(), drop the pKa_Donor/pKa_Accept fields from the Schmitt
    # parameters before merging (they're re-added separately as
    # comma-collapsed strings in the vignette; irrelevant to this bug, so
    # just merge the remaining non-overlapping fields here):
    params.schmitt.no.pka <- params.schmitt[
      regexpr("pKa", names(params.schmitt)) == -1
    ]
    combined.params <- c(
      params.steadystate,
      params.schmitt.no.pka[
        !names(params.schmitt.no.pka) %in% names(params.steadystate)
      ]
    )
    expect_true(all(
      model.list[["schmitt"]]$param.names[
        model.list[["schmitt"]]$param.names != "pKa_Donor" &
          model.list[["schmitt"]]$param.names != "pKa_Accept"
      ] %in%
        names(combined.params)
    ))
    expect_false(any(grepl("2pu", names(combined.params))))

    vd <- suppressWarnings(calc_vdist(
      parameters = combined.params,
      chem.cas = this.cas,
      species = "Human",
      suppress.messages = TRUE
    ))
    expect_false(is.na(vd), info = paste("CAS:", this.cas))
    expect_true(vd > 0, info = paste("CAS:", this.cas))
  }
})
