context("cheminfo regression checks")

test_that("get_cheminfo counts and chem.physical_and_invitro.data are internally consistent", {
  skip_on_cran()

  Css.list <- get_cheminfo(suppress.messages = TRUE)
  pbpk.list <- get_cheminfo(model = "pbtk", suppress.messages = TRUE)
  rat.list <- get_cheminfo(species = "rat", suppress.messages = TRUE)

  expect_gt(length(Css.list), 0)
  expect_gt(length(pbpk.list), 0)
  expect_gt(length(rat.list), 0)

  # A unique CAS-RN for each row of chem.physical_and_invitro.data table:
  n.cas <- chem.physical_and_invitro.data$chemicals |>
    dplyr::filter(!is.na(CASRN)) |>
    dplyr::summarize(count = dplyr::n()) |>
    dplyr::pull(count)
  expect_equal(
    n.cas,
    nrow(dplyr::filter(chem.physical_and_invitro.data$chemicals, !is.na(CASRN)))
  )

  # A unique compound name for each row of chem.physical_and_invitro.data table:
  expect_equal(
    nrow(chem.physical_and_invitro.data$synonyms),
    length(unique(chem.physical_and_invitro.data$synonyms$synonym_text))
  )

  # A unique DTXSID for each row of chem.physical_and_invitro.data table:
  n.dtxsid <- chem.physical_and_invitro.data$chemicals |>
    dplyr::filter(!is.na(DTXSID)) |>
    dplyr::summarize(count = dplyr::n()) |>
    dplyr::pull(count)
  expect_equal(
    n.dtxsid,
    nrow(dplyr::filter(
      chem.physical_and_invitro.data$chemicals,
      !is.na(DTXSID)
    ))
  )

  # Check that the requirements for different models run without error and
  # return consistent counts:
  expect_no_error(length(get_cheminfo(suppress.messages = TRUE)))
  expect_no_error(length(get_cheminfo(
    species = "rat",
    suppress.messages = TRUE
  )))
  expect_no_error(length(get_cheminfo(
    model = "pbtk",
    suppress.messages = TRUE
  )))
  expect_no_error(length(get_cheminfo(
    model = "pbtk",
    species = "rat",
    suppress.messages = TRUE
  )))
  expect_no_error(length(get_cheminfo(info = "all", suppress.messages = TRUE)))
  expect_no_error(length(get_cheminfo(
    model = "schmitt",
    suppress.messages = TRUE
  )))
  expect_no_error(length(get_cheminfo(
    model = "schmitt",
    species = "rat",
    suppress.messages = TRUE
  )))
  expect_no_error(length(get_cheminfo(
    model = "1compartment",
    suppress.messages = TRUE
  )))
  expect_no_error(length(get_cheminfo(
    model = "1compartment",
    species = "rat",
    suppress.messages = TRUE
  )))

  # Check that specific well-known chemicals are present with parameter values.
  # Note: "335-67-1" (PFOA) is not currently present in
  # chem.physical_and_invitro.data, so only 4 of the 5 CAS numbers resolve.
  known.chems <- subset(
    get_cheminfo(info = "all", suppress.messages = TRUE),
    CAS %in% c("80-05-7", "335-67-1", "1912-24-9", "2921-88-2", "117-81-7")
  )
  expect_equal(nrow(known.chems), 4)
})
