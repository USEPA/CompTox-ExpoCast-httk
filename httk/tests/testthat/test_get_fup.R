context("get_fup")

test_that("get_fup returns a point value for an ordinary single-value Funbound.plasma", {
  skip_on_cran()

  # 6-Desisopropylatrazine (DTXSID0037495) has a plain point-value Human
  # Funbound.plasma measurement (no commas).
  raw.fup <- get_invitroPK_param(
    "Funbound.plasma",
    "Human",
    dtxsid = "DTXSID0037495"
  )
  expect_false(grepl(",", raw.fup))

  result <- get_fup(
    dtxsid = "DTXSID0037495",
    species = "Human",
    suppress.messages = TRUE
  )
  expect_equal(result$Funbound.plasma.point, as.numeric(raw.fup))
  expect_true(is.na(result$Funbound.plasma.dist))
})

test_that("get_fup splits a distribution-valued Funbound.plasma into point + dist", {
  skip_on_cran()

  # Phenacetin (DTXSID7020764) has Human Funbound.plasma reported as a
  # median,lower,upper distribution ("0.0833,0.0514,0.313").
  raw.fup <- get_invitroPK_param(
    "Funbound.plasma",
    "Human",
    dtxsid = "DTXSID7020764"
  )
  expect_true(grepl(",", raw.fup))

  result <- suppressWarnings(get_fup(
    dtxsid = "DTXSID7020764",
    species = "Human",
    suppress.messages = TRUE
  ))
  expect_equal(
    result$Funbound.plasma.point,
    as.numeric(strsplit(raw.fup, ",")[[1]][1])
  )
  expect_equal(result$Funbound.plasma.dist, raw.fup)
})

test_that("get_fup reports Funbound.plasma = 0 for a below-limit-of-detection chemical", {
  skip_on_cran()

  # Anilazine (DTXSID9020089) has a Human Funbound.plasma value of exactly
  # "0", indicating a non-detect. get_fup() itself returns 0 (not the
  # fup.lod.default substitute of 0.005) -- the 0 -> 0.005 substitution
  # happens downstream, in the parameterize_* functions that call get_fup().
  raw.fup <- get_invitroPK_param(
    "Funbound.plasma",
    "Human",
    dtxsid = "DTXSID9020089"
  )
  expect_equal(raw.fup, 0)

  result <- suppressWarnings(get_fup(
    dtxsid = "DTXSID9020089",
    species = "Human",
    suppress.messages = TRUE
  ))
  expect_equal(result$Funbound.plasma.point, 0)
  expect_true(is.na(result$Funbound.plasma.dist))

  # Downstream, parameterize_steadystate() substitutes the documented default
  # of 0.005 for a zero fup (regression guard for that substitution too).
  # Disable the lipid-binding adjustment (adjusted.Funbound.plasma) so the
  # substituted value is visible unmodified, and physchem.exclude so the
  # domain check (unrelated to fup) doesn't block parameterization.
  params <- suppressWarnings(parameterize_steadystate(
    dtxsid = "DTXSID9020089",
    adjusted.Funbound.plasma = FALSE,
    physchem.exclude = FALSE,
    suppress.messages = TRUE
  ))
  expect_equal(params$Funbound.plasma, 0.005)
})

test_that("get_fup retrieves equivalent results by chem.cas, chem.name, or dtxsid", {
  skip_on_cran()

  by.dtxsid <- get_fup(dtxsid = "DTXSID0037495", suppress.messages = TRUE)
  by.cas <- get_fup(chem.cas = "1007-28-9", suppress.messages = TRUE)
  by.name <- get_fup(
    chem.name = "6-Desisopropylatrazine",
    suppress.messages = TRUE
  )

  expect_equal(by.dtxsid$Funbound.plasma.point, by.cas$Funbound.plasma.point)
  expect_equal(by.dtxsid$Funbound.plasma.point, by.name$Funbound.plasma.point)
})

test_that("get_fup requires at least one chemical identifier", {
  skip_on_cran()

  expect_error(get_fup())
})
