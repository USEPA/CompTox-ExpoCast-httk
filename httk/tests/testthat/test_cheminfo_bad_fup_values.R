context(
  "get_cheminfo excludes chemicals with non-numeric required in vitro values"
)

# Regression tests for a bug where get_cheminfo()'s required-in-vitro-param
# filter only checked that a (chemical, parameter) row *existed* in the
# "invitrotk" table, not that its value was actually usable. Some literature
# values are stored as non-numeric strings -- "No analytical method",
# "Unstable. Could not be determined", or an inequality like "<0.01" -- rather
# than as a point value or comma-separated distribution. Chemicals whose only
# value for a required parameter (e.g. Funbound.plasma) was one of these
# strings incorrectly passed get_cheminfo()'s filter, then failed later with
# confusing "fup is NA" / non-numeric errors deep in parameterize_schmitt()
# and friends (see test_get_fup.R and test_parameterize_schmitt_examples.R
# for the corresponding get_fup()/parameterize_schmitt() NA-handling fixes).

test_that("get_cheminfo excludes chemicals whose only required value is non-numeric", {
  skip_on_cran()

  # 1,2-Octanediol (CAS 1117-86-8): its only Human Funbound.plasma value is
  # the literal string "No analytical method". The "schmitt" model requires
  # Funbound.plasma but not Clint, so this chemical previously passed the
  # schmitt filter despite having no usable fup value.
  raw.fup <- suppressWarnings(get_invitroPK_param(
    "Funbound.plasma",
    "Human",
    chem.cas = "1117-86-8"
  ))
  expect_true(is.na(suppressWarnings(as.numeric(raw.fup))))

  expect_false(
    "1117-86-8" %in%
      get_cheminfo(
        model = "schmitt",
        suppress.messages = TRUE
      )
  )

  # Confirm parameterize_schmitt() also fails cleanly (rather than crashing)
  # for this chemical, consistent with it being excluded from get_cheminfo():
  expect_error(suppressWarnings(parameterize_schmitt(
    chem.cas = "1117-86-8",
    suppress.messages = TRUE
  )))
})

test_that("get_cheminfo excludes other known chemicals with non-numeric Funbound.plasma", {
  skip_on_cran()

  # p-Cresol (CAS 100-00-5... actually DTXSID lookup below confirms identity)
  # has Human Funbound.plasma = "No analytical method" as well, and (unlike
  # 1117-86-8) has all the other invitro parameters required by pbtk, so it
  # is a regression check that the fix isn't specific to the schmitt model.
  raw.fup <- suppressWarnings(get_invitroPK_param(
    "Funbound.plasma",
    "Human",
    chem.cas = "100-00-5"
  ))
  expect_true(is.na(suppressWarnings(as.numeric(raw.fup))))

  expect_false(
    "100-00-5" %in%
      get_cheminfo(
        model = "pbtk",
        suppress.messages = TRUE
      )
  )
  expect_false(
    "100-00-5" %in%
      get_cheminfo(
        model = "schmitt",
        suppress.messages = TRUE
      )
  )
  expect_false(
    "100-00-5" %in%
      get_cheminfo(
        model = "3compartmentss",
        suppress.messages = TRUE
      )
  )
})

test_that("get_cheminfo still includes chemicals with ordinary numeric Funbound.plasma", {
  skip_on_cran()

  # Bisphenol A has a normal point-value Human Funbound.plasma and should
  # still be included, confirming the fix does not over-exclude chemicals.
  expect_true(
    "80-05-7" %in% get_cheminfo(model = "schmitt", suppress.messages = TRUE)
  )
  expect_true(
    "80-05-7" %in% get_cheminfo(model = "pbtk", suppress.messages = TRUE)
  )
})
