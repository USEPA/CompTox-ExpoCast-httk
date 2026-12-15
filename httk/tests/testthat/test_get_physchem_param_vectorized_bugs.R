# Regression tests for two bugs found and fixed in get_physchem_param()'s
# vectorized (length > 1 chemical identifier input) code path:
#
# 1. The result vector for single-parameter requests was hardcoded as
#    NA_real_ regardless of whether the requested parameter was numeric or
#    character. This silently coerced non-numeric parameters (pKa_Donor,
#    pKa_Accept, Chemical.Class) to NA whenever more than one chemical was
#    requested at once (the scalar/length-1 path was unaffected).
#
# 2. get_physchem_param() always passed non-NULL (NA_character_-padded)
#    chem.cas/chem.name/dtxsid/cichem vectors into get_chem_id(), which
#    tripped get_chem_id()'s "all three identifiers simultaneously supplied"
#    fast path (intended for scalar, pre-validated input). For vectorized
#    calls, this fast path does not perform a real per-chemical lookup, so
#    *all* parameters -- numeric and non-numeric alike -- silently came back
#    as NA for every requested chemical once more than one identifier
#    argument was non-NULL internally. This was also triggered by a single
#    chem.cas vector alone, since get_physchem_param() internally also
#    builds NA-padded chem.name/dtxsid/cichem vectors before calling
#    get_chem_id().
#
# NOTE: These tests deliberately check for the right *number* of
# usable/non-NA values and the right *type*, not specific physchem values
# (e.g. exact MW or logP numbers). Values like logP, MW, and pKa are
# frequently updated between httk versions as the underlying QSAR/data
# sources change, so pinning exact values here would make these tests
# brittle for reasons unrelated to the bugs being guarded against.

test_that("vectorized non-numeric parameter requests are not coerced to NA", {
  skip_on_cran()

  # Bisphenol A (CAS 80-05-7) and Abamectin (CAS 71751-41-2), requested
  # together so the vectorized (length > 1) code path is exercised. Both are
  # known to have non-missing pKa_Donor values.
  pka_donor <- get_physchem_param(
    param = "pKa_Donor",
    chem.cas = c("80-05-7", "71751-41-2")
  )
  expect_type(pka_donor, "character")
  expect_length(pka_donor, 2)
  expect_false(anyNA(pka_donor))
})

test_that("vectorized numeric parameter requests correctly match each chemical", {
  skip_on_cran()

  # A regression test guarding against get_chem_id() silently failing to
  # match any chemical when called from get_physchem_param()'s vectorized
  # path (which would previously return all-NA for every chemical):
  mw <- get_physchem_param(param = "MW", chem.cas = c("80-05-7", "81-81-2"))
  expect_type(mw, "double")
  expect_length(mw, 2)
  expect_false(anyNA(mw))
  expect_true(all(mw > 0))

  logp <- get_physchem_param(
    param = "logP",
    chem.cas = c("80-05-7", "81-81-2")
  )
  expect_type(logp, "double")
  expect_length(logp, 2)
  expect_false(anyNA(logp))
})

test_that("vectorized multi-parameter (data.frame) requests are not all NA", {
  skip_on_cran()

  result <- get_physchem_param(
    param = c("logP", "MW"),
    chem.cas = c("80-05-7", "81-81-2")
  )
  expect_equal(nrow(result), 2)
  expect_false(anyNA(result$logP))
  expect_false(anyNA(result$MW))
  expect_true(all(result$MW > 0))
})

test_that("scalar (length-1) get_physchem_param requests are unaffected", {
  skip_on_cran()

  # The scalar path was not affected by either bug; locking in type/non-NA
  # behavior (not specific values) guards against a future fix accidentally
  # regressing the scalar path.
  logp <- get_physchem_param(param = "logP", chem.cas = "80-05-7")
  expect_type(logp, "double")
  expect_false(is.na(logp))

  pka_donor <- get_physchem_param(chem.cas = "80-05-7", "pKa_Donor")
  expect_type(pka_donor, "character")
  expect_false(is.na(pka_donor))
})
