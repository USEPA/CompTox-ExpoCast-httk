context("get_chem_id chem_id argument")

# Regression tests for the chem_id argument to get_chem_id(), which looks up
# chemicals directly by their internal chem.physical_and_invitro.data$chemicals
# chem_id, rather than by chem.cas/chem.name/dtxsid/cichem. This must stay
# vectorized in a way that preserves duplicates and input order (a plain
# match()-based join collapses duplicate chem_ids, filling only the first
# occurrence and silently leaving repeats as NA).

test_that("get_chem_id(chem_id=...) returns matching internal chem_ids in input order", {
  skip_on_cran()

  result <- get_chem_id(chem_id = c(5, 3, 1), internal.chem.id = TRUE)
  expect_equal(result$chem_id, c(5L, 3L, 1L))
})

test_that("get_chem_id(chem_id=...) resolves duplicate chem_ids independently, preserving order", {
  skip_on_cran()

  result <- get_chem_id(chem_id = c(5, 5, 1), internal.chem.id = TRUE)
  expect_equal(result$chem_id, c(5L, 5L, 1L))
  expect_false(anyNA(result$chem_id))

  # Non-internal-id form should likewise resolve all three positions
  # (no NA from the duplicate), returning identifiers in input order.
  result2 <- get_chem_id(chem_id = c(5, 5, 1))
  expect_equal(nrow(result2), 3)
  expect_false(anyNA(result2$dtxsid))
  expect_equal(
    result2$dtxsid,
    c("DTXSID7020764", "DTXSID7020764", "DTXSID0037495")
  )
})

test_that("get_chem_id(chem_id=...) returns identifiers consistent with chem.cas/dtxsid lookup", {
  skip_on_cran()

  by.chem_id <- get_chem_id(chem_id = 1)
  by.dtxsid <- get_chem_id(dtxsid = "DTXSID0037495")

  expect_equal(by.chem_id$chem.cas, by.dtxsid$chem.cas)
  expect_equal(by.chem_id$dtxsid, by.dtxsid$dtxsid)
})

test_that("get_chem_id(chem_id=...) accepts a single scalar value", {
  skip_on_cran()

  result <- get_chem_id(chem_id = 1, internal.chem.id = TRUE)
  expect_equal(result$chem_id, 1L)
})

test_that("get_chem_id(chem_id=...) errors for an unmatched chem_id", {
  skip_on_cran()

  expect_error(get_chem_id(chem_id = 999999999))
})

test_that("get_chem_id(chem_id=...) takes precedence over other identifiers when both supplied", {
  skip_on_cran()

  # chem_id=1 is DTXSID0037495; supplying a conflicting dtxsid should be
  # ignored in favor of chem_id.
  result <- get_chem_id(chem_id = 1, dtxsid = "DTXSID7020764")
  expect_equal(result$dtxsid, "DTXSID0037495")
})
