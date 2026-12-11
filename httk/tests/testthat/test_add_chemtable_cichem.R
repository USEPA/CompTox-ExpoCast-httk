test_that("two consecutive add_chemtable calls correctly create and update a chemical", {
  skip_on_cran()
  # Scenario (clean NULL table, so no dependence on built-in data):
  #   Call 1 - add Bisphenol A with CAS and DTXSID; cichem absent.
  #   Call 2 - match same chemical by CAS and supply CICHEM.
  # All three identifiers must end up on the single correct row.

  library(httk)

  bpa_cas <- "80-05-7"
  bpa_dtx <- "DTXSID7020182"
  bpa_cichem <- "CICHEM0000001"

  # --- Call 1: create BPA with CAS + DTXSID, no cichem ---
  call1 <- data.frame(
    Compound = "Bisphenol A",
    CAS = bpa_cas,
    DTXSID = bpa_dtx,
    stringsAsFactors = FALSE
  )

  tbl1 <- add_chemtable(
    call1,
    current.table = NULL,
    data.list = list(Compound = "Compound", CAS = "CAS", DTXSID = "DTXSID"),
    reference = "TestRef2026",
    suppress.messages = TRUE
  )

  bpa1 <- tbl1$chemicals[
    !is.na(tbl1$chemicals$CASRN) & tbl1$chemicals$CASRN == bpa_cas,
  ]

  expect_equal(nrow(bpa1), 1L, info = "exactly one row for BPA after call 1")
  expect_equal(
    bpa1$CASRN,
    bpa_cas,
    info = "CASRN stored correctly after call 1"
  )
  expect_equal(
    bpa1$DTXSID,
    bpa_dtx,
    info = "DTXSID stored correctly after call 1"
  )
  expect_true(
    is.na(bpa1$cichem) || bpa1$cichem == "",
    info = "cichem should be absent after call 1"
  )

  # --- Call 2: update BPA (matched by CAS) with a CICHEM identifier ---
  call2 <- data.frame(
    CAS = bpa_cas,
    CICHEM = bpa_cichem,
    stringsAsFactors = FALSE
  )

  tbl2 <- add_chemtable(
    call2,
    current.table = tbl1,
    data.list = list(CAS = "CAS", CICHEM = "CICHEM"),
    reference = "TestRef2026",
    suppress.messages = TRUE
  )

  bpa2 <- tbl2$chemicals[
    !is.na(tbl2$chemicals$CASRN) & tbl2$chemicals$CASRN == bpa_cas,
  ]

  expect_equal(
    nrow(bpa2),
    1L,
    info = "still exactly one row for BPA after call 2"
  )
  expect_equal(bpa2$CASRN, bpa_cas, info = "CASRN preserved after call 2")
  expect_equal(bpa2$DTXSID, bpa_dtx, info = "DTXSID preserved after call 2")
  expect_equal(
    bpa2$cichem,
    bpa_cichem,
    info = "cichem added correctly in call 2"
  )
})

test_that("add_chemtable assigns cichem to the correct row when table has multiple chemicals", {
  skip_on_cran()
  # Reproduce the bug: a new.table whose first row(s) are NOT matched to existing
  # chemicals so new.table_working$row_idx != 1:nrow(new.table_working).
  #
  # Scenario:
  #   Step 1 - seed the table with two chemicals identified only by DTXSID.
  #   Step 2 - add a call that matches the SECOND existing chemical by DTXSID
  #             and also supplies a CICHEM value.
  #   The bug caused matched_idx (positional row index in new.table_working) to be
  #   used directly against cichem_vec (indexed by row_idx in new.table), so the
  #   wrong CICHEM value (or NA) was stored.

  library(httk)

  # --- Step 1: seed two chemicals by CAS + DTXSID ---
  seed <- data.frame(
    DTXSID = c("DTXSID1000001", "DTXSID1000002"),
    CAS = c("50-00-0", "75-07-0"), # formaldehyde, acetaldehyde
    MW = c(30, 44),
    stringsAsFactors = FALSE
  )

  tbl <- add_chemtable(
    seed,
    current.table = NULL,
    data.list = list(CAS = "CAS", DTXSID = "DTXSID", MW = "MW"),
    reference = "seed",
    suppress.messages = TRUE
  )

  expect_equal(nrow(tbl$chemicals), 2L)

  # --- Step 2: update the SECOND chemical (DTXSID1000002) with a CICHEM id ---
  # The input table has two rows but only the second row matches an existing chemical;
  # the first row is new. This means new.table_working will have row_idx values
  # that do NOT start at 1 for the matched row, exposing the off-by-index bug.
  update_tbl <- data.frame(
    DTXSID = c("DTXSID1000099", "DTXSID1000002"), # row 1 is new, row 2 is existing
    CAS = c("64-17-5", "75-07-0"), # ethanol (new), acetaldehyde (existing)
    CICHEM = c("CICHEM00099", "CICHEM00002"),
    stringsAsFactors = FALSE
  )

  tbl2 <- add_chemtable(
    update_tbl,
    current.table = tbl,
    data.list = list(CAS = "CAS", DTXSID = "DTXSID", CICHEM = "CICHEM"),
    reference = "update",
    suppress.messages = TRUE
  )

  chem2_row <- tbl2$chemicals[
    !is.na(tbl2$chemicals$DTXSID) & tbl2$chemicals$DTXSID == "DTXSID1000002",
  ]
  chem_new_row <- tbl2$chemicals[
    !is.na(tbl2$chemicals$DTXSID) & tbl2$chemicals$DTXSID == "DTXSID1000099",
  ]

  # The existing chemical (row 2 of input) should have received CICHEM00002,
  # NOT CICHEM00099 (which would happen under the bug).
  expect_equal(
    chem2_row$cichem,
    "CICHEM00002",
    info = "cichem for DTXSID1000002 should be CICHEM00002, not the value from a different input row"
  )

  # The new chemical should have received CICHEM00099.
  expect_equal(
    chem_new_row$cichem,
    "CICHEM00099",
    info = "cichem for new chemical DTXSID1000099 should be CICHEM00099"
  )
})

test_that("add_chemtable does not error when multiple input rows patch the same chem_id", {
  skip_on_cran()
  # dplyr::rows_patch() requires the patch table (y) to have unique keys.
  # If several input rows reference the SAME existing chemical (same chem_id)
  # while supplying new DTXSID/CAS/CICHEM values, updates_needed can contain
  # duplicate chem_id entries for a given identifier column, which previously
  # caused: Error in `dplyr::rows_patch()`: `y` key values must be unique.
  # This test reproduces that scenario for DTXSID, CASRN, and CICHEM at once.

  library(httk)

  # --- Seed a single chemical, identified only by CAS, with no DTXSID/cichem ---
  seed <- data.frame(
    CAS = "50-00-0", # formaldehyde
    MW = 30,
    stringsAsFactors = FALSE
  )

  tbl <- add_chemtable(
    seed,
    current.table = NULL,
    data.list = list(CAS = "CAS", MW = "MW"),
    reference = "seed",
    suppress.messages = TRUE
  )

  expect_equal(nrow(tbl$chemicals), 1L)

  # --- Multiple input rows all matching the SAME chemical (same CAS/chem_id),
  # each supplying different DTXSID/CICHEM values. This produces duplicate
  # chem_id keys in updates_needed for the DTXSID and CICHEM patch tables. ---
  dup_update <- data.frame(
    CAS = c("50-00-0", "50-00-0", "50-00-0"),
    DTXSID = c("DTXSID1000001", "DTXSID1000002", NA),
    CICHEM = c("CICHEM00001", "CICHEM00002", "CICHEM00003"),
    stringsAsFactors = FALSE
  )

  # Should not raise "y key values must be unique" from dplyr::rows_patch().
  expect_no_error(
    tbl2 <- add_chemtable(
      dup_update,
      current.table = tbl,
      data.list = list(CAS = "CAS", DTXSID = "DTXSID", CICHEM = "CICHEM"),
      reference = "update",
      suppress.messages = TRUE
    )
  )

  chem_row <- tbl2$chemicals[
    !is.na(tbl2$chemicals$CASRN) & tbl2$chemicals$CASRN == "50-00-0",
  ]

  # Still exactly one chemical row -- duplicates should not create extra rows.
  expect_equal(
    nrow(chem_row),
    1L,
    info = "duplicate input rows for the same chemical should not create extra rows"
  )

  # DTXSID and cichem should each be populated from one of the candidate
  # values (first-match semantics), not left NA and not erroring.
  expect_true(
    chem_row$DTXSID %in% c("DTXSID1000001", "DTXSID1000002"),
    info = "DTXSID should be set to one of the candidate values"
  )
  expect_true(
    chem_row$cichem %in% c("CICHEM00001", "CICHEM00002", "CICHEM00003"),
    info = "cichem should be set to one of the candidate values"
  )
  expect_equal(
    chem_row$CASRN,
    "50-00-0",
    info = "CASRN should remain unchanged"
  )
})

test_that("add_chemtable nulls out a DTXSID shared by two new, distinct chemicals", {
  skip_on_cran()
  # Reproduces the reported bug: new.table had two rows with different CAS
  # and cichem but the SAME DTXSID. Both rows are genuinely different
  # chemicals (different CASRN), so they must become two distinct chem_ids.
  # Since DTXSID is supposed to be a unique identifier, the shared value
  # must NOT be copied onto both rows -- it should be set to NA for both,
  # with a warning, rather than creating a duplicate DTXSID.

  library(httk)

  new.table <- data.frame(
    CASRN = c("63082-99-5", "68127-35-5"),
    DTXSID = c("DTXSID60904414", "DTXSID60904414"),
    Compound = c("Chem A", "Chem B"),
    stringsAsFactors = FALSE
  )

  expect_warning(
    tbl <- add_chemtable(
      new.table,
      current.table = NULL,
      data.list = list(Compound = "Compound", CAS = "CASRN", DTXSID = "DTXSID"),
      reference = "TestDup",
      suppress.messages = TRUE
    ),
    regexp = "DTXSID.*more than one distinct"
  )

  # Two distinct chemicals should have been created (different CASRN).
  expect_equal(
    nrow(tbl$chemicals),
    2L,
    info = "two distinct chemicals should be created for different CAS numbers"
  )

  chem_a <- tbl$chemicals[
    !is.na(tbl$chemicals$CASRN) & tbl$chemicals$CASRN == "63082-99-5",
  ]
  chem_b <- tbl$chemicals[
    !is.na(tbl$chemicals$CASRN) & tbl$chemicals$CASRN == "68127-35-5",
  ]

  expect_equal(
    nrow(chem_a),
    1L,
    info = "chemical with CAS 63082-99-5 should exist"
  )
  expect_equal(
    nrow(chem_b),
    1L,
    info = "chemical with CAS 68127-35-5 should exist"
  )

  # The shared DTXSID must NOT be assigned to either chemical.
  expect_true(
    is.na(chem_a$DTXSID),
    info = "DTXSID shared across distinct chemicals should be NA, not duplicated"
  )
  expect_true(
    is.na(chem_b$DTXSID),
    info = "DTXSID shared across distinct chemicals should be NA, not duplicated"
  )

  # No DTXSID value should appear more than once in the chemicals table.
  non_na_dtxsid <- tbl$chemicals$DTXSID[!is.na(tbl$chemicals$DTXSID)]
  expect_equal(
    sum(duplicated(non_na_dtxsid)),
    0L,
    info = "no non-NA DTXSID should be duplicated across chemicals"
  )
})

test_that("add_chemtable does not patch a DTXSID onto two different existing chemicals", {
  skip_on_cran()
  # Similar scenario, but the duplicate identifier arises when UPDATING
  # two already-existing chemicals (matched by CAS) with the same new
  # DTXSID value, rather than when creating new chemicals.

  library(httk)

  seed <- data.frame(
    CASRN = c("50-00-0", "75-07-0"), # formaldehyde, acetaldehyde
    stringsAsFactors = FALSE
  )

  tbl <- add_chemtable(
    seed,
    current.table = NULL,
    data.list = list(CAS = "CASRN"),
    reference = "seed",
    suppress.messages = TRUE
  )

  expect_equal(nrow(tbl$chemicals), 2L)

  update <- data.frame(
    CASRN = c("50-00-0", "75-07-0"),
    DTXSID = c("DTXSID_SHARED", "DTXSID_SHARED"),
    stringsAsFactors = FALSE
  )

  expect_warning(
    tbl2 <- add_chemtable(
      update,
      current.table = tbl,
      data.list = list(CAS = "CASRN", DTXSID = "DTXSID"),
      reference = "update",
      suppress.messages = TRUE
    ),
    regexp = "DTXSID.*more than one distinct"
  )

  # Still exactly two chemicals -- no new rows created.
  expect_equal(
    nrow(tbl2$chemicals),
    2L,
    info = "no new chemical rows should be created by the update"
  )

  chem_form <- tbl2$chemicals[
    !is.na(tbl2$chemicals$CASRN) & tbl2$chemicals$CASRN == "50-00-0",
  ]
  chem_acet <- tbl2$chemicals[
    !is.na(tbl2$chemicals$CASRN) & tbl2$chemicals$CASRN == "75-07-0",
  ]

  expect_true(
    is.na(chem_form$DTXSID),
    info = "DTXSID should not be patched onto formaldehyde when shared with another chemical"
  )
  expect_true(
    is.na(chem_acet$DTXSID),
    info = "DTXSID should not be patched onto acetaldehyde when shared with another chemical"
  )
})
