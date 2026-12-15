# Tests based on examples from add_chemtable documentation
# These ensure that the documented workflows continue to work correctly.
# NOTE: Uses valid CAS numbers that pass checksum validation

test_that("add_chemtable basic example with 'Tester' chemical works", {
  skip_on_cran()
  library(httk)
  reset_httk()

  fake <- data.frame(
    Compound = "Tester",
    CASRN = "222-11-7",
    DTXSID = "DTXSID111222",
    MW = 200,
    logP = 3.5,
    pKa_Donor = " ",
    pKa_Accept = " ",
    Fup = 0.1,
    Clint = 0.1,
    Clint.pValue = 0.001,
    stringsAsFactors = FALSE
  )

  tbl <- add_chemtable(
    fake,
    current.table = NULL,
    data.list = list(
      Compound = "Compound",
      CAS = "CASRN",
      DTXSID = "DTXSID",
      MW = "MW",
      logP = "logP",
      pKa_Donor = "pKa_Donor",
      pKa_Accept = "pKa_Accept",
      Funbound.plasma = "Fup",
      Clint = "Clint",
      Clint.pValue = "Clint.pValue"
    ),
    species = "Human",
    reference = "Fake",
    suppress.messages = TRUE
  )

  tester <- tbl$chemicals[
    !is.na(tbl$chemicals$CASRN) & tbl$chemicals$CASRN == "222-11-7",
  ]
  expect_equal(nrow(tester), 1L, info = "Tester chemical should be added")
  expect_equal(tester$DTXSID, "DTXSID111222", info = "DTXSID should match")

  mw_prop <- tbl$chemprop[
    tbl$chemprop$chem_id_fk == tester$chem_id & tbl$chemprop$property == "MW",
  ]
  expect_equal(nrow(mw_prop), 1L, info = "MW property should be added")
  expect_equal(mw_prop$value, "200", info = "MW value should be 200")

  pka_donor <- tbl$chemprop[
    tbl$chemprop$chem_id_fk == tester$chem_id &
      tbl$chemprop$property == "pKa_Donor",
  ]
  expect_equal(
    nrow(pka_donor),
    1L,
    info = "pKa_Donor with space should be stored"
  )
  expect_equal(pka_donor$value, " ", info = "pKa_Donor value should be space")

  clint_data <- tbl$invitrotk[
    tbl$invitrotk$chem_id_fk == tester$chem_id &
      tbl$invitrotk$parameter == "Clint",
  ]
  expect_equal(nrow(clint_data), 1L, info = "Clint should be added")
  expect_equal(clint_data$value, "0.1", info = "Clint value should match")

  reset_httk()
})

test_that("add_chemtable batch example with chemicals A, B, C works", {
  skip_on_cran()
  library(httk)
  reset_httk()

  # Using valid CAS numbers that pass checksum validation
  # formaldehyde (50-00-0), acetaldehyde (75-07-0), ethanol (64-17-5)
  my.new.data <- data.frame(
    Name = c("A", "B", "C"),
    CASRN = c("50-00-0", "75-07-0", "64-17-5"),
    DTXSID = c("DTXSID1", "DTXSID2", "DTXSID3"),
    MW = c(200, 200, 200),
    LogP = c(2, 3, 4),
    pKa_Donor = c(" ", 2, " "),
    pKa_Accept = c(" ", " ", " "),
    Fup = c(0.01, 0.02, 0.3),
    CLint = c(0, 10, 100),
    stringsAsFactors = FALSE
  )

  tbl <- add_chemtable(
    my.new.data,
    current.table = NULL,
    data.list = list(
      Compound = "Name",
      CAS = "CASRN",
      DTXSID = "DTXSID",
      MW = "MW",
      logP = "LogP",
      pKa_Donor = "pKa_Donor",
      pKa_Accept = "pKa_Accept",
      Funbound.plasma = "Fup",
      Clint = "CLint"
    ),
    species = "Human",
    reference = "MyPaper 2015",
    suppress.messages = TRUE
  )

  # Verify all three chemicals were added
  expect_equal(
    nrow(tbl$chemicals),
    3L,
    info = "All three chemicals should be added"
  )

  # Verify each chemical by CAS
  for (cas_val in c("50-00-0", "75-07-0", "64-17-5")) {
    chem_row <- tbl$chemicals[
      !is.na(tbl$chemicals$CASRN) & tbl$chemicals$CASRN == cas_val,
    ]
    expect_equal(
      nrow(chem_row),
      1L,
      info = paste("Chemical with CAS", cas_val, "should exist")
    )
  }

  # Verify synonyms were added
  expect_true(
    any(tbl$synonyms$synonym_text == tolower("a")),
    info = "Compound A should be in synonyms"
  )
  expect_true(
    any(tbl$synonyms$synonym_text == tolower("b")),
    info = "Compound B should be in synonyms"
  )
  expect_true(
    any(tbl$synonyms$synonym_text == tolower("c")),
    info = "Compound C should be in synonyms"
  )

  reset_httk()
})

test_that("add_chemtable pKa_Donor update with overwrite=TRUE works", {
  skip_on_cran()
  library(httk)
  reset_httk()

  # Add with spaces for pKa_Donor using valid CAS numbers
  my.new.data <- data.frame(
    Name = c("A", "B", "C"),
    CASRN = c("50-00-0", "75-07-0", "64-17-5"),
    DTXSID = c("DTXSID1", "DTXSID2", "DTXSID3"),
    MW = c(200, 200, 200),
    LogP = c(2, 3, 4),
    pKa_Donor = c(" ", 2, " "),
    pKa_Accept = c(" ", " ", " "),
    Fup = c(0.01, 0.02, 0.3),
    CLint = c(0, 10, 100),
    stringsAsFactors = FALSE
  )

  tbl1 <- add_chemtable(
    my.new.data,
    current.table = NULL,
    data.list = list(
      Compound = "Name",
      CAS = "CASRN",
      DTXSID = "DTXSID",
      MW = "MW",
      logP = "LogP",
      pKa_Donor = "pKa_Donor",
      pKa_Accept = "pKa_Accept",
      Funbound.plasma = "Fup",
      Clint = "CLint"
    ),
    species = "Human",
    reference = "MyPaper 2015",
    suppress.messages = TRUE
  )

  # Update with pKa_Donor for C (with overwrite=TRUE)
  my.new.data$pka.a <- NA
  my.new.data[my.new.data$Name == "C", "pka.a"] <- "5"

  tbl2 <- add_chemtable(
    my.new.data,
    current.table = tbl1,
    data.list = list(
      Compound = "Name",
      CAS = "CASRN",
      DTXSID = "DTXSID",
      pKa_Donor = "pka.a"
    ),
    species = "Human",
    reference = "MyPaper 2015",
    overwrite = TRUE,
    suppress.messages = TRUE
  )

  # Verify pKa_Donor was updated for C
  chem_c <- tbl2$chemicals[
    !is.na(tbl2$chemicals$CASRN) & tbl2$chemicals$CASRN == "64-17-5",
  ]
  pka_c <- tbl2$chemprop[
    tbl2$chemprop$chem_id_fk == chem_c$chem_id &
      tbl2$chemprop$property == "pKa_Donor",
  ]
  expect_equal(nrow(pka_c), 1L, info = "pKa_Donor for C should exist")
  expect_equal(
    pka_c$value,
    "5",
    info = "pKa_Donor value should be 5 (after overwrite)"
  )

  reset_httk()
})

test_that("add_chemtable pKa_Accept with multiple values example works", {
  skip_on_cran()
  library(httk)
  reset_httk()

  # Add initial batch with valid CAS numbers
  my.new.data <- data.frame(
    Name = c("A", "B", "C"),
    CASRN = c("50-00-0", "75-07-0", "64-17-5"),
    DTXSID = c("DTXSID1", "DTXSID2", "DTXSID3"),
    MW = c(200, 200, 200),
    LogP = c(2, 3, 4),
    pKa_Donor = c(" ", 2, " "),
    pKa_Accept = c(" ", " ", " "),
    Fup = c(0.01, 0.02, 0.3),
    CLint = c(0, 10, 100),
    stringsAsFactors = FALSE
  )

  tbl1 <- add_chemtable(
    my.new.data,
    current.table = NULL,
    data.list = list(
      Compound = "Name",
      CAS = "CASRN",
      DTXSID = "DTXSID",
      MW = "MW",
      logP = "LogP",
      pKa_Donor = "pKa_Donor",
      pKa_Accept = "pKa_Accept",
      Funbound.plasma = "Fup",
      Clint = "CLint"
    ),
    species = "Human",
    reference = "MyPaper 2015",
    suppress.messages = TRUE
  )

  # Update with pKa_Accept for B (with overwrite=TRUE)
  my.new.data$pka.b <- NA
  my.new.data[my.new.data$Name == "B", "pka.b"] <- "7;8"

  tbl2 <- add_chemtable(
    my.new.data,
    current.table = tbl1,
    data.list = list(
      Compound = "Name",
      CAS = "CASRN",
      DTXSID = "DTXSID",
      pKa_Accept = "pka.b"
    ),
    species = "Human",
    reference = "MyPaper 2015",
    overwrite = TRUE,
    suppress.messages = TRUE
  )

  # Verify pKa_Accept was updated for B
  chem_b <- tbl2$chemicals[
    !is.na(tbl2$chemicals$CASRN) & tbl2$chemicals$CASRN == "75-07-0",
  ]
  pka_b <- tbl2$chemprop[
    tbl2$chemprop$chem_id_fk == chem_b$chem_id &
      tbl2$chemprop$property == "pKa_Accept",
  ]
  expect_equal(nrow(pka_b), 1L, info = "pKa_Accept for B should exist")
  expect_equal(
    pka_b$value,
    "7;8",
    info = "pKa_Accept value should be '7;8' (after overwrite)"
  )

  reset_httk()
})

test_that("add_chemtable pKa space values are NOT overwritten without overwrite=TRUE", {
  skip_on_cran()
  library(httk)
  reset_httk()

  # Use valid CAS number: formaldehyde
  call1 <- data.frame(
    CAS = "50-00-0",
    pKa_Donor = " ",
    stringsAsFactors = FALSE
  )

  tbl1 <- add_chemtable(
    call1,
    current.table = NULL,
    data.list = list(CAS = "CAS", pKa_Donor = "pKa_Donor"),
    reference = "Ref1",
    suppress.messages = TRUE
  )

  chem <- tbl1$chemicals[
    !is.na(tbl1$chemicals$CASRN) & tbl1$chemicals$CASRN == "50-00-0",
  ]
  pka1 <- tbl1$chemprop[
    tbl1$chemprop$chem_id_fk == chem$chem_id &
      tbl1$chemprop$property == "pKa_Donor",
  ]
  expect_equal(nrow(pka1), 1L, info = "Initial pKa_Donor should exist")
  expect_equal(
    pka1$value,
    " ",
    info = "Initial pKa_Donor value should be space"
  )

  # Try to update without overwrite=TRUE
  call2 <- data.frame(
    CAS = "50-00-0",
    pKa_Donor = "5",
    stringsAsFactors = FALSE
  )

  tbl2 <- add_chemtable(
    call2,
    current.table = tbl1,
    data.list = list(CAS = "CAS", pKa_Donor = "pKa_Donor"),
    reference = "Ref2",
    overwrite = FALSE, # Should NOT overwrite
    suppress.messages = TRUE
  )

  pka2 <- tbl2$chemprop[
    tbl2$chemprop$chem_id_fk == chem$chem_id &
      tbl2$chemprop$property == "pKa_Donor",
  ]
  expect_equal(nrow(pka2), 1L, info = "Should have exactly one pKa_Donor")
  expect_equal(
    pka2$value,
    " ",
    info = "pKa_Donor should remain space (not overwritten)"
  )

  reset_httk()
})
