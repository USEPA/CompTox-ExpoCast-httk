context("is.httk / in.list examples")

test_that("is.httk and in.list helpers run on documentation examples", {
  skip_on_cran()

  httk.table <- get_cheminfo(info = c("CAS", "Compound"), suppress.messages = TRUE)
  httk.table[, "Rat"] <- ""
  httk.table[, "NHANES"] <- ""
  httk.table[, "Tox21"] <- ""
  httk.table[, "ToxCast"] <- ""
  httk.table[, "ExpoCast"] <- ""
  httk.table[, "PBTK"] <- ""

  # To keep the test fast, only loop over the first five chemicals.
  for (this.cas in httk.table$CAS[1:5]) {
    this.index <- httk.table$CAS == this.cas
    if (is.nhanes(chem.cas = this.cas)) httk.table[this.index, "NHANES"] <- "Y"
    if (is.tox21(chem.cas = this.cas)) httk.table[this.index, "Tox21"] <- "Y"
    if (is.toxcast(chem.cas = this.cas)) httk.table[this.index, "ToxCast"] <- "Y"
    if (is.seem(chem.cas = this.cas)) httk.table[this.index, "ExpoCast"] <- "Y"
    if (is.httk(chem.cas = this.cas, model = "PBTK")) httk.table[this.index, "PBTK"] <- "Y"
    if (is.httk(chem.cas = this.cas, species = "rat")) httk.table[this.index, "Rat"] <- "Y"
  }

  expect_true(nrow(httk.table) >= 5)
})
