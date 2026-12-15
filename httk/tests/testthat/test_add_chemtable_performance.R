context("add_chemtable performance")

# Performance benchmark for add_chemtable optimizations:
# 1. Using semi_join/anti_join instead of nested left_joins
# 2. Using dplyr::rows_patch instead of per-row if_else mutations
#
# This test does not assert on timing (benchmarks are environment-dependent);
# it simply confirms that add_chemtable runs without error on a large batch
# of chemicals, serving as a smoke test for the optimizations.

test_that("add_chemtable handles a large batch of chemicals without error", {
  skip_on_cran()
  skip_if_not_installed("bench")

  create_large_test_data <- function(n = 500) {
    known_chemicals <- list(
      c("50-00-0", "DTXSID1000001"), # formaldehyde
      c("75-07-0", "DTXSID1000002"), # acetaldehyde
      c("64-17-5", "DTXSID1000003"), # ethanol
      c("71-43-2", "DTXSID1000004"), # benzene
      c("67-56-1", "DTXSID1000005") # methanol
    )

    chem_cols <- list(
      Name = paste0("Chem_", seq_len(n)),
      CASRN = rep(sapply(known_chemicals, `[`, 1), length.out = n),
      DTXSID = rep(sapply(known_chemicals, `[`, 2), length.out = n),
      MW = sample(100:500, n, replace = TRUE),
      logP = rnorm(n, mean = 2, sd = 2),
      Fup = runif(n, 0, 1)
    )

    as.data.frame(chem_cols, stringsAsFactors = FALSE)
  }

  data_large <- create_large_test_data(500)

  bench_result <- suppressWarnings(bench::mark(
    add_chemtable_500 = {
      add_chemtable(
        data_large,
        current.table = NULL,
        data.list = list(
          Compound = "Name",
          CAS = "CASRN",
          DTXSID = "DTXSID",
          MW = "MW",
          logP = "logP",
          Funbound.plasma = "Fup"
        ),
        species = "Human",
        reference = "LargeTest",
        suppress.messages = TRUE
      )
    },
    iterations = 3
  ))

  expect_s3_class(bench_result, "bench_mark")
  expect_equal(nrow(bench_result), 1)
})
