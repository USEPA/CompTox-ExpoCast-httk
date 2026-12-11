# Regression tests for get_cheminfo() with model/species combinations that
# yield zero eligible chemicals.
#
# get_cheminfo() applies several filtering steps (e.g. fup.ci.cutoff,
# exclude.fup.zero, and logP/logMA -> Pow/MA transformations) that operate on
# intermediate data frames/list-columns. A couple of these steps previously
# used sapply(), which returns list() (instead of a zero-length atomic
# vector) when applied to zero rows. That list() result then broke
# downstream dplyr::filter()/dplyr::mutate() calls with errors such as:
#   "`..1` must be a logical vector, not an empty list"
#   "'list' object cannot be coerced to type 'double'"
# whenever the model/species combination had no chemicals left after
# upstream filtering (e.g. species without any measured data for a given
# model). These tests guard against that regression.

test_that("get_cheminfo does not error for model/species combinations with zero eligible chemicals", {
  skip_on_cran()
  # None of these species have data supporting these models, so each call
  # should filter down to zero chemicals rather than erroring. default.to.human
  # must be FALSE here -- otherwise get_cheminfo() backfills missing
  # species-specific data with human values, which would make these
  # combinations no longer have zero eligible chemicals.
  zero_result_combos <- list(
    list(model = "pbtk", species = "rabbit"),
    list(model = "pbtk", species = "dog"),
    list(model = "pbtk", species = "monkey"),
    list(model = "1compartment", species = "dog"),
    list(model = "3compartment", species = "monkey"),
    list(model = "schmitt", species = "dog")
  )

  for (combo in zero_result_combos) {
    result <- expect_no_error(
      suppressWarnings(suppressMessages(
        get_cheminfo(
          model = combo$model,
          species = combo$species,
          default.to.human = FALSE,
          suppress.messages = TRUE
        )
      ))
    )
    expect_length(result, 0)
  }
})

test_that("get_cheminfo with info='all' does not error for a zero-eligible-chemical combination", {
  skip_on_cran()
  # info="all" exercises the logP/logMA -> Pow/MA transformation path in
  # addition to the fup-based filters, on an empty intermediate data frame.
  # default.to.human = FALSE keeps this a genuine zero-eligible-chemical case
  # (see note above).
  result <- expect_no_error(
    suppressWarnings(suppressMessages(
      get_cheminfo(
        model = "pbtk",
        species = "dog",
        info = "all",
        default.to.human = FALSE,
        suppress.messages = TRUE
      )
    ))
  )
  expect_equal(nrow(result), 0)
})
