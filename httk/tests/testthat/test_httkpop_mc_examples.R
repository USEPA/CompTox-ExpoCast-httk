context("httkpop_mc examples")

test_that("httkpop_mc runs on documentation examples", {
  skip_on_cran()

  set.seed(42)
  indiv_examp <- httkpop_generate(method = "d", nsamp = 10)

  expect_no_error(
    httkpop_mc(httkpop.dt = indiv_examp,
               samples = 10,
               model = "1compartment")
  )
})
