context("rmed0non0u95 examples")

test_that("rmed0non0u95 runs on documentation examples", {
  skip_on_cran()

  Fup.95 <- 0.02
  N <- 1000

  set.seed(1235)
  Fup.vec <- rmed0non0u95(n = N, x.u95 = Fup.95)
  expect_no_error(quantile(Fup.vec, c(0.5, 0.975)))

  expect_no_error(
    quantile(rmed0non0u95(200, x.u95 = 0.05, x.min = 10^-4, x.LOD = 0.01), c(0.5, 0.975))
  )
  expect_no_error(
    quantile(rmed0non0u95(200, x.u95 = 0.005, x.min = 10^-4, x.LOD = 0.01), c(0.5, 0.975))
  )
})
