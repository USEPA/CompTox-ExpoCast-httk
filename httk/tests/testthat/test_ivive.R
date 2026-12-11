# Converted from tests/ivive_test.R
#
# From Honda et al. (2019) (currently only use mean conc's because
# steady-state calculation does not give max):
#
# Default HTTK function arguments correspond to "Honda3"
#
#       in vivo Conc.    Metabolic Clearance  In Vivo Conc.  In Vitro Conc.
# Honda1  Veinous (Plasma) Restrictive         Free           Free
# Honda2  Veinous          Restrictive         Free           Nominal
# Honda3  Veinous          Restrictive         Total          Nominal
# Honda4  Target Tissue    Non-restrictive     Total          Nominal
#
# "Honda1" uses plasma concentration, restrictive clearance, and treats the
# unbound invivo concentration as bioactive. For IVIVE, any input nominal
# concentration in vitro should be converted to cfree.invitro using
# armitage_eval(), otherwise performance will be the same as "Honda2".

# Reduce the number of samples used by Monte Carlo to decrease runtime
# (never use predictions with only ten draws for actual inference):
NSAMP <- 5

test_that("calc_mc_oral_equiv with default IVIVE settings agrees with calc_mc_css", {
  skip_on_cran()
  set.seed(12345)
  Css0 <- suppressWarnings(suppressMessages(
    calc_mc_css(chem.name = "bisphenol a", output.units = "uM", samples = NSAMP, suppress.messages = TRUE)
  ))
  set.seed(12345)
  oral_equiv0 <- suppressWarnings(suppressMessages(
    calc_mc_oral_equiv(3.0, chem.name = "bisphenol a", samples = NSAMP, suppress.messages = TRUE)
  ))

  expect_equal(unname(signif(3 / Css0, 4)), unname(oral_equiv0))
})

test_that("calc_mc_oral_equiv IVIVE='Honda1' agrees with the equivalent calc_mc_css call", {
  skip_on_cran()
  set.seed(12345)
  Css0 <- suppressWarnings(suppressMessages(
    calc_mc_css(chem.name = "bisphenol a", output.units = "uM", samples = NSAMP, suppress.messages = TRUE)
  ))

  set.seed(12345)
  Css1 <- suppressWarnings(suppressMessages(
    calc_mc_css(
      chem.name = "bisphenol a",
      calc.analytic.css.arg.list = list(
        restrictive.clearance = TRUE,
        bioactive.free.invivo = TRUE
      ),
      output.units = "uM",
      samples = NSAMP
    , suppress.messages = TRUE)
  ))

  temp <- armitage_eval(
    casrn.vector = c("80-05-7"),
    this.FBSf = 0.1,
    this.well_number = 384,
    nomconc = 3
  )
  cfree <- temp$cfree.invitro

  set.seed(12345)
  oral_equiv1 <- suppressWarnings(suppressMessages(
    calc_mc_oral_equiv(
      cfree,
      chem.name = "bisphenol a",
      calc.analytic.css.arg.list = list(IVIVE = "Honda1"),
      samples = NSAMP
    , suppress.messages = TRUE)
  ))

  expect_equal(unname(signif(cfree / Css1, 4)), unname(oral_equiv1))
  expect_false(isTRUE(unname(Css1) %in% unname(Css0)))
})

test_that("calc_mc_oral_equiv IVIVE='Honda2' agrees with the equivalent calc_mc_css call", {
  skip_on_cran()
  set.seed(12345)
  Css0 <- suppressWarnings(suppressMessages(
    calc_mc_css(chem.name = "bisphenol a", output.units = "uM", samples = NSAMP, suppress.messages = TRUE)
  ))

  set.seed(12345)
  Css2 <- suppressWarnings(suppressMessages(
    calc_mc_css(
      chem.name = "bisphenol a",
      calc.analytic.css.arg.list = list(
        restrictive.clearance = TRUE,
        bioactive.free.invivo = TRUE
      ),
      output.units = "uM",
      samples = NSAMP
    , suppress.messages = TRUE)
  ))

  set.seed(12345)
  oral_equiv2 <- suppressWarnings(suppressMessages(
    calc_mc_oral_equiv(
      3.0,
      chem.name = "bisphenol a",
      calc.analytic.css.arg.list = list(IVIVE = "Honda2"),
      samples = NSAMP
    , suppress.messages = TRUE)
  ))

  expect_equal(unname(signif(3 / Css2, 4)), unname(oral_equiv2))
  expect_false(isTRUE(unname(Css2) %in% unname(Css0)))
})

test_that("calc_mc_oral_equiv IVIVE='Honda3' is equivalent to default httk assumptions", {
  skip_on_cran()
  set.seed(12345)
  Css0 <- suppressWarnings(suppressMessages(
    calc_mc_css(chem.name = "bisphenol a", output.units = "uM", samples = NSAMP, suppress.messages = TRUE)
  ))

  set.seed(12345)
  Css1 <- suppressWarnings(suppressMessages(
    calc_mc_css(
      chem.name = "bisphenol a",
      calc.analytic.css.arg.list = list(
        restrictive.clearance = TRUE,
        bioactive.free.invivo = TRUE
      ),
      output.units = "uM",
      samples = NSAMP
    , suppress.messages = TRUE)
  ))
  set.seed(12345)
  Css2 <- suppressWarnings(suppressMessages(
    calc_mc_css(
      chem.name = "bisphenol a",
      calc.analytic.css.arg.list = list(
        restrictive.clearance = TRUE,
        bioactive.free.invivo = TRUE
      ),
      output.units = "uM",
      samples = NSAMP
    , suppress.messages = TRUE)
  ))

  set.seed(12345)
  Css3 <- suppressWarnings(suppressMessages(
    calc_mc_css(
      chem.name = "bisphenol a",
      calc.analytic.css.arg.list = list(
        restrictive.clearance = TRUE,
        bioactive.free.invivo = FALSE
      ),
      output.units = "uM",
      samples = NSAMP
    , suppress.messages = TRUE)
  ))
  set.seed(12345)
  oral_equiv3 <- suppressWarnings(suppressMessages(
    calc_mc_oral_equiv(
      3.0,
      chem.name = "bisphenol a",
      calc.analytic.css.arg.list = list(IVIVE = "Honda3"),
      samples = NSAMP
    , suppress.messages = TRUE)
  ))

  expect_equal(unname(signif(3 / Css3, 4)), unname(oral_equiv3))
  expect_equal(unname(Css0), unname(Css3))
  expect_false(isTRUE(unname(Css3) %in% c(unname(Css1), unname(Css2))))
})

test_that("calc_mc_oral_equiv IVIVE='Honda4' agrees with the equivalent calc_mc_css call", {
  skip_on_cran()
  set.seed(12345)
  Css0 <- suppressWarnings(suppressMessages(
    calc_mc_css(chem.name = "bisphenol a", output.units = "uM", samples = NSAMP, suppress.messages = TRUE)
  ))
  set.seed(12345)
  Css1 <- suppressWarnings(suppressMessages(
    calc_mc_css(
      chem.name = "bisphenol a",
      calc.analytic.css.arg.list = list(
        restrictive.clearance = TRUE,
        bioactive.free.invivo = TRUE
      ),
      output.units = "uM",
      samples = NSAMP
    , suppress.messages = TRUE)
  ))
  set.seed(12345)
  Css2 <- suppressWarnings(suppressMessages(
    calc_mc_css(
      chem.name = "bisphenol a",
      calc.analytic.css.arg.list = list(
        restrictive.clearance = TRUE,
        bioactive.free.invivo = TRUE
      ),
      output.units = "uM",
      samples = NSAMP
    , suppress.messages = TRUE)
  ))
  set.seed(12345)
  Css3 <- suppressWarnings(suppressMessages(
    calc_mc_css(
      chem.name = "bisphenol a",
      calc.analytic.css.arg.list = list(
        restrictive.clearance = TRUE,
        bioactive.free.invivo = FALSE
      ),
      output.units = "uM",
      samples = NSAMP
    , suppress.messages = TRUE)
  ))

  set.seed(12345)
  Css4 <- suppressWarnings(suppressMessages(
    calc_mc_css(
      chem.name = "bisphenol a",
      calc.analytic.css.arg.list = list(
        tissue = "liver",
        restrictive.clearance = FALSE,
        bioactive.free.invivo = FALSE
      ),
      model = "pbtk",
      output.units = "uM",
      samples = NSAMP
    , suppress.messages = TRUE)
  ))
  set.seed(12345)
  oral_equiv4 <- suppressWarnings(suppressMessages(
    calc_mc_oral_equiv(
      3.0,
      chem.name = "bisphenol a",
      calc.analytic.css.arg.list = list(IVIVE = "Honda4"),
      samples = NSAMP,
      model = "pbtk"
    , suppress.messages = TRUE)
  ))

  expect_equal(unname(signif(3 / Css4, 4)), unname(oral_equiv4))
  expect_false(isTRUE(
    unname(Css4) %in% c(unname(Css0), unname(Css1), unname(Css2), unname(Css3))
  ))
})
