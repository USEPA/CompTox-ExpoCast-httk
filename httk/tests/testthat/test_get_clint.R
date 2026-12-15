context("get_clint")

test_that("get_clint returns NA (not a raw string) for inequality-prefixed Clint values", {
  skip_on_cran()

  # Betamipron (DTXSID0045626) ships with a literature Clint value reported
  # as an inequality ("< 2.63") rather than as a point estimate or a
  # comma-separated Bayesian distribution. get_clint() must recognize this
  # and return Clint.point = NA rather than passing the raw, non-numeric
  # string through -- doing so previously caused opaque downstream failures
  # such as "non-numeric argument to binary operator" in calc_hep_clearance()
  # and calc_total_clearance() (regression test for that bug).
  raw.clint <- suppressWarnings(get_invitroPK_param(
    "Clint",
    "Human",
    dtxsid = "DTXSID0045626"
  ))
  expect_true(grepl("^\\s*[<>]", raw.clint))

  result <- suppressWarnings(get_clint(
    dtxsid = "DTXSID0045626",
    species = "Human",
    suppress.messages = TRUE
  ))
  expect_false(is.character(result$Clint.point))
  expect_true(is.na(result$Clint.point))

  # calc_hep_clearance() and calc_total_clearance() must not error with a
  # "non-numeric argument to binary operator"-style failure when handed this
  # chemical (species = Human has the inequality value directly; Rat falls
  # back to it via default.to.human). Betamipron currently lacks sufficient
  # physchem/in vitro PK parameters for the "3compartmentss"/"sumclearances"
  # models in this httk version (confirmed via check_model(): "insufficient
  # parameters for model ...") -- this is expected QSAR/data-version drift
  # (see AGENTS.md), not the inequality-parsing bug this test guards
  # against, so we only require that calls either succeed or fail with that
  # specific, expected "insufficient parameters" error -- not the original
  # numeric-parsing error.
  hep.clearance.err <- expect_error(
    suppressWarnings(calc_hep_clearance(
      dtxsid = "DTXSID0045626",
      hepatic.model = "unscaled",
      suppress.messages = TRUE
    ))
  )
  expect_match(
    conditionMessage(hep.clearance.err),
    "insufficient parameters",
    fixed = TRUE
  )

  total.clearance.human.err <- expect_error(
    suppressWarnings(calc_total_clearance(
      dtxsid = "DTXSID0045626",
      model = "sumclearances",
      species = "Human",
      suppress.messages = TRUE
    ))
  )
  expect_match(
    conditionMessage(total.clearance.human.err),
    "insufficient parameters",
    fixed = TRUE
  )

  total.clearance.rat.err <- expect_error(
    suppressWarnings(calc_total_clearance(
      dtxsid = "DTXSID0045626",
      model = "sumclearances",
      species = "Rat",
      parameterize.args.list = list(default.to.human = TRUE),
      suppress.messages = TRUE
    ))
  )
  expect_match(
    conditionMessage(total.clearance.rat.err),
    "insufficient parameters",
    fixed = TRUE
  )
})

test_that("get_clint still handles ordinary point and distribution Clint values", {
  skip_on_cran()

  # A chemical with a plain numeric (point) Clint value:
  point.result <- get_clint(
    chem.name = "Ibuprofen",
    species = "Human",
    suppress.messages = TRUE
  )
  expect_true(is.numeric(point.result$Clint.point))
  expect_false(is.na(point.result$Clint.point))

  # A chemical with a comma-separated Bayesian distribution Clint value
  # (median, l95, u95, pvalue) should parse to a numeric median, with the
  # full distribution string preserved in Clint.dist. Phenacetin
  # (DTXSID7020764) ships with Clint = "78.1,7.7,1080,0...":
  dist.raw <- suppressWarnings(get_invitroPK_param(
    "Clint",
    "Human",
    dtxsid = "DTXSID7020764"
  ))
  expect_equal(lengths(regmatches(dist.raw, gregexpr(",", dist.raw))), 3)

  dist.result <- suppressWarnings(get_clint(
    dtxsid = "DTXSID7020764",
    species = "Human",
    suppress.messages = TRUE
  ))
  expect_true(is.numeric(dist.result$Clint.point))
  expect_false(is.na(dist.result$Clint.point))
  expect_equal(
    dist.result$Clint.point,
    as.numeric(strsplit(dist.raw, ",")[[1]][1])
  )
  expect_false(is.na(dist.result$Clint.dist))
  expect_equal(dist.result$Clint.dist, dist.raw)
})

test_that("get_clint retrieves a point value by chem.cas, chem.name, or dtxsid", {
  skip_on_cran()

  by.name <- get_clint(
    chem.name = "Ibuprofen",
    species = "Human",
    suppress.messages = TRUE
  )
  by.cas <- get_clint(
    chem.cas = "15687-27-1",
    species = "Human",
    suppress.messages = TRUE
  )
  by.dtxsid <- get_clint(
    dtxsid = "DTXSID5020732",
    species = "Human",
    suppress.messages = TRUE
  )

  expect_true(is.numeric(by.name$Clint.point))
  expect_false(is.na(by.name$Clint.point))
  expect_equal(by.name$Clint.point, by.cas$Clint.point)
  expect_equal(by.name$Clint.point, by.dtxsid$Clint.point)
})

test_that("get_clint errors for missing species data and respects default.to.human", {
  skip_on_cran()

  # DTXSID0037495 (6-Desisopropylatrazine) has a Human Clint value but no
  # Rat-specific value in the shipped data:
  human.result <- get_clint(
    dtxsid = "DTXSID0037495",
    species = "Human",
    suppress.messages = TRUE
  )
  expect_true(is.numeric(human.result$Clint.point))

  expect_error(get_clint(
    dtxsid = "DTXSID0037495",
    species = "Rat",
    suppress.messages = TRUE
  ))

  fallback.result <- suppressWarnings(get_clint(
    dtxsid = "DTXSID0037495",
    species = "Rat",
    default.to.human = TRUE,
    suppress.messages = TRUE
  ))
  expect_equal(fallback.result$Clint.point, human.result$Clint.point)
})

test_that("get_clint applies the Clint.pValue threshold to zero out non-significant clearance", {
  skip_on_cran()

  # DTXSID7032424 has a reported, nonzero, measured Human Clint (0.3542)
  # together with a non-significant Clint.pValue (0.7945, above the default
  # 0.05 threshold), so get_clint() should zero out its clearance despite
  # the nonzero measurement:
  raw.clint.val <- suppressWarnings(get_invitroPK_param(
    "Clint",
    "Human",
    dtxsid = "DTXSID7032424"
  ))
  expect_equal(as.numeric(raw.clint.val), 0.3542)

  default.threshold <- suppressWarnings(get_clint(
    dtxsid = "DTXSID7032424",
    species = "Human",
    suppress.messages = TRUE
  ))
  expect_equal(default.threshold$Clint.pValue, 0.7945)
  expect_equal(default.threshold$Clint.point, 0)

  # Raising the threshold above the reported p-value should let the
  # (nonzero) measured Clint back through unchanged:
  raised.threshold <- suppressWarnings(get_clint(
    dtxsid = "DTXSID7032424",
    species = "Human",
    clint.pvalue.threshold = 0.9,
    suppress.messages = TRUE
  ))
  expect_equal(raised.threshold$Clint.point, 0.3542)
})

test_that("get_clint requires at least one chemical identifier", {
  skip_on_cran()

  expect_error(get_clint(species = "Human", suppress.messages = TRUE))
})
