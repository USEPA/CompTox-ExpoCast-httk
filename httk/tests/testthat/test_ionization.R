# Converted from tests/ionization_tests.R

test_that("calc_ionization handles a single donor or acceptor pKa", {
  donor5 <- calc_ionization(pH = 7, pKa_Donor = 5)
  expect_equal(donor5$fraction_neutral, 0.009901, tolerance = 1e-4)
  expect_equal(donor5$fraction_charged, 0.9901, tolerance = 1e-4)
  expect_equal(donor5$fraction_negative, 0.9901, tolerance = 1e-4)
  expect_equal(donor5$fraction_positive, 0)
  expect_equal(donor5$fraction_zwitter, 0)

  accept5 <- calc_ionization(pH = 7, pKa_Accept = 5)
  expect_equal(accept5$fraction_neutral, 0.9901, tolerance = 1e-4)
  expect_equal(accept5$fraction_charged, 0.009901, tolerance = 1e-4)
  expect_equal(accept5$fraction_negative, 0)
  expect_equal(accept5$fraction_positive, 0.009901, tolerance = 1e-4)
  expect_equal(accept5$fraction_zwitter, 0)

  donor10 <- calc_ionization(pH = 7, pKa_Donor = 10)
  expect_equal(donor10$fraction_neutral, 0.999, tolerance = 1e-4)
  expect_equal(donor10$fraction_charged, 0.000999, tolerance = 1e-5)

  accept10 <- calc_ionization(pH = 7, pKa_Accept = 10)
  expect_equal(accept10$fraction_neutral, 0.000999, tolerance = 1e-5)
  expect_equal(accept10$fraction_charged, 0.999, tolerance = 1e-4)
})

test_that("calc_ionization handles multiple comma-separated donor or acceptor pKas", {
  donor_multi <- calc_ionization(pH = 7, pKa_Donor = "5,10")
  expect_equal(donor_multi$fraction_neutral, 0.009891, tolerance = 1e-4)
  expect_equal(donor_multi$fraction_charged, 0.9901, tolerance = 1e-4)
  expect_equal(donor_multi$fraction_negative, 0.9901, tolerance = 1e-4)
  expect_equal(donor_multi$fraction_positive, 0)

  accept_multi <- calc_ionization(pH = 7, pKa_Accept = "5,10")
  expect_equal(accept_multi$fraction_neutral, 0.0009891, tolerance = 1e-5)
  expect_equal(accept_multi$fraction_charged, 0.999, tolerance = 1e-4)
  expect_equal(accept_multi$fraction_positive, 0.999, tolerance = 1e-4)
})

test_that("calc_ionization handles combined donor and acceptor pKas, including zwitterions", {
  both_a <- calc_ionization(pH = 7, pKa_Donor = 10, pKa_Accept = 5)
  expect_equal(both_a$fraction_neutral, 0.9891, tolerance = 1e-4)
  expect_equal(both_a$fraction_charged, 0.01088, tolerance = 1e-4)
  expect_equal(both_a$fraction_negative, 0.0009891, tolerance = 1e-5)
  expect_equal(both_a$fraction_positive, 0.009891, tolerance = 1e-4)
  expect_equal(both_a$fraction_zwitter, 0)

  # Donor pKa < Acceptor pKa produces a zwitterionic species:
  both_b <- calc_ionization(pH = 7, pKa_Accept = 10, pKa_Donor = 5)
  expect_equal(both_b$fraction_neutral, 0)
  expect_equal(both_b$fraction_charged, 0.01088, tolerance = 1e-4)
  expect_equal(both_b$fraction_negative, 0.0009891, tolerance = 1e-5)
  expect_equal(both_b$fraction_positive, 0.009891, tolerance = 1e-4)
  expect_equal(both_b$fraction_zwitter, 0.9891, tolerance = 1e-4)

  multi_donor <- calc_ionization(pH = 7, pKa_Donor = "5,10", pKa_Accept = 4)
  expect_equal(multi_donor$fraction_neutral, 0.009891, tolerance = 1e-4)
  expect_equal(multi_donor$fraction_positive, 9.891e-06, tolerance = 1e-2)

  multi_accept <- calc_ionization(pH = 7, pKa_Accept = "5,10", pKa_Donor = 4)
  expect_equal(multi_accept$fraction_neutral, 0)
  expect_equal(multi_accept$fraction_zwitter, 0.9891, tolerance = 1e-4)
})
