context("solve_1comp examples")

test_that("solve_1comp runs on documentation examples", {
  skip_on_cran()

  expect_no_error(solve_1comp(chem.name = "Bisphenol-A", days = 1, suppress.messages = TRUE))

  params <- parameterize_1comp(chem.cas = "80-05-7", suppress.messages = TRUE)
  expect_no_error(solve_1comp(parameters = params, days = 1, suppress.messages = TRUE))

  expect_no_error(
    head(solve_1comp(chem.name = "Terbufos", daily.dose = NULL, dose = 1, days = 1, suppress.messages = TRUE))
  )
  expect_no_error(
    head(solve_1comp(chem.name = "Terbufos", daily.dose = NULL,
                     dose = 1, days = 1, iv.dose = TRUE, suppress.messages = TRUE))
  )

  dm <- matrix(c(0, 1, 2, 5, 5, 5), nrow = 3)
  colnames(dm) <- c("time", "dose")
  expect_no_error(
    solve_1comp(chem.name = "Methenamine", dosing.matrix = dm,
               days = 2.5, dose = NULL, daily.dose = NULL, suppress.messages = TRUE)
  )

  expect_no_error(
    solve_1comp(chem.name = "Besonprodil", daily.dose = 1, dose = NULL,
               days = 2.5, doses.per.day = 4, suppress.messages = TRUE)
  )

  # This will not work due to the phys-chem domain check:
  expect_no_error(
    try(head(solve_1comp(chem.cas = "6385-62-2", suppress.messages = TRUE)), silent = TRUE)
  )
  # But we can turn off checking for phys-chem properties:
  expect_no_error(
    head(solve_1comp(chem.cas = "6385-62-2", physchem.exclude = FALSE, suppress.messages = TRUE))
  )
})
