context("solve_full_pregnancy examples")

test_that("solve_full_pregnancy runs on documentation examples", {
  skip_on_cran()

  # Dosing schedule of 1 mg/kg BW/day for 40 weeks, solution by hour:
  expect_no_error(
    solve_full_pregnancy(chem.name = "caffeine",
                         daily.dose = 1,
                         doses.per.day = 1,
                         time.course = seq(0, 40 * 7, 1 / 24), suppress.messages = TRUE)
  )

  maternal_compts <- c("gutlumen", "gut", "liver", "kidney", "lung", "ven", "art",
                       "adipose", "thyroid", "rest")
  fetal_compts <- c(maternal_compts[!maternal_compts %in% c("adipose", "gutlumen")], "brain")

  expect_no_error(
    solve_full_pregnancy(chem.name = "caffeine",
                         daily.dose = 1,
                         doses.per.day = 1,
                         time.course = seq(0, 40 * 7, 1),
                         track.vars = c(paste0("Af", fetal_compts), "Aplacenta"), suppress.messages = TRUE)
  )

  expect_no_error(
    solve_full_pregnancy(chem.name = "caffeine",
                         daily.dose = 1,
                         doses.per.day = 1,
                         time.course = seq(0, 40 * 7, 1),
                         track.vars = c(paste0("Cf", fetal_compts), "Cplacenta"), suppress.messages = TRUE)
  )
})
