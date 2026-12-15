# Converted from tests/unit_test.R
# Verifies convert_units() unit conversions and a basic sanity check that
# solve_gas_pbtk() runs without error when converting between gas-phase units.

test_that("convert_units converts mg/L to uM using molecular weight", {
  skip_on_cran()
  # MW BPA is 228.29 g/mol; 1 mg/L -> 1/228.29*1000 = 4.38 uM
  expect_equal(
    convert_units("mg/L", "uM", chem.cas = "80-05-7"),
    4.38,
    tolerance = 1e-2
  )
})

test_that("convert_units converts uM to mg/L using molecular weight (lookup by name)", {
  skip_on_cran()
  # MW Diclofenac is 296.148 g/mol; 1 uM -> 296.148/1000 = 0.296
  expect_equal(
    convert_units("uM", "mg/L", chem.name = "diclofenac"),
    0.2962,
    tolerance = 1e-3
  )
})

test_that("convert_units converts gas-phase concentration units (lookup by name)", {
  skip_on_cran()
  # Compare with:
  # https://www.eurofinsus.com/environment-testing/services/air-and-vapor/unit-conversion-calculator/
  # STP assumes 24.45 = (25C and 1 atm)

  # 1 ug/L Toluene -> 0.26539 ppmv
  expect_equal(
    convert_units("ug/L", "ppmv", chem.name = "toluene", state = "gas"),
    0.2655,
    tolerance = 1e-3
  )

  # 1 ppmv Toluene -> 0.0038 mg/L
  expect_equal(
    convert_units("ppmv", "mg/L", chem.name = "toluene", state = "gas"),
    0.003766,
    tolerance = 1e-3
  )

  # 1 ug/L Styrene -> 0.23478 ppmv
  expect_equal(
    convert_units("ug/L", "ppmv", chem.name = "styrene", state = "gas"),
    0.2348,
    tolerance = 1e-3
  )
})

test_that("solve_gas_pbtk runs without error with output.units and non-default solver options", {
  skip_on_cran()
  expect_no_error(
    suppressWarnings(suppressMessages(
      signif(
        head(solve_gas_pbtk(
          chem.name = "bisphenol a",
          times = c(0, 0.1, 0.05),
          output.units = setNames("mg/m3", "Cendexhppmv"),
          method = "lsode",
          mf = 10,
          rtol = 1e-7,
          atol = 1e-7
        , suppress.messages = TRUE)),
        2
      )
    ))
  )
})
