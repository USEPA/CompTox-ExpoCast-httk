context("export_pbtk_sbml examples")

test_that("export_pbtk_sbml runs on documentation examples", {
  skip_on_cran()

  # filename is joined with folder (which defaults to tempdir()) inside the
  # function, so it must be a bare filename rather than a full path:
  out.folder <- tempdir()
  out.filename <- "PBTKmodel.xml"
  out.path <- file.path(out.folder, out.filename)

  expect_no_error(
    export_pbtk_sbml(
      chem.name = "Nicotine",
      initial.amounts = list(Agutlumen = 1),
      folder = out.folder,
      filename = out.filename,
      suppress.messages = TRUE
    )
  )
  expect_true(file.exists(out.path))
  unlink(out.path)
})
