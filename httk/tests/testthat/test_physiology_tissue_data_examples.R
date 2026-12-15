context("physiology.data / tissue.data examples")

test_that("physiology.data and tissue.data can be extended per documentation examples", {
  skip_on_cran()

  # physiology.data/tissue.data are looked up from the global environment by
  # internal functions (e.g. parameterize_pbtk), so a local reassignment
  # inside this test_that() block would not be visible to them. Assign to
  # .GlobalEnv, as the documentation example does when run at the console,
  # and restore the originals afterward.
  old.physiology.data <- physiology.data
  old.tissue.data <- tissue.data
  on.exit({
    assign("physiology.data", old.physiology.data, envir = .GlobalEnv)
    assign("tissue.data", old.tissue.data, envir = .GlobalEnv)
  })

  # Copy physiology data from rabbit:
  new.species <- physiology.data[, "Rabbit"]
  names(new.species) <- physiology.data[, "Parameter"]
  new.species["Average BW"] <- 31.2
  new.species["Average Body Temperature"] <- 38.5

  new.physiology.data <- cbind(physiology.data, new.species)
  colnames(new.physiology.data)[length(colnames(new.physiology.data))] <- "Wolverine"
  assign("physiology.data", new.physiology.data, envir = .GlobalEnv)

  new.tissue.data <- subset(tissue.data, Species == "Rabbit")
  new.tissue.data$Species <- "Wolverine"
  assign("tissue.data", rbind(tissue.data, new.tissue.data), envir = .GlobalEnv)

  expect_no_error(
    calc_mc_css(chem.cas = "80-05-7",
               species = "wolverine",
               parameterize.args.list = list(default.to.human = TRUE),
               suppress.messages = TRUE,
               samples = 100)
  )
})
