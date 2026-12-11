#R CMD BATCH --vanilla httk-for-database.R

devtools::load_all("~/httk-dev/httk")
library(parallel)
library(data.table)
library(ggplot2)
library(scales)
library(pbmcapply)
library(magrittr)
library(dplyr)

# Clear the memory:
rm(list = ls())

# Load the version of httk
httk.version <- sessionInfo()$otherPkgs$httk$Version

# Create list of chemicals with in vitro measured data:
write.table(
  get_cheminfo(info = "DTXSID"),
  file = "HTTKHUMAN.txt",
  row.names = FALSE,
  col.names = FALSE,
  quote = FALSE
)
desctext <- read.delim("HTTKHUMANlistdescstart.txt", header = FALSE)[1, 1]
write(
  paste(desctext, " v", httk.version, ".", sep = ""),
  file = "HTTKHUMAN-desc.txt"
)

#
#
# CONFIGURE SESSION
#
#

#setwd("L:/Lab/NCCT_ExpoCast/ExpoCast2019/HTTKDataTable/")
# Number of samples for Monte Carlo, default is 1000, but this is more stable:
NUM.SAMPLES <- 1e4

# For reproducible Monte Carlo
RANDOM.SEED <- 123456

# Which quantiles to provide from Monte Carlo:
WHICH.QUANTILES <- c(0.5, 0.95)

# For which species do we want predictions:
#SPECIES.LIST <- c("human","rat")
SPECIES.LIST <- "human"

ROUTES <- c("oral", "inhalation", "dermal")
ROUTE.DOSE.UNITS <- list(
  oral = "mg/kg/day",
  inhalation = "ppmv",
  dermal = "ppmw"
)

# Currently don't have steady-state code for the dermal pbtk model:
dosing.dermal <- data.frame(
  time = seq(0, 50, by = 1 / 3),
  Cvehicle = c(rep(c(1, 0, 0), times = 50), 0),
  Vvehicle = rep(1, 3 * 50 + 1)
)

# What units should IVIVE factor be output in:
CSS.UNITS <- "uM"

# When did we do this run:
OUTPUT.DATE <- Sys.Date()

# How many processors are available for parallel computing:
NUM.CPU <- detectCores()

# Add the in silico predictions:
QSPR.LIST <- c(
  "load_dawson2021",
  "load_sipes2017",
  "load_pradeep2020",
  "load_honda2025"
)
for (this.qspr in QSPR.LIST) {
  do.call(this.qspr, args = list())
}

# For which TK models do we want Css predictions:
MODELS.LIST <- c(
  "3compartmentss",
  "PBTK",
  "sumclearancesplus",
  "pfas1compartment",
  "dermal_1subcomp"
)

# Data checking function
has_duplicates <- function(chem_table) {
  chem_table |>
    dplyr::summarise(
      dup_DTXSID = sum(duplicated(DTXSID[!is.na(DTXSID)])),
      dup_CASRN = sum(duplicated(CASRN[!is.na(CASRN)]))
    )
}

# Establish references:
REFERENCE.LIST <- c(
  "https://doi.org/10.1021/acs.estlett.4c00967", # 3compartmentss -- Wambaugh 2025
  "https://doi.org/10.18637/jss.v079.i04", # pbtk --Pearce 2017a
  "https://doi.org/10.1016/j.comtox.2026.100408", # sumclearancesplus -- Wambaugh 2026
  "https://doi.org/10.1016/j.comtox.2026.100408", # pfas1compartment -- Wambaugh 2026
  "https://doi.org/10.1038/s41370-026-00881-8" # dermalpbtk  -- Meade 2026
)
names(REFERENCE.LIST) <- MODELS.LIST
REFERENCE.LIST["Vdist"] <- "https://doi.org/10.1007/s10928-017-9548-7" # Pearce 2017b
REFERENCE.LIST["kgutabs"] <- "https://doi.org/10.14573/altex.2403271" # Oral absorption -- Honda 2025
REFERENCE.LIST["Foral"] <- "https://doi.org/10.14573/altex.2403271" # Oral absorption -- Honda 2025
REFERENCE.LIST["Kwater2air"] <- "https://doi.org/10.1038/s41370-020-0238-y" # Gas inhalation -- Linakis 2020
#
#
# END SESSION CONFIGURATION
#
#

cat(
  "Number of chemicals with data:",
  nrow(chem.physical_and_invitro.data$chemicals),
  "\n"
)
cat(
  "Number of chemicals for which we can make sumclearancesplus predictions:",
  length(get_cheminfo(model = "sumclearancesplus")),
  "\n"
)

source("load_rocks_inventory.R")

# Load previous predictions:

system(paste0("gunzip HTTK-database-Cssunits", CSS.UNITS, ".txt.gz"))

if (file.exists(paste0("HTTK-database-Cssunits", CSS.UNITS, ".txt"))) {
  cat("Writing previous predictions to HTTK-database-CssunitsuM-previous.txt\n")
  prev.table <- try(read.table(
    paste0("HTTK-database-Cssunits", CSS.UNITS, ".txt"),
    sep = "\t",
    header = TRUE
  ))
  if (inherits(prev.table, "try-error")) {
    prev.table <- NULL
  } else {
    write.table(
      prev.table,
      file = paste0("HTTK-database-Cssunits", CSS.UNITS, "-previous.txt"),
      row.names = FALSE,
      quote = FALSE,
      sep = "\t"
    )
  }
  file.remove(paste0("HTTK-database-Cssunits", CSS.UNITS, "-previous.txt"))
  system(paste0("gzip HTTK-database-Cssunits", CSS.UNITS, "-previous.txt"))
} else {
  prev.table <- NULL
}

# Find all the duplicates:

# Now check for duplicated DTXSIDs:
cat("Checking for duplicated DTXSIDs...\n")
dup.chems <- has_duplicates(chem.physical_and_invitro.data$chemicals)

cat("Number of duplicated DTXSIDs:", dup.chems$dup_DTXSID, "\n")

if (dup.chems$dup_DTXSID > 0) {
  stop(
    "Duplicate DTXSIDs found in chem.physical_and_invitro.data$chemicals, please resolve before proceeding."
  )
}

# get_cheminfo now caches its results automatically, so we no longer need to
# precompute HTTK.data.list by hand. Build the master list of chemical
# DTXSID's directly from get_cheminfo for each model/species combination:
all.ids <- NULL
for (this.model in tolower(MODELS.LIST)) {
  for (this.species in tolower(SPECIES.LIST)) {
    all.ids <- sort(unique(c(
      all.ids,
      get_cheminfo(
        info = "DTXSID",
        median.only = TRUE,
        model = this.model,
        species = this.species
      )
    )))
  }
}

# Find the chemicals where we default to using a measured human value for Foral:
measured.foral.chems <-
  chem.physical_and_invitro.data$invitrotk |>
  dplyr::left_join(
    chem.physical_and_invitro.data$chemicals,
    by = c("chem_id_fk" = "chem_id")
  ) |>
  dplyr::filter(parameter == "Foral" & species == "Human") |>
  dplyr::distinct(DTXSID)
measured.foral.chems <- unlist(measured.foral.chems)

# temporarily make it run fast by using fewer chemicals:
#short.list <- ivpkfit$Chemical[1:25]
#all.ids <- all.ids[all.ids %in% short.list]
set.seed("123456")
#cat("Restricting to 8 random chemicals, 5 QSPR-only chems, plus one PFAS and one with in vivo Foral for testing...\n")
#all.ids <- c("DTXSID3031862", measured.foral.chems[1], "DTXSID001001798", "DTXSID001002877", "DTXSID001003249", "DTXSID001005752", "DTXSID001009916", sample(all.ids, 8))
# Test on a few PFAS:
#cat("Restricting to five PFAS for testing...\n")
#all.ids <- c("DTXSID70613904", "DTXSID20297511", "DTXSID10896310", "DTXSID40896141", "DTXSID60190951")
#cat("Restricting to a handful of chemicals to test measured Foral\n")
#all.ids <- c(measured.foral.chems[1:3], sample(all.ids, 7))
#all.ids <- c(sample(all.ids, 7), "DTXSID3044465","DTXSID9022815")

# We want one parameter per line, but the code is pretty different wrt how we
# retrieve/calculate these values:
param.list <- c(
  "Foral",
  "kgutabs",
  "Vd",
  "Days.Css",
  "TK.Half.Life",
  "Css",
  "Cltot",
  "PlasmaIonization",
  "Dow74",
  "Kwater2air"
)
units.list <- list()
units.list[["Clint"]] <- "uL/min/million hepatocytes"
units.list[["Fup"]] <- ""
units.list[["Caco2.Pab"]] <- "1e-6cm/s"
units.list[["Foral"]] <- ""
units.list[["kgutabs"]] <- "1/h"
units.list[["Vd"]] <- "L/kg"
units.list[["Days.Css"]] <- "Days"
units.list[["TK.Half.Life"]] <- "hours"
units.list[["Css"]] <- "uM"
units.list[["Cltot"]] <- "L/h/kg"
units.list[["PlasmaIonization"]] <- ""
units.list[["Dow74"]] <- ""
units.list[["Kwater2air"]] <- ""

#
# Function to create all the rows of info for a particular chemical:
#
source("make_ivive_table.R")

# Use forked multicore workers via mclapply instead of PSOCK cluster:
mc.cores <- min(max(1, NUM.CPU - 1), 24)
#mc.cores <- 1

cat(paste0(
  "Building the table of HTTK predictions using ",
  mc.cores,
  " cores...\n"
))
if (mc.cores > 1) {
  # Can't using forking with multithreaded datatable:
  cat(
    "NOTE: Setting data.table threads to 1 for compatibility with forked parallel processing.\n"
  )
  setDTthreads(1)
  #output.list <- parallel::mclapply(all.ids,
  # wrapper package with some interim feedback showing progress:
  output.list <- pbmcapply::pbmclapply(
    all.ids,
    function(x) {
      try(
        make.ivive.table(
          this.id = x,
          species.list = SPECIES.LIST,
          model.list = MODELS.LIST,
          reference.list = REFERENCE.LIST,
          param.list = param.list,
          units.list = units.list,
          all.ids = all.ids,
          RANDOM.SEED = RANDOM.SEED,
          which.quantiles = WHICH.QUANTILES,
          num.samples = NUM.SAMPLES,
          measured.foral.chems = measured.foral.chems,
          suppress.messages = TRUE
        ),
        silent = TRUE
      )
    },
    mc.cores = mc.cores
  )
} else {
  # Non-parallel version for testing on a single core:
  output.list <- lapply(all.ids, function(x) {
    make.ivive.table(
      this.id = x,
      species.list = SPECIES.LIST,
      model.list = MODELS.LIST,
      reference.list = REFERENCE.LIST,
      param.list = param.list,
      units.list = units.list,
      all.ids = all.ids,
      RANDOM.SEED = RANDOM.SEED,
      which.quantiles = WHICH.QUANTILES,
      num.samples = NUM.SAMPLES,
      measured.foral.chems = measured.foral.chems,
      suppress.messages = FALSE
    )
  })
}

cat("Simulations complete...\n")

save(output.list, file = "raw-output.RData")

# Remove problem runs
bad.list <- output.list[unlist(lapply(output.list, function(x) {
  "try-error" %in% class(x)
}))]
save(bad.list, file = "problems.RData")
output.list <-
  output.list[unlist(lapply(output.list, function(x) {
    !("try-error" %in% class(x))
  }))]

# Combine all the individual tables into a single table:
output.table <- data.table::rbindlist(output.list)

# Convert to data.frame:
output.table <- as.data.frame(output.table)

# Drop NA values:
output.table <- output.table[
  !is.na(output.table$Predicted) | !is.na(output.table$Measured),
]

write.table(
  output.table,
  file = paste0("HTTK-database-Cssunits", CSS.UNITS, ".txt"),
  row.names = FALSE,
  quote = FALSE,
  sep = "\t"
)

try(file.remove(paste0("HTTK-database-Cssunits", CSS.UNITS, ".txt.gz")))
system(paste0("gzip HTTK-database-Cssunits", CSS.UNITS, ".txt"))

save(CSS.UNITS, httk.version, OUTPUT.DATE, file = "HTTK-database-stamp.RData")

cat("Outputs saved\n")

#
#
# CREATE FIGURE SHOWING CHANGE IN MONTE CARLO Css FROM PREVIOUS VERSION
#
#

# Columns:
# DTXSID: Chemical Identifier
#	Human.Clint, output field "In Vitro Intrinsic Hepatic Clearance"), uL/min/10^6 hepatocytes
# Human.Funbound.plasma, output field "Fraction Unbound in Human Plasma", unitless
# Clint.Measured, not currently used, experimentally measured value
# Funbound.plasma.Measured, not currently used, experimentally measured value
# Clint.Predicted, not currently used, in silico prediction from Sipes et al, (2016)
# Funbound.plasma.Predicted, not currently used, in silico prediction from Sipes et al, (2016)
# Vd, output field "Volume of Distribution", L/kg
# Days.to.Steady.State, output field "Days to Steady State", days
# Half.Life, output field "PK Half Life", hours
# Css.Med, not currently used, HTTK prediction of population median Css
# Css.95, output field "Human Steady-State Plasma Concentration", mg/L
# MW, not currently used, Molecular Weght, g/mol
#
system(paste0("gunzip HTTK-database-Cssunits", CSS.UNITS, ".txt.gz"))
system(paste0("gunzip HTTK-database-Cssunits", CSS.UNITS, "-previous.txt.gz"))
output.table <- try(read.table(
  paste0("HTTK-database-Cssunits", CSS.UNITS, ".txt"),
  header = TRUE,
  sep = "\t",
  stringsAsFactors = FALSE
))
prev.table <- try(read.table(
  paste0("HTTK-database-Cssunits", CSS.UNITS, "-previous.txt"),
  header = TRUE,
  sep = "\t",
  stringsAsFactors = FALSE
))
system(paste0("gzip HTTK-database-Cssunits", CSS.UNITS, ".txt"))
system(paste0("gzip HTTK-database-Cssunits", CSS.UNITS, "-previous.txt"))

if (inherits(output.table, "try-error")) {
  output.table <- NULL
}
if (inherits(prev.table, "try-error")) {
  prev.table <- NULL
}

if (!is.null(prev.table)) {
  prev.table <- as.data.frame(prev.table)
  prev.table$Species <- tolower(prev.table$Species)
  tmp <- merge(
    subset(
      output.table,
      Parameter == "Css" &
        Model == "3compartmentss" &
        Species == "human" &
        Percentile == "95%" &
        Uncertainty == 1 &
        Variability == 1
    ),
    subset(
      prev.table,
      Parameter == "Css" &
        Model == "3compartmentss" &
        Species == "human" &
        Percentile == "95%" &
        Uncertainty == 1 &
        Variability == 1
    ),
    all.x = TRUE,
    by = c("DTXSID", "Parameter", "Model", "Species", "Percentile")
  )
  tmp$Change <- try(
    as.numeric(tmp$Predicted.x) /
      as.numeric(tmp$Predicted.y)
  )

  scientific_10 <- function(x) {
    out <- gsub("1e", "10^", scientific_format()(x))
    out <- gsub("\\+", "", out)
    out <- gsub("10\\^01", "10", out)
    out <- parse(text = gsub("10\\^00", "1", out))
  }

  Fig <- ggplot(tmp, aes(x = Change)) +
    geom_histogram() +
    scale_x_log10(label = scientific_10) +
    scale_y_log10(label = scientific_10) +
    ggtitle(paste0("httk v", httk.version, " Change from Previous Version")) +
    ylab("Number of Chemicals") +
    xlab("Fold Change in calc_mc_css Prediction") +
    geom_vline(
      xintercept = 1,
      linetype = "dashed",
      color = "blue",
      linewidth = 2
    ) +
    geom_vline(
      xintercept = 0.1,
      linetype = "dotted",
      color = "blue",
      linewidth = 1
    ) +
    geom_vline(
      xintercept = 10,
      linetype = "dotted",
      color = "blue",
      linewidth = 1
    )

  png("calc-mc-css-fold-change.png")
  print(Fig)
  dev.off()

  tmp <- tmp[, colnames(tmp)[c(1:5, 7:8, 12:13, 16)]]
  colnames(tmp) <- gsub("x", "prev", colnames(tmp))
  colnames(tmp) <- gsub("y", "new", colnames(tmp))
  write.table(
    tmp,
    file = paste0("HTTK-database-Cssunits", CSS.UNITS, "-change.txt"),
    row.names = FALSE,
    quote = FALSE,
    sep = "\t"
  )
}
