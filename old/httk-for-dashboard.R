#R CMD BATCH --vanilla httk-for-dashboard.R

library(httk)
library(parallel)
library(data.table)
library(ggplot2)
library(scales)
library (ParallelLogger)
                                       
# Clear the memory:
rm(list=ls())

# Load the version of httk
httk.version <- sessionInfo()$otherPkgs$httk$Version

# Create list of chemicals with in vitro measured data:
write.table(get_cheminfo(info="DTXSID"),
            file="HTTKHUMAN.txt",
            row.names=FALSE,
            col.names=FALSE,
            quote=FALSE)
desctext <- read.delim("HTTKHUMANlistdescstart.txt",header=FALSE)[1,1]
write(paste(desctext,
            " v",
            httk.version,
            ".",
            sep=""),
            file="HTTKHUMAN-desc.txt")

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
WHICH.QUANTILES <- c(0.5,0.95)          
 
# For which species do we want predictions:
SPECIES.LIST <- c("human","rat")

# For which TK models do we want Css predictions:
MODELS.LIST <- c("3compartmentss",
                 "PBTK",
                 "sumclearancespfas",
                 "pfas1compartment")
REFERENCE.LIST <- c("https://doi.org/10.1021/acs.estlett.4c00967", # Wambaugh 2025
                    "https://doi.org/10.18637/jss.v079.i04", # Pearce 2017a
                    "Wambaugh Submitted",
                    "Wambaugh Submitted")
names(REFERENCE.LIST) <- MODELS.LIST

# How many processors are available for parallel computing:
NUM.CPU <- 8
             
# Add the in silico predictions:
QSPR.LIST <- c("load_dawson2021","load_sipes2017","load_pradeep2020","load_honda2023")
sapply(QSPR.LIST,function(x) do.call(x,args=list()))

#
#
# END SESSION CONFIGURATION

#


# Load previous predictions:

prev.table <- read.csv("Dashboard-HTTK-CssunitsmgpL.txt",sep="\t")
write.table(
  prev.table,
  file=paste(
    "Dashboard-HTTK-CssunitsmgpL-previous.txt",sep=""),
  row.names=FALSE,
  quote=FALSE,
  sep="\t")
  
# Find all the duplicates:
# First eliminate NA DTXSIDs (can't do logical tests on them)
chem.physical_and_invitro.data <- subset(chem.physical_and_invitro.data,
                                         !is.na(DTXSID))
# Then eliminate NA Clints (can't do logical tests on them)
chem.physical_and_invitro.data <- subset(chem.physical_and_invitro.data,
                                         !is.na(Human.Clint))

# Now check for duplicated DTXSIDs:
dup.chems <- chem.physical_and_invitro.data$DTXSID[
  duplicated((chem.physical_and_invitro.data$DTXSID))]
length(dup.chems)
# Now check for duplicated CASRN and grab the DTXSIDs of any chemicals with
# duplicated CAS (but unique DTXSIDs):
dup.chems <- unique(dup.chems,
                    subset(chem.physical_and_invitro.data, CAS %in%
                    chem.physical_and_invitro.data$CAS[
                      duplicated((chem.physical_and_invitro.data$CAS))])$DTXSID)
length(dup.chems)

# Among the duplicates, try to keep the predictions from Dawson 2021:
for (this.chem in dup.chems)
{
  these.dup.rows <- which(chem.physical_and_invitro.data$DTXSID==this.chem)
  keep.row <- NULL
  for(this.row in these.dup.rows)
    if (regexpr("Dawson",
                chem.physical_and_invitro.data[this.row,
                                               "Human.Clint.Reference"])!=-1
      ) keep.row <- this.row
  these.dup.rows <- these.dup.rows[these.dup.rows!=keep.row]
  chem.physical_and_invitro.data <- chem.physical_and_invitro.data[
    -these.dup.rows,]
}

# Check to make sure no duplicates left:
chem.physical_and_invitro.data <- subset(chem.physical_and_invitro.data,
                                         !is.na(DTXSID))
dup.chems <- chem.physical_and_invitro.data$DTXSID[
  duplicated((chem.physical_and_invitro.data$DTXSID))]
length(dup.chems)
dup.chems <- unique(dup.chems,
                    subset(chem.physical_and_invitro.data, CAS %in%
                    chem.physical_and_invitro.data$CAS[
                      duplicated((chem.physical_and_invitro.data$CAS))])$DTXSID)
# This should be true:
length(dup.chems) == 0

# Create one table with all HTTK data to minimize calls to get_cheminfo.
# Organize HTTK data by species:
HTTK.data.list <- list()
all.ids <- NULL
for (this.model in tolower(MODELS.LIST))
  for (this.species in tolower(SPECIES.LIST))
  {
# This is a table, not a vector:
    temp <- rbind(
      HTTK.data.list[[this.species]],
      get_cheminfo(
        info=c(
          "Compound",
          "CAS",
          "DTXSID",
          "Clint",
          "Funbound.plasma"),
        fup.lod.default = 0,
        median.only=TRUE,
        model=this.model,
        species=this.species))
    HTTK.data.list[[this.species]] <- temp[!duplicated(temp$DTXSID), ]
  }
# Create a master list of the chemical DTXSID's:
for (this.species in names(HTTK.data.list))
{
  all.ids <- sort(unique(c(all.ids,
                           HTTK.data.list[[this.species]]$DTXSID)))
}

# temporarily make it run fast:
#short.list <- ivpkfit$Chemical[1:25]
#all.ids <- all.ids[all.ids %in% short.list]

# We want one parameter per line, but the code is pretty different wrt how we
# retrieve/calculate these values:
param.list <- c("Clint","Fup","Caco2.Pab","Foral","kgutabs","Vd","Days.Css","TK.Half.Life","Css")
units.list <- list()
units.list[["Clint"]] <- "uL/min/million hepatocytes"
units.list[["Fup"]] <- ""
units.list[["Caco2.Pab"]] <- "1e-6cm/s"
units.list[["Foral"]] <- ""
units.lists[["kgutans"]] <- "1/h"
units.list[["Vd"]] <- "L/kg"
units.list[["Days.Css"]] <- "Days"
units.list[["TK.Half.Life"]] <- "hours"
units.list[["Css"]] <- "mg/L"

# Function to create all the rows of info for a particular chemical:
make.ccd.table <- function(
  this.id,
  HTTK.data.list,
  species.list,
  model.list,
  reference.list,
  param.list,
  units.list,
  all.ids,
  RANDOM.SEED,
  which.quantiles,
  num.samples
  ) {
  # Total number of unique chemicals:
  num.chems <- length(all.ids)
  
  # Initialize the local (chemical-specific) dashboard table:
  dashboard.table <- NULL
  
  print(paste(this.id,"-",which(this.id==all.ids),"of",num.chems))
  for (this.species in tolower(species.list)) 
  {
    print(this.species)
    # To prevent calling get_cheminfo repeatedly, we stored all the chemical
    # data by species in HTTK.data.list:
    if (this.id %in% HTTK.data.list[[this.species]]$DTXSID) 
    {
      # Use species-specific data if available:
      HTTK.data <- subset(HTTK.data.list[[this.species]], DTXSID==this.id)
      default.to.human=FALSE
    } else {
      # Otherwise use human:
      HTTK.data <- subset(HTTK.data.list[["human"]], DTXSID==this.id)
      default.to.human=TRUE
    }
# Test to see if we found this chemical in HTTK.data:
    if (dim(HTTK.data)[1] == 1) {
      for (this.param in param.list) {
        this.row <- data.frame(
          DTXSID=this.id,
          Parameter=this.param,
          Measured=NA,
          Predicted=NA,
          Units= units.list[[this.param]],
          Model=NA,
          Reference=NA,
          Percentile=NA,
          Species=this.species,
          Data.Source.Species=ifelse(tolower(this.species)=="human" |
                                     default.to.human,
                                     "human",
                                     this.species))
  # Clint:
        if (this.param == "Clint" & !default.to.human) 
        {
          clint.ref <- try(subset(chem.physical_and_invitro.data,
                                  DTXSID==this.id)[,
            paste(stringr::str_to_title(this.row["Data.Source.Species"]),
                  "Clint.Reference",
                  sep=".")])
          # clint.ref should be a single value, but just in case:
          clint.ref <- clint.ref[1]
          if (is.na(clint.ref) | inherits(clint.ref, "try-error"))
          {
            this.row$Measured <- HTTK.data[,
                                           regexpr("Clint",
                                                   colnames(HTTK.data))!=-1]
            this.row$Data.Source.Species <- "human"
          } else if (clint.ref == "Sipes 2017") {
            clint.ref <- "https://doi.org/10.1021/acs.est.7b00650"
            this.row$Predicted <- HTTK.data[,
                                           regexpr("Clint",
                                                   colnames(HTTK.data))!=-1]
            this.row$Model <- "ADMet"
          } else {
            this.row$Measured <- HTTK.data[,
                                           regexpr("Clint",
                                                   colnames(HTTK.data))!=-1]                         
          }
          this.row$Reference <- clint.ref
          dashboard.table <- rbind(dashboard.table, this.row)
  # Fup:
        } else if (this.param == "Fup" & !default.to.human) 
        {
          fup.ref <- try(subset(chem.physical_and_invitro.data,
                                DTXSID==this.id)[,
            paste(stringr::str_to_title(this.row["Data.Source.Species"]),
                  "Funbound.plasma.Reference",
                  sep=".")])
          # fup.ref should be a single value, but just in case:
          fup.ref <- fup.ref[1]
          if (is.na(fup.ref) | inherits(fup.ref, "try-error")) {
            this.row$Measured <-HTTK.data[,
                                           regexpr("Funbound.plasma",
                                                   colnames(HTTK.data))!=-1]
            this.row$Data.Source.Species <- "human"        
          } else if (fup.ref == "Sipes 2017]") {
            fup.ref <- "https://doi.org/10.1021/acs.est.7b00650"
            this.row$Predicted <- HTTK.data[,
                                           regexpr("Funbound.plasma",
                                                   colnames(HTTK.data))!=-1]
            this.row$Model <- "ADMet"
          } else {
            this.row$Measured <- HTTK.data[,
                                           regexpr("Funbound.plasma",
                                                   colnames(HTTK.data))!=-1]
          }
          this.row$Reference <- fup.ref
          dashboard.table <- rbind(dashboard.table, this.row)
  # Caco2.Pab:
        } else if (this.param == "Caco2.Pab" & !default.to.human) 
        {
          caco2.ref <- try(subset(chem.physical_and_invitro.data,
                                  DTXSID==this.id)[,
            paste(stringr::str_to_title(this.row["Data.Source.Species"]),
                  "Caco2.Pab.Reference",
                  sep=".")])
          # caco2.ref should be a single value, but just in case:
          caco2.ref <- caco2.ref[1]
          if (is.na(caco2.ref) | inherits(caco2.ref, "try-error"))
          {
            this.row$Measured <- HTTK.data[,
                                           regexpr("Caco2.Pab",
                                                   colnames(HTTK.data))!=-1]
            this.row$Data.Source.Species <- "human"
          } else {
            this.row$Measured <- HTTK.data[,
                                           regexpr("Caco2.Pab",
                                                   colnames(HTTK.data))!=-1]                         
          }
          this.row$Reference <- caco2.ref
          dashboard.table <- rbind(dashboard.table, this.row)
  # Vd:
        } else if (this.param == "Vd") {
          for (this.model in model.list)
          {
            this.vd <- try(calc_vdist(dtxsid=this.id,
              default.to.human=default.to.human,
              suppress.messages=TRUE,
              species=this.species))
            if (!inherits(this.vd, "try-error")) { 
              this.row$Predicted <- this.vd
              this.row$Model <- this.model
                dashboard.table <- rbind(dashboard.table, this.row)
            }
          }
  # TK.Half.Life:
        } else if (this.param == "TK.Half.Life") {
          for (this.model in model.list)
          {
            this.tkhalflife <- try(calc_half_life(dtxsid=this.id,
                default.to.human=default.to.human,
                model=this.model,
                suppress.messages=TRUE,
                species=this.species))
            if (!inherits(this.tkhalflife, "try-error")) { 
              this.row$Model <- this.model
              this.row$Predicted <- this.tkhalflife
              this.row$Reference <- reference.list[this.model]
              dashboard.table <- rbind(dashboard.table, this.row)
            }
          }
    # Foral:
        } else if (this.param %in% "Foral") {
          for (this.model in model.list)
          {
            this.foral <- try(calc_fbio.oral(dtxsid=this.id,
              default.to.human=default.to.human,
              suppress.messages=TRUE,
              species=this.species))$fbio.oral
            if (!inherits(this.vd, "try-error")) { 
              this.row$Predicted <- this.foral
              this.row$Model <- this.model
                dashboard.table <- rbind(dashboard.table, this.row)
            }
          }
    # kgutabs:
        } else if (this.param %in% "kgutabs") {
          for (this.model in model.list)
          {
            this.kgutabs <- try(calc_fbio.oral(dtxsid=this.id,
              default.to.human=default.to.human,
              suppress.messages=TRUE,
              species=this.species))$kgutabs
            if (!inherits(this.vd, "try-error")) { 
              this.row$Predicted <- this.kgutabs
              this.row$Model <- this.model
                dashboard.table <- rbind(dashboard.table, this.row)
            }
          }
    # Days to Css:
        } else if (this.param == "Days.Css") {
          for (this.model in model.list)
          {
            this.dayscss <- try(calc_css(dtxsid=this.id,
              species=this.species,
              model=this.model,
              suppress.messages=TRUE,
              default.to.human=default.to.human)$the.day)
            if (!inherits(this.dayscss, "try-error")) { 
              this.row$Predicted <- this.dayscss
              this.row$Model <- this.model
              this.row$Reference <- reference.list[this.model]
              dashboard.table <- rbind(dashboard.table, this.row)
            }
          }
  # Css:
        } else if (this.param == "Css") {
          for (this.model in model.list)
          {
            parameterize.args.list = list(
              default.to.human = default.to.human, 
              clint.pvalue.threshold = 0.05,
              restrictive.clearance = TRUE, 
              regression = TRUE)
            # For reproducible pseudo-random numbers:
            set.seed(RANDOM.SEED)
            this.css <-try(calc_mc_css(dtxsid=this.id,
              which.quantile=which.quantiles,
              samples=num.samples,
              output.units="uM",
              species=this.species,
              model=this.model,
              suppress.messages=TRUE,
              parameterize.args.list=parameterize.args.list))
            if (!inherits(this.css, "try-error")) {
              for (this.quantile in names(this.css))
              {
                this.row$Model <- this.model
                this.row$Predicted <- this.css[this.quantile]
                this.row$Percentile <- this.quantile
                this.row$Reference <- reference.list[this.model]
                dashboard.table <- rbind(dashboard.table, this.row)
              }
            }
          }     
        }
      }
    }
  }
  return(dashboard.table)
}

# Create a multicore cluster:
cl <- parallel::makeCluster(NUM.CPU - 1)

# Load httk on all cores:
clusterEvalQ(cl, library(httk))
# Clear memory all cores:
clusterEvalQ(cl, rm(list=ls()))

# Define the table creator function on all cores:
clusterExport(cl, "make.ccd.table")
# Share data with all cores:
clusterExport(cl, c(
  "HTTK.data.list",
  "SPECIES.LIST",
  "MODELS.LIST",
  "REFERENCE.LIST",
  "QSPR.LIST",
  "param.list",
  "units.list",
  "all.ids",
  "RANDOM.SEED",
  "WHICH.QUANTILES",
  "NUM.SAMPLES"))
# Load QSPR predicitons:
clusterEvalQ(cl, sapply(QSPR.LIST,function(x) do.call(x,args=list())))

#all.ids <- c("DTXSID0047379",all.ids[1:20])
# Create a list with one table per chemical:
cat(paste0("Building the table of HTTK predictions using ",
           NUM.CPU,
           " cores...\n"))
dashboard.list <- ParallelLogger::clusterApply(cl,
                               all.ids,
                               function(x)
                                 try(make.ccd.table(
                                   this.id=x,
                                   HTTK.data.list=HTTK.data.list,
                                   species.list=SPECIES.LIST,
                                   model.list=MODELS.LIST,
                                   reference.list=REFERENCE.LIST,
                                   param.list=param.list,
                                   units.list=units.list,
                                   all.ids=all.ids,
                                   RANDOM.SEED=RANDOM.SEED,
                                   which.quantiles=WHICH.QUANTILES,
                                   num.samples=NUM.SAMPLES
                                   )))

# Non-parallel version for testing on a single core:
#dashboard.list <- lapply(all.ids,
#                               function(x)
#                                 make.ccd.table(
#                                   this.id=x,
#                                   HTTK.data.list=HTTK.data.list,
#                                   species.list=SPECIES.LIST,
#                                   model.list=MODELS.LIST,
#                                   reference.list=REFERENCE.LIST,
#                                   param.list=param.list,
#                                   units.list=units.list,
#                                   all.ids=all.ids,
#                                   RANDOM.SEED=RANDOM.SEED,
#                                   which.quantiles=WHICH.QUANTILES,
#                                   num.samples=NUM.SAMPLES
#                                   ))

stopCluster(cl)
# Combine all the individual tables into a single table:
dashboard.table <- rbindlist(dashboard.list)

Css.units <- "uM"
output.date <- Sys.Date()

save(Css.units,httk.version,output.date,file="Dashboard-HTTK-stamp.RData")

# Convert to data.frame:
dashboard.table <- as.data.frame(dashboard.table)

write.table(
  dashboard.table,
  file=paste(
    "Dashboard-HTTK-CssunitsuM-noCvt.txt",sep=""),
  row.names=FALSE,
  quote=FALSE,
  sep="\t")

#
#
# LOAD INVIVOPKFIT PARAMETERS
#
#
ivpkfit <- httk::chem.invivo.PK.aggregate.data
colnames(ivpkfit)[colnames(ivpkfit)=="halflife.tkstats"] <- "Thalf"
colnames(ivpkfit)[colnames(ivpkfit)=="Css.tkstats"] <- "Css"
# Convert units from days to hours:
ivpkfit$Thalf <- signif(ivpkfit$Thalf/24,3)

for (this.parameter in c(
                          "Vdist",
                          "Fgutabs",
                          "kgutabs",
                          "Thalf",
                          "Css"))
{
  this.param.data <- subset(ivpkfit, !is.na(this.parameter))
  for (this.chem in unique(this.param.data$Chemical))
  {
    if (this.parameter == "Vdist") param.name <- "Vd"
    else if (this.parameter == "Thalf") param.name <- "TK.Half.Life"
    else if (this.parameter == "Fgutabs") param.name <- "Fsysbio"
    else param.name <- this.parameter
    
    for (this.species in tolower(subset(this.param.data, Chemical==this.chem)$Species))
    {
      ivpkfit.row <- which(ivpkfit$Chemical==this.chem &
                           tolower(ivpkfit$Species) == tolower(this.species))
      if (!is.na(ivpkfit[ivpkfit.row, this.parameter]))
      {
        dashboard.row <- dashboard.table$DTXSID==this.chem &
                    tolower(dashboard.table$Species) == tolower(this.species) &
                    tolower(dashboard.table$Parameter) == tolower(param.name)
        if (any(dashboard.row)) 
        {
          dashboard.row <- which(dashboard.row)
        } else {
          dashboard.row <- dim(dashboard.table)[1]+1
          dashboard.table[dashboard.row,"DTXSID"] <- this.chem
          dashboard.table[dashboard.row,"Species"] <- this.species
          dashboard.table[dashboard.row,"Parameter"] <- param.name
          if (param.name == "Vd") {
            dashboard.table[dashboard.row, "Units"] <- "L/kg"
          } else if (param.name == "TK.Half.Life") {
            dashboard.table[dashboard.row, "Units"] <- "hours"
          } else if (param.name == "Css") {
            dashboard.table[dashboard.row, "Units"] <- "mg/L"
          } else if (param.name == "kgutabs") {
            dashboard.table[dashboard.row, "Units"] <- "1/h"
          } else if (param.name == "Fsysbio") {
            dashboard.table[dashboard.row, "Units"] <- "fraction"
          }
        }
        for (this.ref in unique(dashboard.table[dashboard.row,"Reference"]))
        {
          if (!is.na(this.ref))
          {
            dashboard.row.ref <- which(dashboard.table$DTXSID==this.chem &
              tolower(dashboard.table$Species) == tolower(this.species) &
              tolower(dashboard.table$Parameter) == tolower(param.name) &
              dashboard.table$Reference == this.ref)
            dashboard.table[dashboard.row.ref,"Reference"] <- paste(
              this.ref,
              ivpkfit[ivpkfit.row,"Ref"])                                             
          } else if ("Ref" %in% colnames(ivpkfit))
            dashboard.table[dashboard.row,"Reference"] <-
            ivpkfit[ivpkfit.row,"Ref"]
          dashboard.table[dashboard.row,"Measured"] <- ivpkfit[ivpkfit.row,
                          this.parameter]
        }
      }
    }  
  }
}  


#
#
# Replace references with DOI:
#
#
dashboard.table[is.na(dashboard.table[,"Reference"]), 
                "Reference"] <- "temp"
dashboard.table[dashboard.table[,"Reference"]=="Wambaugh et al. (2018)", 
                "Reference"] <- "https://doi.org/10.1093/toxsci/kfy020"
dashboard.table[dashboard.table[,"Reference"]=="National Toxicology Program", 
                "Reference"] <- "https://doi.org/10.1038/s41597-020-0455-1"
dashboard.table[dashboard.table[,"Reference"]=="Sipes 2017", 
                "Reference"] <- "https://doi.org/10.1021/acs.est.7b00650"
dashboard.table[dashboard.table[,"Reference"]=="Wambaugh 2019", 
                "Reference"] <- "https://doi.org/10.1093/toxsci/kfz205"
dashboard.table[dashboard.table[,"Reference"]=="Wetmore 2013", 
                "Reference"] <- "https://doi.org/10.1093/toxsci/kft012"
dashboard.table[dashboard.table[,"Reference"]=="Lombardo 2018", 
                "Reference"] <- "https://doi.org/10.1124/dmd.118.082966"
dashboard.table[dashboard.table[,"Reference"]=="Paini 2020", 
                "Reference"] <- "https://data.europa.eu/89h/a2ff867f-db80-4acf-8e5c-e45502713bee"
dashboard.table[dashboard.table[,"Reference"]=="Wood 2017", 
                "Reference"] <- "https://doi.org/10.1124/dmd.117.077040"
dashboard.table[dashboard.table[,"Reference"]=="Honda 2019", 
                "Reference"] <- "https://doi.org/10.1371/journal.pone.0217564"
dashboard.table[dashboard.table[,"Reference"]=="Wetmore 2015", 
                "Reference"] <- "https://doi.org/10.1093/toxsci/kfv171"
dashboard.table[dashboard.table[,"Reference"]=="Wetmore 2012", 
                "Reference"] <- "https://doi.org/10.1093/toxsci/kfr254"
dashboard.table[dashboard.table[,"Reference"]=="Paixao 2012", 
                "Reference"] <- "https://doi.org/10.1016/j.ijpharm.2012.03.019"
dashboard.table[dashboard.table[,"Reference"]=="Tonnelier 2012", 
                "Reference"] <- "https://doi.org/10.1007/s00204-011-0768-0"
dashboard.table[dashboard.table[,"Reference"]=="Ito 2004", 
                "Reference"] <- "https://doi.org/10.1023/B:PHAM.0000026429.12114.7d"
dashboard.table[dashboard.table[,"Reference"]=="Dawson 2021", 
                "Reference"] <- "https://doi.org/10.1021/acs.est.0c06117"
dashboard.table[dashboard.table[,"Reference"]=="Obach 1999", 
                "Reference"] <- "Obach, R. S. (1999) Drug Metabolism and Disposition 27(11), 1350-9"
dashboard.table[dashboard.table[,"Reference"]=="Pearce 2017", 
                "Reference"] <- "https://doi.org/10.18637%2Fjss.v079.i04"
dashboard.table[dashboard.table[,"Reference"]=="Uchimura 2010", 
                "Reference"] <- "https://doi.org/10.1002/bdd.711"
dashboard.table[dashboard.table[,"Reference"]=="Gulden 2002", 
                "Reference"] <- "https://doi.org/10.1016/S0300-483X(02)00085-9"
dashboard.table[dashboard.table[,"Reference"]=="ECVAM", 
                "Reference"] <- "https://data.europa.eu/89h/a2ff867f-db80-4acf-8e5c-e45502713bee"
dashboard.table[dashboard.table[,"Reference"]=="Shibata 2002", 
                "Reference"] <- "https://doi.org/10.1124/dmd.30.8.892"
dashboard.table[dashboard.table[,"Reference"]=="McGinnity 2004", 
                "Reference"] <- "https://doi.org/10.1124/dmd.104.000026"
dashboard.table[dashboard.table[,"Reference"]=="Linakis 2020", 
                "Reference"] <- "https://doi.org/10.1038/s41370-020-0238-y"
dashboard.table[dashboard.table[,"Reference"]=="Lau2002", 
                "Reference"] <- "https://doi.org/10.1124/dmd.30.12.1446"
dashboard.table[dashboard.table[,"Reference"]=="Naritomi 2003", 
                "Reference"] <- "https://doi.org/10.1124/dmd.31.5.580"
dashboard.table[dashboard.table[,"Reference"]=="Brown 2007", 
                "Reference"] <- "https://doi.org/10.1124/dmd.106.011569"
dashboard.table[dashboard.table[,"Reference"]=="Ito/Riley", 
                "Reference"] <- "https://doi.org/10.1124/dmd.105.0042595"
dashboard.table[dashboard.table[,"Reference"]=="Sternbeck 2012", 
                "Reference"] <- "https://doi.org/10.3109/00498254.2012.669080"
dashboard.table[dashboard.table[,"Reference"]=="Pirovano 2016", 
                "Reference"] <- "https://doi.org/10.1016/j.etap.2016.01.017"
dashboard.table[dashboard.table[,"Reference"]=="Jones 2017", 
                "Reference"] <- "https://doi.org/10.1124/dmd.117.077396"
dashboard.table[dashboard.table[,"Reference"]=="temp", 
                "Reference"] <- NA

write.table(
  dashboard.table,
  file=paste(
    "Dashboard-HTTK-CssunitsuM.txt",sep=""),
  row.names=FALSE,
  quote=FALSE,
  sep="\t")


#
#
# CREATE FIGURE SHOWING CHANGE IN MONTE CARLO Css FROM PREVIOUS VERSION
#
#

# Columns:
# DTXSID: Chemical Identifier
#	Human.Clint, Dashboard field "In Vitro Intrinsic Hepatic Clearance"), uL/min/10^6 hepatocytes
# Human.Funbound.plasma, Dashboard field "Fraction Unbound in Human Plasma", unitless	
# Clint.Measured, not currently used, experimentally measured value
# Funbound.plasma.Measured, not currently used, experimentally measured value	
# Clint.Predicted, not currently used, in silico prediction from Sipes et al, (2016)
# Funbound.plasma.Predicted, not currently used, in silico prediction from Sipes et al, (2016)
# Vd, dashboard field "Volume of Distribution", L/kg
# Days.to.Steady.State, dashboard field "Days to Steady State", days	
# Half.Life, dashboard field "PK Half Life", hours
# Css.Med, not currently used, HTTK prediction of population median Css	
# Css.95, dashboard field "Human Steady-State Plasma Concentration", mg/L
# MW, not currently used, Molecular Weght, g/mol
#

prev.table$Species <- tolower(prev.table$Species)
tmp <- merge(subset(dashboard.table, Parameter=="Css" & 
                    Model=="3compartmentss" & 
                    Species=="human" & 
                    Percentile=="95%"),
             subset(prev.table, Parameter=="Css" & 
                    Model=="3compartmentss" & 
                    Species=="human" & 
                    Percentile=="95%"),
             all.x=TRUE, 
             by=c("DTXSID","Parameter","Model","Species","Percentile"))
tmp$Change <- tmp$Predicted.x/tmp$Predicted.y

scientific_10 <- function(x) {                                  
  out <- gsub("1e", "10^", scientific_format()(x))              
  out <- gsub("\\+","",out)                                     
  out <- gsub("10\\^01","10",out)                               
  out <- parse(text=gsub("10\\^00","1",out))                    
}  

Fig <- ggplot(tmp, aes(x=Change)) + 
         geom_histogram() + 
         scale_x_log10(label=scientific_10) +
         scale_y_log10(label=scientific_10) +
         ggtitle(paste0("httk v",httk.version," Change from Previous Version"))+
         ylab("Number of Chemicals") +
         xlab("Fold Change in calc_mc_css Prediction") +
         geom_vline(xintercept=1,linetype="dashed", color="blue", linewidth=2) +
         geom_vline(xintercept=0.1,linetype="dotted", color="blue", linewidth=1) +
         geom_vline(xintercept=10,linetype="dotted", color="blue", linewidth=1)
         
         
png("calc-mc-css-fold-change.png")         
print(Fig)
dev.off()

tmp <- tmp[,colnames(tmp)[c(1:5,7:8,12:13,16)]]
colnames(tmp) <- gsub("x","prev",colnames(tmp))
colnames(tmp) <- gsub("y","new",colnames(tmp))
write.table(
  tmp,
  file=paste(
    "Dashboard-HTTK-CssunitsmgpL-change.txt",sep=""),
  row.names=FALSE,
  quote=FALSE,
  sep="\t")
