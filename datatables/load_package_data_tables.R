# Get rid of anything in the workspace:
rm(list=ls()) 

SCRIPT.VERSION <- "feature/Jul2026"

## R Packages ##
library(readxl)
library(dplyr)
library(magrittr)
library(stringr)
library(ctxR)
library(collapse)
library(readr)

# Use Hui's chemical API:
chemical_api_server <- "https://dp.ulri.ul.org/chemical"

cat("Run register_ctx_api_key() with your API key:\n")
browser()

# Useful function from HTTK (don't want to load the whole package since we're 
# trying to build the package here)
# Eventually should point to ../httk/R:
source("../httk/R/add_chemtable.R")

substrRight <- function(x, n){
  substr(x, nchar(x)-n+1, nchar(x))
}

# Function to enforce a reasonable number of sig figs:
set.precision <- function(x, sig.figs=4)
{
  x <- as.data.frame(x)
  for (this.col in 1:(dim(x)[2]))
  {
    nona.x <- as.numeric(x[!is.na(as.numeric(x[,this.col])),this.col])
    if (length(nona.x)>0)
      if (any(is.numeric(nona.x)))
      {
        x[,this.col] <- signif(as.numeric(x[,this.col]),sig.figs)  
      }
  }
  return(x)
}

#
# Other useful functions to define:

get_cheminfo_from_search <- function(search_list)
{
  cheminfo <- ctxR::chemical_equal_batch(word_list=search_list)
  cheminfo <- subset(cheminfo, !is.na(searchValue))[,c("searchValue", "dtxsid", "casrn", "preferredName")]
  colnames(cheminfo) <- c("searchValue","DTXSID", "CAS", "Compound")
  return(cheminfo)
}

fix_ids <- function(input.table, 
                    search.col=NULL, 
                    cas.col="CAS", 
                    keep.all=FALSE,
                    add.cas = TRUE,
                    add.dtxsid=FALSE,
                    fix.names = FALSE,
                    name.col = "Compound")
{
  if (!(cas.col %in% colnames(input.table)))
  {
    if (add.cas) 
    {
      input.table[,cas.col] <- NA
      cat(paste("Adding column",cas.col,"to input.table.\n"))
    }
    else stop(paste("Column",cas.col,"not found in input.table."))
  }
  
  cat("Cleaning up chemical identifiers using API...\n")
  if (is.null(search.col)) search.col <- cas.col
  all.cas <- get_cheminfo_from_search(input.table[,search.col])
  mismatch <- subset(input.table,
                     !(input.table[,cas.col] %in% all.cas$CAS) |
                       is.na(input.table[,cas.col]))[,search.col]
  output.table <- input.table
  if (length(mismatch)>0)
  {
    cat(length(mismatch), "unique CAS that do not match what API gives. Attempting to replace with valid CAS...\n")
    for (this.search in mismatch)
    {
      if (this.search %in% all.cas$searchValue)
      {
        this.info <- subset(all.cas, searchValue == this.search)[1,]
        if ("DTXSID" %in% colnames(output.table))
          output.table[output.table[,search.col] %in% this.search,"DTXSID"] <- this.info$DTXSID
        output.table[output.table[,search.col] %in% this.search,cas.col] <- this.info$CAS
      }
    }
  }
  if (add.dtxsid)  {
    cat("Adding DTXSID column...\n")
    output.table <- merge(output.table, all.cas[,c("searchValue","DTXSID")], 
                          by.x=search.col, by.y="searchValue", all.x=TRUE)
    colnames(output.table)[ncol(output.table)] <- "DTXSID"
  }
  if (fix.names)  {
    cat("Fixing names...\n")
    output.table <- merge(output.table, all.cas[,c("searchValue","Compound")], 
                          by.x=search.col, by.y="searchValue", all.x=TRUE)
    output.table <- output.table[,!(colnames(output.table) %in% name.col)]
    colnames(output.table)[ncol(output.table)] <- name.col
  }
  if (!keep.all)
  {
    output.table <- subset(output.table, 
                           output.table[,cas.col] %in% all.cas$CAS &
                           !duplicated(output.table)
                           )
    if (nrow(output.table) < nrow(input.table))
      cat(nrow(input.table) - nrow(output.table), "records removed due to CAS mismatch.\n")
  }
  rows <- nrow(output.table) 
  if (!keep.all)
  {
    output.table <- subset(output.table, !is.na(output.table[,cas.col]))
    if (rows > nrow(output.table))
        cat(rows - nrow(output.table), "records removed for missing CAS.\n")
  }

  return(output.table)
}

#
# CREATE TABLES physiology.data and tissue.data
#
PKandTISSUEDATAFILE <- "pkdata.xlsx"

physiology.data <- set.precision(read_excel(PKandTISSUEDATAFILE,
  sheet="Basic PK"))[1:18,]
# Write to text so Git can track changes:
write.table(physiology.data,
  file="Basic-Physiology.txt",
  row.names=F,
  sep="\t")
  
flowdata <- set.precision(read_excel(PKandTISSUEDATAFILE,
  sheet="Flows",
  skip=1))[1:19,]
write.table(flowdata,
  file="Tissue-Flows.txt",
  row.names=F,
  sep="\t")

densitydata <- set.precision(read_excel(PKandTISSUEDATAFILE,
  sheet="Human Density"))[1:29,1:3]
write.table(densitydata,
  file="Tissue-Density.txt",
  row.names=F,
  sep="\t")
  
percentBWdata <- set.precision(read_excel(PKandTISSUEDATAFILE,
  sheet="Percent BW",
  skip=2)[1:20,])
write.table(percentBWdata,
  file="Tissue-PercentBW.txt",
  row.names=F,
  sep="\t")
  
tissuevolflowdata <- set.precision(read_excel(PKandTISSUEDATAFILE,
  sheet="VolumeFlow"))
tissuevolflowdata <- subset(tissuevolflowdata,Species!="")[,c(
  "Tissue",
  "Species",
  "Volume (L/kg)",
  "Reference...4",
  "Blood Flow (ml/min/kg^(3/4))",
  "Reference...6")]
colnames(tissuevolflowdata) <- c(
  "Tissue",
  "Species",
  "Vol (L/kg)",
  "Vol Reference",
  "Flow (mL/min/kg^(3/4))",
  "Flow Reference")
for (this.col in c("Vol (L/kg)","Flow (mL/min/kg^(3/4))")) 
  tissuevolflowdata[,this.col] <- as.numeric(tissuevolflowdata[,this.col])
# Write to text so Git can track changes:
write.table(tissuevolflowdata,
  file="Tissue-Volumes-Flows.txt",
  row.names=F,
  sep="\t")
  
tissuecompdata <- set.precision(as.data.frame(read_excel(PKandTISSUEDATAFILE,
  sheet="TissueComp",
  skip=1)))
tissuecompdata <- subset(tissuecompdata,Species!="")
tissuecompdata <- subset(tissuecompdata,!is.na(Cells))
colnames(tissuecompdata) <- c(
  "Tissue",
  "Species",
  "Reference",
  "Fcell",
  "Fint",
  "FWc",
  "FLc",
  "FPc",
  "Fn_Lc",
  "Fn_PLc"
  ,"Fa_PLc"
  ,"pH")
for (this.col in c(
  "Fcell",
  "Fint",
  "FWc",
  "FLc",
  "FPc",
  "Fn_Lc",
  "Fn_PLc",
  "Fa_PLc",
  "pH")) 
  tissuecompdata[,this.col] <- signif(as.numeric(tissuecompdata[,this.col]),4)
# Add tissue densities:
tissuecompdata <- merge(tissuecompdata,densitydata[,1:2],by="Tissue",all.x=TRUE)
# Write to text so Git can track changes:
write.table(tissuecompdata,
  file="Tissue-Composition.txt",
  row.names=F,
  sep="\t")
  
tissuedata1 <- pivot(tissuecompdata,
                     ids=c("Tissue","Species","Reference"))
tissuedata2 <- pivot(tissuevolflowdata[,
                                       c("Tissue",
                                         "Species",
                                         "Vol (L/kg)",
                                         "Vol Reference")],
                     ids=c("Tissue","Species","Vol Reference"))  
colnames(tissuedata2)[3] <- "Reference"
tissuedata3 <- pivot(tissuevolflowdata[,
                                       c("Tissue",
                                         "Species",
                                         "Flow (mL/min/kg^(3/4))",
                                         "Flow Reference")],
                     ids=c("Tissue","Species","Flow Reference"))  
colnames(tissuedata3)[3] <- "Reference"
tissue.data <- rbind(tissuedata1,tissuedata2,tissuedata3)      
tissue.data$Tissue <- tolower(tissue.data$Tissue)
for (this.tissue in tolower(unique(densitydata$Tissue)))
  if (this.tissue %in% tissue.data$Tissue)
    tissue.data[tissue.data$variable=="Density (g/cm^3)" &
      tissue.data$Tissue==this.tissue,"Reference"] <-
      densitydata[tolower(densitydata$Tissue)==this.tissue,"Reference"]
      
write.table(tissue.data,
  file="Tissue-data.txt",
  row.names=F,
  sep="\t")

#
# END TABLES physiology.data and tissue.data
#




#
# CREATE TABLE chem.physical_and_invitro.data 
#

cat("\nLoading HTTK data from Wetmore 2012, 2013, 2015\n")
#Table CLint units are uL/min/10^6 cells:
Wetmore.tables <- as.data.frame(read_excel("PublishedRawDataTables.xlsx",skip=2))
colnames(Wetmore.tables) <- c("Compound","CAS","Reference","Species","Clint.1","pValue.1","Clint.10","pValue.10","Fub.1","Fub.10")
Wetmore.tables[Wetmore.tables[,"pValue.1"]=="< 0.0001","pValue.1"] <- "0.00009" 
Wetmore.tables[is.na(Wetmore.tables[,"pValue.10"]),"pValue.10"] <- 1
Wetmore.tables[Wetmore.tables[,"pValue.10"]=="< 0.0001","pValue.10"] <- "0.00009"
Wetmore.tables[,"pValue.10"] <- as.numeric(Wetmore.tables[,"pValue.10"])
Wetmore.tables[,"pValue.1"] <- as.numeric(Wetmore.tables[,"pValue.1"])
#Wetmore 2012 CAS for pyrithobac and not the pyrithobac salt used in ToxCast:
Wetmore.tables[Wetmore.tables$CAS=="123342-93-8","CAS"] <- "123343-16-8"
Wetmore.tables[is.na(Wetmore.tables[,"Fub.10"]),"Fub.10"] <- 0
Wetmore.tables[Wetmore.tables$Fub.10=="","Fub.10"] <- 0
Wetmore.tables <- set.precision(Wetmore.tables)
# Correct this CAS number:
Wetmore.tables[Wetmore.tables$Compound=="Tridemorph","CAS"] <- "24602-86-6"
Wetmore.tables <- fix_ids(Wetmore.tables)
chem.physical_and_invitro.data <- add_chemtable(Wetmore.tables, data.list=list(
               Reference="Reference",
               CAS="CAS",
               Compound="Compound",
               Species="Species",
               Clint="Clint.1",
               Clint.pvalue="pValue.1",
               Funbound.plasma="Fub.10"))
               
# overwrite 0 bpa value            
rat.bpa <- subset(Wetmore.tables,CAS == '80-05-7' & Species=='Rat')
chem.physical_and_invitro.data <- add_chemtable(rat.bpa, current.table=chem.physical_and_invitro.data,
               data.list=list(
               Reference="Reference",
               CAS="CAS",
               Compound="Compound",
               Species="Species",
               Clint="Clint.10",
               Clint.pvalue="pValue.10"),
               overwrite=TRUE)                  

WetmorePhaseII.fup.table <- read.table("Wetmore2015.fup.table.txt",
  stringsAsFactors=F,
  fill=T,
  header=T,
  sep="\t",
  quote = "",
  comment.char = "")
WetmorePhaseII.fup.table$X10.mM[WetmorePhaseII.fup.table$X10.mM>100] <- 100
WetmorePhaseII.fup.table$X10.mM <- as.numeric(WetmorePhaseII.fup.table$X10.mM)/100
#There were a couple of salts in this data set, let's replicate them as acids:
salt <- subset(WetmorePhaseII.fup.table,CAS=="2795-39-3")
salt$CAS <- "1763-23-1"
salt$Name <- "Perfluorooctanesulfonic acid"
WetmorePhaseII.fup.table <- rbind(WetmorePhaseII.fup.table,salt)
salt <- subset(WetmorePhaseII.fup.table,CAS=="29420-49-3")
salt$CAS <- "375-73-5"
salt$Name <- "Perfluorobutanesulfonic acid"
WetmorePhaseII.fup.table <- rbind(WetmorePhaseII.fup.table,salt)
salt <- subset(WetmorePhaseII.fup.table,CAS=="2795-39-3")
salt$CAS <- "3825-26-1"
salt$Name <- "Perfluorooctanoic acid"
WetmorePhaseII.fup.table <- rbind(WetmorePhaseII.fup.table,salt)
salt <- subset(WetmorePhaseII.fup.table,CAS=="3871-99-6")
salt$CAS <- "355-46-4"
salt$Name <- "Perfluorohexanesulfonic acid"
WetmorePhaseII.fup.table <- rbind(WetmorePhaseII.fup.table,salt)
WetmorePhaseII.fup.table[WetmorePhaseII.fup.table$Name=="Tridemorph","CAS"] <- "24602-86-6"
WetmorePhaseII.fup.table <- fix_ids(WetmorePhaseII.fup.table, 
#                                    search.col="Name", 
                                    cas.col="CAS")
chem.physical_and_invitro.data <- add_chemtable(WetmorePhaseII.fup.table,
               species="Human",
               reference="Wetmore 2015",
               current.table=chem.physical_and_invitro.data,
               data.list=list(
                 CAS="CAS",
                 Compound="Name",
                 Funbound.plasma="X10.mM"),overwrite=TRUE)
                 
WetmorePhaseII.clint.table <- read.table("Wetmore2015.clint.table.txt",
  stringsAsFactors=F,
  fill=T,
  header=T,
  sep="\t",
  quote = "",
  comment.char = "")
WetmorePhaseII.clint.table <- subset(WetmorePhaseII.clint.table,Conc.=="1 uM")
WetmorePhaseII.clint.table[,"P.value"] <-as.numeric(gsub("< ","",WetmorePhaseII.clint.table[,"P.value"]))
WetmorePhaseII.clint.table[,"Adj.Cl"] <-as.numeric(WetmorePhaseII.clint.table[,"Adj.Cl"])
#There were a couple of salts in this data set, let's replicate them as acids:
salt <- subset(WetmorePhaseII.clint.table,CAS=="2795-39-3")
salt$CAS <- "1763-23-1"
salt$Name <- "Perfluorooctanesulfonic acid"
WetmorePhaseII.clint.table <- rbind(WetmorePhaseII.clint.table,salt)
salt <- subset(WetmorePhaseII.clint.table,CAS=="29420-49-3")
salt$CAS <- "375-73-5"
salt$Name <- "Perfluorobutanesulfonic acid"
WetmorePhaseII.clint.table <- rbind(WetmorePhaseII.clint.table,salt)
salt <- subset(WetmorePhaseII.clint.table,CAS=="2795-39-3")
salt$CAS <- "3825-26-1"
salt$Name <- "Perfluorooctanoic acid"
WetmorePhaseII.clint.table <- rbind(WetmorePhaseII.clint.table,salt)
salt <- subset(WetmorePhaseII.clint.table,CAS=="3871-99-6")
salt$CAS <- "355-46-4"
salt$Name <- "Perfluorohexanesulfonic acid"
WetmorePhaseII.clint.table <- rbind(WetmorePhaseII.clint.table,salt)
WetmorePhaseII.clint.table[WetmorePhaseII.clint.table$Name=="Tridemorph","CAS"] <- "24602-86-6"
WetmorePhaseII.clint.table <- fix_ids(WetmorePhaseII.clint.table, 
                            #        search.col="Name", 
                                    cas.col="CAS")
chem.physical_and_invitro.data <- add_chemtable(WetmorePhaseII.clint.table,                                        
               species="Human",
               reference="Wetmore 2015",
               current.table=chem.physical_and_invitro.data,
               data.list=list(
                 CAS="CAS",
                 Compound="Name",
                 Clint="Adj.Cl",
                 Clint.pvalue="P.value"))                 


cat("\nLoading HTTK data from Obach 1999\n")

Obach.table <- set.precision(read_excel("Obach1999.xlsx",skip=1))[1:29,]
Obach.table <- fix_ids(Obach.table, search.col="Compound", cas.col="CAS")

chem.physical_and_invitro.data <- add_chemtable(Obach.table, 
               current.table=chem.physical_and_invitro.data, 
               species="Human",
               reference="Obach 1999",
               data.list=list(
                 CAS="CAS",
                 Compound="Compound",
                 Rblood2plasma="Blood-to-Plasma Ratio",
                 Funbound.plasma="Fraction Unbound in Plasma"))

cat("\nLoading HTTK data from Shibata 2002\n")

# Table Clint units for pooled hepatocytes (lot 70 and 73) are ml/min/10^9 cells
# conversion factor is x 1000 ml -> ul and x 1/1000 10^9 to 10^6 cells, so no conversion necessary
Shibata2002.table <- set.precision(read_excel("Shibata2002.xlsx"))[-1,]
chem.physical_and_invitro.data <- add_chemtable(Shibata2002.table, 
               current.table=chem.physical_and_invitro.data,
               species="Human",
               reference="Shibata 2002",
               data.list=list(
                 CAS="CASRN",
                 Compound="compound",
                 Clint="CLint, in vitro, 70+73",
                 Funbound.plasma="fu",
                 Rblood2plasma="RB"))


cat("\nLoading HTTK data from Lau 2002\n")

#Table CLint units are uL/min/10^6 cells:
Lau2002.table <- set.precision(read_excel("Lau2002.xlsx"))[-1,]
Lau2002.table <- fix_ids(Lau2002.table, search.col="Compound", cas.col="CAS")
chem.physical_and_invitro.data <- add_chemtable(Lau2002.table, 
               current.table=chem.physical_and_invitro.data, 
               species="Human", 
               reference="Lau 2002",
               data.list = list(CAS="CAS",
                 Compound="Compound",
                 Clint="In Vitro Clearance"))

cat("\nLoading HTTK data from Naritomi 2003\n")

#Table CLint units are uL/min/10^6 cells:
Naritomi.table <- set.precision(read_excel("Naritomi2003.xlsx",skip=1)[1:18,])
Naritomi.table <- fix_ids(Naritomi.table, search.col="Compound", cas.col="CAS")
chem.physical_and_invitro.data <- add_chemtable(Naritomi.table, 
               current.table=chem.physical_and_invitro.data, 
               reference="Naritomi 2003",
               data.list = list(CAS="CAS",
                 Compound="Compound",
                 Species="Species",
                 Clint="Clint,invitro (ul/min/10^6 cells)",
                 Funbound.plasma="fp",
                 Rblood2plasma="Rb",
                 Foral="Fa"))

cat("\nLoading HTTK data from McGinnity2004\n")

#Table CLint units are uL/min/10^6 cells:
McGinnity.table <- as.data.frame(read_excel("McGinnity2004.xlsx"))[-1,]
McGinnity.table[McGinnity.table[,"Human Hepatic Clint"]=="<1.0","Human Hepatic Clint"]<-0
McGinnity.table <- set.precision(McGinnity.table)
McGinnity.table <- fix_ids(McGinnity.table, search.col="Compound", cas.col="CASRN")
chem.physical_and_invitro.data <- add_chemtable(McGinnity.table,
               current.table=chem.physical_and_invitro.data,
               reference="McGinnity 2004", species="Human",
               data.list=list(CAS="CASRN",
                 Compound="Compound",
                 Clint="Human Hepatic Clint"))

cat("\nLoading HTTK data from Ito 2004\n")

#Table CLint units are uL/min/10^6 cells:
Ito.table <- as.data.frame(read_excel("Ito2004.xlsx"))
# Let's interpret "not determined" as no measurement instead of 0
Ito.table[Ito.table[,"Clint (hepatocyte)"]=="ND","Clint (hepatocyte)"]<-NA
Ito.table <- set.precision(Ito.table)
Ito.table <- fix_ids(Ito.table, cas.col="CAS",
                     fix.names=TRUE, keep.all=TRUE, name.col="Compound")
Ito.table <- fix_ids(Ito.table, search.col="Compound", cas.col="CAS")
chem.physical_and_invitro.data <- add_chemtable(Ito.table,
               current.table=chem.physical_and_invitro.data,
               reference="Ito 2004", 
               species="Human",
               data.list=list(CAS="CAS",
                 Compound="Compound",
                 Clint="Clint (hepatocyte)",
                 Funbound.plasma="fub"))

cat("\nLoading phys-chem data from Schmitt 2008\n")

Schmitt.table <- set.precision(read_excel("Schmitt2008-41817.xlsx"))
chem.physical_and_invitro.data <- add_chemtable(Schmitt.table,
               current.table=chem.physical_and_invitro.data,
               reference="Schmitt 2008", 
               species="Human",
               data.list=list(CAS="CAS",
                 Compound="Compound",
                 logMA="logMA",
                 Funbound.plasma="Fub"))

cat("\nLoading HTTK data from Lombardo 2018\n")

Obach2018.table <- as.data.frame(read_excel(
  "Lombardo2018-Supplemental_82966_revised_corrected.xlsx",
  skip=8))
# Get rid of non-numeric fu values:
Obach2018.table$fu <- signif(as.numeric(Obach2018.table[,
  "fraction unbound \r\nin plasma (fu)"]),4)
Obach2018.table <- subset(Obach2018.table,!is.na(fu))
Obach2018.table <- fix_ids(Obach2018.table, #search.col = "Name",
                           cas.col="CAS #",keep.all=TRUE,fix.names=TRUE,
                           name.col="Name")
Obach2018.table <- fix_ids(Obach2018.table, search.col = "Name",
                           cas.col="CAS #")
chem.physical_and_invitro.data <- add_chemtable(Obach2018.table,
               species="Human",
               reference="Lombardo 2018",
               current.table=chem.physical_and_invitro.data,
               data.list=list(
                 CAS="CAS #",
                 Compound="Name",
                 Funbound.plasma="fu"))

cat("\nLoading HTTK data from Uchimura 2010 (needs to be done before TNO for correct Rb2p reference)\n")

rb <- set.precision(read_excel('Uchimura 2010 cas.xlsx'))
rb <- fix_ids(rb, search.col="Name", cas.col="cas")
chem.physical_and_invitro.data <- add_chemtable(rb,
  current.table=chem.physical_and_invitro.data,
  data.list=list(
    Compound='Name',
    Rblood2plasma='Human.Rb2p',
    Funbound.plasma='Human.fup',
    CAS='cas'),
  species='Human',
  reference='Uchimura 2010',
  overwrite=FALSE)
rb <- subset(rb,!is.na(Rat.Rb2p))
chem.physical_and_invitro.data <- add_chemtable(rb,
  current.table=chem.physical_and_invitro.data,
  data.list=list(
    Compound='Name',
    Rblood2plasma='Rat.Rb2p',
    Funbound.plasma='Rat.fup',
    CAS='cas'),
  species='Rat',
  reference='Uchimura 2010',
  overwrite=FALSE)

cat("\nLoading HTTK data from TNO\n")

#Table CLint units are L/h/10^6 hepatocytes
TNO.table <- as.data.frame(read_excel("HT-PBPK compounds-122216.xlsx"))
TNO.table <- subset(TNO.table,TNO.table$Source!="")
# Remove microsome clearances:
TNO.table[TNO.table[,"...14"] %in% "mic", "CLint,h"] <- NA
# Convert to uL/min/10^6 hepatocyutes
TNO.table[TNO.table[,"...14"] %in% "hep", "CLint,h"] <-
  as.numeric(as.numeric(TNO.table[TNO.table[,"...14"] %in% "hep", "CLint,h"]))*1000000/60
# Set source to reference where available:
TNO.table[!is.na(TNO.table[,"References"]),"Source"] <-
  TNO.table[!is.na(TNO.table[,"References"]),"References"]
# We already have primary source for EPA/Hamner:
TNO.table <- subset(TNO.table, Source != "EPA/Hamner")
# Clean up fup values:
TNO.table$fup <- sapply(TNO.table$fup, 
                        function(x) signif(as.numeric(strsplit(x," ")[[1]][1]),4))
TNO.table <- fix_ids(TNO.table, search.col="Compound name", cas.col="CAS #")
chem.physical_and_invitro.data <- add_chemtable(TNO.table,
               species="Human",
               current.table=chem.physical_and_invitro.data,
               reference="Wambaugh 2018",
               data.list=list(
                 CAS="CAS #",
                 Compound="Compound name",
                 Funbound.plasma="fup",
                 Rblood2plasma="Rbp",
                 Clint="CLint,h"
                 ))

cat("\nLoading HTTK data from Tonnelier 2012\n")

#Table CLint units are uL/min/10^6 cells:
# For Rotroff data they average 1 and 10 uM, but then you get the same numbers
Tonnelier.table <- as.data.frame(read_excel("Tonnelier-2012.xlsx"))
# Dashboard prefers different CAS:
Tonnelier.table$CAS <- sapply(Tonnelier.table$CAS,function(x) substr(x,regexpr("[^0]",x),nchar(x)))
# Clarify Compound name:
Tonnelier.table[Tonnelier.table$Name == "MGK","Name"] <- "MGK 264"
Tonnelier.table <- fix_ids(Tonnelier.table, cas.col="CAS", keep.all=TRUE,
                           fix.names=TRUE, name.col="Name")
Tonnelier.table <- fix_ids(Tonnelier.table, search.col="Name", cas.col="CAS")
Tonnelier.table <- set.precision(Tonnelier.table)
chem.physical_and_invitro.data <- add_chemtable(Tonnelier.table,
               species="Human",
               reference="Tonnelier 2012",
               current.table=chem.physical_and_invitro.data,
               data.list=list(
                 CAS="CAS",
                 Compound="Name",
                 Clint="CLint (HEP) (**)",
                 Funbound.plasma="Fu",
                 logP="log KOW",
                 MW="MW (g/mol)"))

cat("\nLoading HTTK data from Paixao 2012\n")

Paixao2012.table2 <- set.precision(read_excel("Paixao-2012.xlsx",sheet=1))
Paixao2012.table2$fup <- 1-Paixao2012.table2$fp
Paixao2012.table2 <- fix_ids(Paixao2012.table2, search.col="Drug", cas.col="CAS")

chem.physical_and_invitro.data <- add_chemtable(Paixao2012.table2,                             
               species="Human",
               reference="Paixao 2012",
               current.table=chem.physical_and_invitro.data,
               data.list=list(
                 CAS="CAS",
                 Compound="Drug",
                 Funbound.plasma="fup",
                 Rblood2plasma="Rb",
                 Foral="Fabs"))
# Table clint are units of L/h
# 107 x 106 cell g-1 liver (Wilson et al., 2003) and it was also assumed that liver weighed
# 20 g kg-1 of body weight.                 
Paixao2012.table3 <- set.precision(read_excel("Paixao-2012.xlsx",sheet=2,skip=1))
Paixao2012.table3$In.Vitro.Clint..uL.min.106hep <- 
  Paixao2012.table3[,"In vitro Clint (L/h)"]/1000/70/20/107*60
Paixao2012.table3 <- fix_ids(Paixao2012.table3, 
                             search.col="...2",
                             cas.col="...1")
chem.physical_and_invitro.data <- add_chemtable(Paixao2012.table3,                             
               species="Human",
               reference="Paixao 2012",
               current.table=chem.physical_and_invitro.data,
               data.list=list(
                 CAS="...1",
                 Compound="...2",
                 Clint="In.Vitro.Clint..uL.min.106hep"))
                 
Paixao2012.table4 <- set.precision(read_excel("Paixao-2012.xlsx",sheet=3,skip=1))
# Table clint are units of L/h
# 107 x 106 cell g-1 liver (Wilson et al., 2003) and it was also assumed that liver weighed
# 20 g kg-1 of body weight.                 
Paixao2012.table4$In.Vitro.Clint..uL.min.106hep <- 
Paixao2012.table4[,"In vitro Clint (L h-1)"]/1000/70/20/107*60
Paxiao2012.table4 <- fix_ids(Paixao2012.table4, search.col="Drug")
chem.physical_and_invitro.data <- add_chemtable(Paixao2012.table4,                             
               species="Human",
               reference="Paixao 2012",
               current.table=chem.physical_and_invitro.data,
               data.list=list(
                 CAS="CAS",
                 Compound="Drug",
                 Clint="In.Vitro.Clint..uL.min.106hep"))


cat("\nLoading membrane affinity data from Endo 2011\n")
MA.data <- set.precision(read_excel("Endo-2011.xlsx"))
MA.data$Compound <- gsub("\\(p-methylbenzyl\\)","p-methylbenzyl-",MA.data$Compound)
MA.data <- fix_ids(MA.data, cas.col="CAS-RN", keep.all=TRUE, fix.names=TRUE)
MA.data <- fix_ids(MA.data, search.col="Compound", cas.col="CAS-RN")
colnames(MA.data)[colnames(MA.data) %in% "CAS-RN"] <- "CASRN"
# Calculate the mean for each chemical:
MA.data <- MA.data %>% dplyr::group_by(Compound, CASRN) %>%
  summarize(Klipw.mean = mean(Klipw, na.rm=TRUE))
chem.physical_and_invitro.data <- add_chemtable(MA.data,                             
               species="Human",
               reference="Endo 2011",
               current.table=chem.physical_and_invitro.data,
               data.list=list(
                 CAS="CASRN",
                 Compound="Compound",
                 logMA="Klipw.mean"))

cat("\nLoading HTTK data from Pirovano 2016\n")

pirovano2016 <- set.precision(read_excel('Pirovano-2016.xlsx'))
pirovano2016[pirovano2016$Compound == "MGK","Compound"] <- "MGK 264"
pirovano2016 <- fix_ids(pirovano2016, search.col="Compound", cas.col="CAS")
chem.physical_and_invitro.data <- add_chemtable(
  pirovano2016,
  current.table=chem.physical_and_invitro.data,
  data.list=list(
    Compound='Compound',
    CAS='CAS',
    Clint='clint'),
  species='Human',
  reference='Pirovano 2016',
  overwrite=FALSE)
# Overwrite the data for caffeine:
caf.cl <- subset(pirovano2016,CAS =='58-08-2')
chem.physical_and_invitro.data <- add_chemtable(caf.cl,
  current.table=chem.physical_and_invitro.data,
  data.list=list(
    Compound='Compound',
    CAS='CAS',
    Clint='clint'),
  species='Human',
  reference='Pirovano 2016',
  overwrite=TRUE)
  
cat("\nLoading HTTK data from Gulden 2002\n")
  
fub <- set.precision(read_excel('Gulden 2002.xlsx')) 
chem.physical_and_invitro.data <- add_chemtable(fub,
  current.table=chem.physical_and_invitro.data,
  data.list=list(
    Compound='Compound',
    Funbound.plasma='fup',
    CAS='CAS',
    MW='MW'),
  species='Human',
  reference='Gulden 2002',
  overwrite=FALSE)
  

cat("\nLoading HTTK data from Brown 2007\n")

brown <- set.precision(read_excel('Brown 2007.xlsx'))
chem.physical_and_invitro.data <- add_chemtable(brown,
  current.table=chem.physical_and_invitro.data,
  data.list=list(
    Compound='Compound',
    Clint='Clint',
    CAS='CAS'),
  species='Human',
  reference='Brown 2007',
  overwrite=TRUE)

  
cat("\nLoading HTTK data from Jones 2017\n")

#Add Clint data
jones <- set.precision(read_excel('Jones 2017 human in vitro clearance.xlsx',1))
jones <- jones[3:12,1:3]
colnames(jones) <- c('CAS','Compound','Clint')
chem.physical_and_invitro.data <- 
  add_chemtable(jones,
    current.table=chem.physical_and_invitro.data,
    data.list=list(
      Compound='Compound',
      CAS='CAS',
      Clint='Clint'),
    species='Human',
    reference='Jones 2017',
    overwrite=TRUE)

cat("\nLoading HTTK data from Wood 2017\n")

wood.rat <- set.precision(read_excel('Wood_2017_Rat_Clint_CLh.xlsx',1))
wood.rat <- subset(wood.rat,!is.na("Clint (uL/min/10^6 cells)") & 
  Name != 'FK079') # No CAS for FK079
wood.human <- set.precision(read_excel('Wood 2017 Human Clint and CLh.xlsx',1))
wood.human <- subset(wood.human,!is.na("Clint (uL/min/10^6 cells)"))
wood.human <- fix_ids(wood.human, search.col="Name")
wood.rat <- fix_ids(wood.rat,cas.col="CASRN", search.col="Name")
chem.physical_and_invitro.data <- add_chemtable(
  wood.human,
  current.table=chem.physical_and_invitro.data,
  data.list=list(
    Compound='Name',
    CAS='CAS',
    Funbound.plasma='fup',
    Clint="Clint (uL/min/10^6 cells)"),
  species='Human',
  reference='Wood 2017',
  overwrite=TRUE)
chem.physical_and_invitro.data <- add_chemtable(
  wood.rat,
  current.table=chem.physical_and_invitro.data,
  data.list=list(
    Compound='Name',
    CAS='CASRN',
    Funbound.plasma='fup',
    Clint="Clint (uL/min/10^6 cells)"),
  species='Rat',
  reference='Wood 2017',
  overwrite=TRUE)

cat("\nLoading HTTK data from Sternbeck 2012\n")
sternbeck <- set.precision(read_excel('Sternbeck Human Clearance.xlsx',1))
sternbeck <- fix_ids(sternbeck,cas.col="CAS", search.col="Name")

#Add only 2 compounds with clint and fup, overwrite all Rb2p but paixao
paixaorb2p <- chem.physical_and_invitro.data$invitrotk |> 
  left_join(chem.physical_and_invitro.data$refs, by=c("ref_id_fk"="ref_id")) |> 
  left_join(chem.physical_and_invitro.data$chemicals, by=c("chem_id_fk"="chem_id")) |> 
  filter(reference == "Paixao 2012" & parameter=="Rblood2plasma")
paixaorb2p <- unlist(paixaorb2p$CASRN)
chem.physical_and_invitro.data <- 
  add_chemtable(subset(sternbeck,
    Name %in% c('Etodolac','Bufuralol')),
    current.table=chem.physical_and_invitro.data,
    data.list=list(
      Compound='Name',
      CAS='CAS',
      Funbound.plasma='fup',
      Clint='Clint'),
    species='Human',
    reference='Sternbeck 2012',
    overwrite=TRUE)
chem.physical_and_invitro.data <- 
  add_chemtable(subset(sternbeck, !CAS %in% paixaorb2p),
  current.table=chem.physical_and_invitro.data,
  data.list=list(
    Compound='Name',
    CAS='CAS',
    Rblood2plasma='Rb'),
  species='Human',
  reference='Sternbeck 2012',
  overwrite=TRUE)

cat("\nLoading partition coefficient data from Pearce 2017\n")
# Load Fup and logMA from Pearce 2017 partition coefficient analysis:
pc.data.raw <- set.precision(read_excel('PC_Data.xlsx'))
pc.data.raw <- fix_ids(pc.data.raw, cas.col="CAS", keep.all=TRUE, fix.names = TRUE,
                       name.col="Drug")
pc.data.raw <- fix_ids(pc.data.raw, search.col="Drug", cas.col="CAS")
#pc.data.table <- subset(pc.data.raw,tolower(Species)=='rat')
pc.data.table <- pc.data.raw
pc.data.table[which(pc.data.table[,'CAS'] %in% c(
  '10457-90-6','5786-21-0','17617-23-1','69-23-8','2898-12-6','57562-99-9',
  '59-99-4','2955-38-6','155-97-5','41903-57-5','58-55-9','77-32-7','59-05-2',
  '60-54-8')),
  'fu'] <- NA
# Take mean of distinct fup values for each species
pc.data.table <- pc.data.table %>% 
  dplyr::group_by(Drug, CAS, Species) %>%
  summarise(across(c(fu, logMA), \(x) mean(x, na.rm = TRUE)))
pc.data.table <- set.precision(pc.data.table)

chem.physical_and_invitro.data <- add_chemtable(
  pc.data.table,
  current.table=chem.physical_and_invitro.data,
  data.list=list(
    Compound='Drug',
    CAS='CAS',
    Funbound.plasma='fu',
    Species='Species',
    logMA='logMA'
    ),
  reference='Pearce 2017',
  overwrite=TRUE)

pc.data <- pc.data.raw[,c('CAS','Drug','Tissue','Species','fu','A/B/N','LogP','Exp_PC')]
colnames(pc.data)[colnames(pc.data)=="A/B/N"] <- "A.B.N"
write.csv(pc.data,"Pearce2017-PC-data.txt",row.names=FALSE)

cat("\nLoading Rat HTTK data from Wetmore 2013\n")
load("Honda2019/wetmore_fup.RData") #Some where rat fups were inappropriately truncated
wetmore.fup <- set.precision(wetmore.fup)
wetmore.fup <- fix_ids(wetmore.fup, cas.col="casrn")
chem.physical_and_invitro.data <- add_chemtable(
  wetmore.fup,
  current.table=chem.physical_and_invitro.data,
  data.list=list(CAS="casrn",
                 Funbound.plasma="fup"),
  reference="Wetmore 2013",
  species="Rat",
  overwrite=TRUE)

cat("\nLoading Rat HTTK data from Honda 2019\n")
# New chemicals:
load("Honda2019/full_new_rat_04Dec2018.RData")
full.new.rat <- set.precision(full.new.rat)
full.new.rat <- subset(full.new.rat, use_fup==1 | use_clint==1)

# only use the clints that greg identified as good:
full.new.rat <- fix_ids(full.new.rat, cas.col="casrn", search.col="DSSTox_Substance_Id")
chem.physical_and_invitro.data <- add_chemtable(
  subset(full.new.rat, use_clint == 1),
  current.table=chem.physical_and_invitro.data,
  data.list=list(CAS="casrn",
    DTXSID="DSSTox_Substance_Id",
    Clint="clearance",
    Compound = "preferred_name"),
  reference="Honda 2019",
  species="Rat",
  overwrite=TRUE)
    
# only use the fups that greg identified as good:
chem.physical_and_invitro.data <- add_chemtable(
  subset(full.new.rat, use_fup == 1),
  current.table=chem.physical_and_invitro.data,
  data.list=list(CAS="casrn",
    DTXSID="DSSTox_Substance_Id",
    Funbound.plasma="Funbound.plasma",
    Compound = "preferred_name"),
  reference="Honda 2019",
  species="Rat",     
  overwrite=TRUE)

#Load data from Wambaugh 2019:

cat("\nLoading HTTK data from Wambaugh 2019\n")

load("New-HTTK-raw-2019-05-06.RData")
# NOCAS_47353 is a salt, its ion is: 476013-14-6
new.httk.data[new.httk.data$CAS=="NOCAS_47353","CAS"] <- "476013-14-6"
# There are two Mevinphos compounds, we want the one in ToxCast:
new.httk.data[new.httk.data$Compound=="Mevinphos",
              "DSSTox_Substance_Id"] <- "DTXSID2032683"
new.httk.data[new.httk.data$Compound=="Mevinphos",
              "CAS"] <- "7786-34-7"
# There are two DTXSID's for this compound:
new.httk.data[new.httk.data$Compound=="Bromocresol green sodium salt",
              "DSSTox_Substance_Id"] <- "DTXSID501015027"
new.httk.data[new.httk.data$Compound=="Bromocresol green sodium salt",
              "CAS"] <- "67763-24-0"

new.httk.data <- fix_ids(new.httk.data, cas.col="CAS")
new.httk.data <- fix_ids(new.httk.data, cas.col="CAS", search.col="DSSTox_Substance_Id")

new.httk.data$Human.Clint <- paste(
  signif(new.httk.data$Human.Clint,3),
  signif(new.httk.data$Human.Clint.Low95,3),
  signif(new.httk.data$Human.Clint.High95,3),
  signif(new.httk.data$Human.Clint.pValue,3),sep=",")
new.httk.data$Human.Funbound.plasma <- paste(
  signif(new.httk.data$Human.Funbound.plasma,3),
  signif(new.httk.data$Human.Funbound.plasma.Low95,3),
  signif(new.httk.data$Human.Funbound.plasma.High95,3),
  sep=",")
new.httk.data[new.httk.data$Human.Clint=="NA,NA,NA,NA", "Human.Clint"] <- NA
new.httk.data[new.httk.data$Human.Funbound.plasma=="NA,NA,NA", "Human.Funbound.plasma"] <-NA
                   
chem.physical_and_invitro.data <- add_chemtable(new.httk.data,
  current.table=chem.physical_and_invitro.data,
  data.list=list(Compound="Compound",
    CAS="CAS",
    DTXSID="DSSTox_Substance_Id",
    Clint="Human.Clint",
    Clint.pValue="Human.Clint.pValue",
    Funbound.plasma="Human.Funbound.plasma"
#    LogP="logP",
#    MW="MW",
#    pKa_Accept="pKa_Accept",
#    pKa_Donor="pKa_Donor",
#    SMILES.desalt="SMILES"
    ),
  reference="Wambaugh 2019",
  species="Human",
  overwrite=TRUE)

#
# Load predictions from Sipes 2017 and add chemicals to main table 
# (this covers most of Tox21):
#
cat("\nLoading HTTK predictions from Sipes 2017\n")
sipes2017 <- readRDS("ADMET.data.table.RData")
# Clarify ambiguous names:
sipes2017[sipes2017$Compound == "Enterolactone", "Compound"] <- "(-)-Enterolactone"
sipes2017 <- fix_ids(sipes2017, cas.col="CAS", 
                     keep.all=TRUE, fix.names=TRUE, name.col="Compound")
sipes2017 <- fix_ids(sipes2017, search.col="Compound",
                     cas.col="CAS",
                     add.dtxsid=TRUE)
sipes2017 <- subset(sipes2017, !is.na(DTXSID))

# Store a chemical physprop so that the chemicals are registered, 
# but don't add Fup and Clint yet:
chem.physical_and_invitro.data <- add_chemtable(sipes2017,
                                  current.table=chem.physical_and_invitro.data,
                                  data.list=list(Compound='Compound', 
                                    CAS='CAS',
                                    DTXSID="DTXSID", 
                                    MW = 'MW', 
                                    SMILES.desalt = 'SMILES.desalt'),
                                  reference = 'Sipes 2017', 
                                  species= 'Human', 
                                  overwrite=FALSE)

#
#
# Data from Paini et al. (2020)
#
#
cat("\nLoading HTTK data from JRC 2020\n")

JRC.data.clint <- set.precision(read_excel(
  "APCRA-JRC_HepatocyteStability+ProteinBinding_77_Summary.xlsx",
  sheet=2))
colnames(JRC.data.clint)[5] <- "Conc"
colnames(JRC.data.clint)[8] <- "Clint"
JRC.data.clint <- subset(JRC.data.clint,!is.na(Clint)) 
JRC.data.clint2 <- NULL
for (this.id in unique(JRC.data.clint$DTXSID))
{
  this.subset <- subset(JRC.data.clint,DTXSID==this.id)
  this.row <- subset(this.subset,Conc==
    min(this.subset$Conc))
  JRC.data.clint2 <- rbind(JRC.data.clint2,this.row)
} 
chem.physical_and_invitro.data <- add_chemtable(JRC.data.clint2,
                                  current.table=chem.physical_and_invitro.data,
                                  data.list = list(
                                    Compound='Compound Name',
                                    CAS = 'CASRN',
                                    DTXSID='DTXSID',
                                    Clint="Clint"),
                                  overwrite=T,
                                  reference = 'Paini 2020',
                                  species="Human")

JRC.data.fup <- set.precision(read_excel(
  "APCRA-JRC_HepatocyteStability+ProteinBinding_77_Summary.xlsx",
  sheet=3))
JRC.data.fup <- subset(JRC.data.fup,!is.na(JRC.data.fup[,"% Unbound in Plasma"]))
JRC.data.fup$fup <- JRC.data.fup[,"% Unbound in Plasma"]/100
JRC.data.fup[,"fup.up"] <- JRC.data.fup$fup + 1.96*JRC.data.fup$SD...7/100
JRC.data.fup[,"fup.low"] <- JRC.data.fup$fup - 1.96*JRC.data.fup$SD...7/100
JRC.data.fup[JRC.data.fup$fup>1,"fup"] <- 1
JRC.data.fup[JRC.data.fup$fup<0,"fup"] <- 0
JRC.data.fup[JRC.data.fup$fup.up>1,"fup.up"] <- 1
JRC.data.fup[JRC.data.fup$fup.low>1,"fup.low"] <- 1
JRC.data.fup[JRC.data.fup$fup.low<0,"fup.low"] <- 0
JRC.data.fup[JRC.data.fup$fup.up<0,"fup.up"] <- 0
JRC.data.fup$fup <- paste(signif(JRC.data.fup$fup,4),
  signif(JRC.data.fup$fup.low,4),
  signif(JRC.data.fup$fup.up,4),
  sep=",")
chem.physical_and_invitro.data <- add_chemtable(JRC.data.fup,
                                  current.table=chem.physical_and_invitro.data,
                                  data.list = list(
                                    Compound='Compound_ID',
                                    CAS = 'CASRN',
                                    DTXSID='DTXSID',
                                    Funbound.plasma='fup'),
                                  overwrite=T,
                                  reference = 'Paini 2020',
                                  species="Human")
                                  
#
#
# Data from Linakis et al. (2020)
# https://doi.org/10.1038/s41370-020-0238-y
#
#
cat("\nLoading HTTK data from Linakis 2020\n")

volatile.data.raw <- read.csv('Linakis2019InhalationReferenced.csv',
                              stringsAsFactors = FALSE)

chem.physical_and_invitro.data <- 
  add_chemtable(volatile.data.raw,
                current.table = chem.physical_and_invitro.data,
                reference="Linakis 2020",
                data.list = list(Compound='PREFERRED_NAME',
                                 CAS = 'CASRN',
                                 DTXSID='DTXSID',
                                 logP="OCTANOL_WATER_PARTITION_LOGP_OPERA_PRED",
                                 logHenry='LOG_HENRYS_LAW_DIMENSIONLESS',
                                 MW = 'AVERAGE_MASS',
                                 SMILES.desalt='QSAR_READY_SMILES',
                                 Clint='CALC_CLINT',
                                 Funbound.plasma='CALC_FUP',
                                 Species='SPECIES'),
                                 overwrite=FALSE
                                 )

#
#
# Data (training and test sets, not predictions) from Dawson et al. (2021)
# https://doi.org/10.1021/acs.est.0c06117
#
#
cat("\nLoading HTTK data from Dawson 2021\n")

dawson2021.training <- as.data.frame(readxl::read_xlsx(
  path = "Dawson2021/S2_Dawson et al. Supporting_Information_Revision_Final_Sharing.xlsx",
  sheet = 3))
dawson2021.training <- subset(dawson2021.training, DTXSID != "-")
# We want the MGK pesticide additive not the medium chain diglycerides
dawson2021.training[tolower(dawson2021.training$Chemical.Name)=="mgk",
                    "Chemical.Name"] <- "Octylbicycloheptenedicarboximide"
# This chemical was assigned a "NOCAS":
dawson2021.training[dawson2021.training$DTXSID=="DTXSID6057875",
  "CAS_CHEMBL_ID"] <- "NOCAS_57875"
dawson2021.training[dawson2021.training$Chemical.Name=="Diethyltoluamide",
                    "Chemical.Name"] <- "DEET"
dawson2021.training[dawson2021.training$Chemical.Name=="Enterolactone",
                    "Chemical.Name"] <- "(-)-Enterolactone"
dawson2021.training <- fix_ids(dawson2021.training[,
                                           !(colnames(dawson2021.training) %in% "DTXSID")],
                           search.col = "Chemical.Name",
                           cas.col="CAS_CHEMBL_ID", 
                           add.dtxsid = TRUE)
# Wrong Tridemorph:
dawson2021.training[dawson2021.training$CAS %in% "81412-43-3", 
                    "CAS_CHEMBL_ID"] <- "24602-86-6"
chem.physical_and_invitro.data <- add_chemtable(dawson2021.training,
                                  current.table=chem.physical_and_invitro.data,
                                  data.list = list(
                                    Compound='Chemical.Name',
                                    CAS = 'CAS_CHEMBL_ID',
                                    DTXSID='DTXSID',
                                    Clint="Hepatic_Clearance"),
                                  overwrite=FALSE,
                                  reference = 'Dawson 2021',
                                  species="Human")

dawson2021.test <- as.data.frame(readxl::read_xlsx(
  path = "Dawson2021/S2_Dawson et al. Supporting_Information_Revision_Final_Sharing.xlsx",
  sheet = 4))

dawson2021.test <- fix_ids(dawson2021.test[,
                     !(colnames(dawson2021.test) %in% "DTXSID")],
                     search.col = "Chemical.Name",
                     cas.col="CAS_CHEMBL_ID", 
                     add.dtxsid = TRUE)
dawson2021.test <- subset(dawson2021.test, DTXSID != "-")
chem.physical_and_invitro.data <- add_chemtable(dawson2021.test,
                                  current.table=chem.physical_and_invitro.data,
                                  data.list = list(
                                    Compound='Chemical.Name',
                                    CAS = 'CAS_CHEMBL_ID',
                                    DTXSID='DTXSID',
                                    Clint="Hepatic_Clearance"),
                                  overwrite=FALSE,
                                  reference = 'Dawson 2021',
                                  species="Human")
                                  
# Data added by ICF 9/21/23:
# For full details on this upload including which new values have been added to 
# the chem.physical_and_invitro.data table please review the 
# ICF httk extraction for upload 1.xlsx in the datatables folder.

# Black 2021 Data starting concentration 0.1uM
# Black 2021 has data for both starting conc 1uM and 0.1uM with some of the  
# compounds overlapping and thus only values for 0.1uM will appear in the table 
# for those compounds. The data was uploaded in the same order the data appeared
# in the paper.
cat("\nLoading HTTK data from Black 2021\n")

black.1 <- as.data.frame(readxl::read_xlsx(
  path = "httk upload 1.xlsx",
  sheet = "Black 2021 starting conc 0.1uM"))
chem.physical_and_invitro.data <- add_chemtable(black.1,
                                                current.table=chem.physical_and_invitro.data, 
                                                data.list = list(
                                                  Compound = 'Compound',
                                                  CAS = 'CASRN', 
                                                  DTXSID = 'DTXSID',
                                                  Species = 'species', 
                                                  Clint = 'Clint'),
                                    reference = 'Black 2021', 
                                    overwrite = FALSE)

# Black 2021 Data starting concentration 1uM
black_1 <- as.data.frame(readxl::read_xlsx(
  path = "httk upload 1.xlsx",
  sheet = "Black 2021 starting conc 1uM"))
chem.physical_and_invitro.data <- add_chemtable(black_1,
                                                current.table=chem.physical_and_invitro.data, 
                                                data.list = list(
                                                  Compound = 'Compound',
                                                  CAS = 'CASRN', 
                                                  DTXSID = 'DTXSID',
                                                  Species = 'species', 
                                                  Clint = 'Clint'),
                                    reference = 'Black 2021', 
                                    overwrite = FALSE)

# Williamson 2020 Data
# Removing Dexmedetomidine, Diltiazem, Selegiline, and Verlukast from the data 
# in order to bypass warnings due to conflicts between compound identifiers 
# (CAS, DTXSID, and Compound Name) with the data that is already present in the
# chem.physical_and_invitro.data table.
cat("\nLoading HTTK data from Williamson 2020\n")

remove_compounds <- c('Dexmedetomidine', 'Diltiazem', 'Selegiline', 'Verlukast') 
williamson <- as.data.frame(readxl::read_xlsx(
  path = "httk upload 1.xlsx",
  sheet = "Williamson 2020"))
williamson <- williamson[!(williamson$Compound %in% remove_compounds),]
williamson <- fix_ids(williamson, search.col="Compound", cas.col="CASRN")
chem.physical_and_invitro.data <- add_chemtable(williamson, 
                                                current.table=chem.physical_and_invitro.data,
                                                data.list = list(
                                                  Compound = 'Compound',
                                                  CAS = 'CASRN', 
                                                  DTXSID = 'DTXSID',
                                                  Species = 'Species',
                                                  Clint = 'Clint',
                                                  Funbound.plasma = 'Funbound.plasma'),
                                    reference = 'Williamson 2020', 
                                    overwrite = FALSE)

# Yamagata 2017 Data
cat("\nLoading HTTK data from Yamagata 2017\n")

yamagata <- as.data.frame(readxl::read_xlsx(
  path = "httk upload 1.xlsx",
  sheet = "Yamagata 2017"))
# Removing Diltiazem from the data in order to bypass warnings due to conflicts 
# between compound identifiers (CAS, DTXSID, and Compound Name) with the data 
# that is already present in the chem.physical_and_invitro.data table.
yamagata <- yamagata[yamagata$Compound != 'Diltiazem', ]
# Dividing the data into the compounds that have multiple references from the 
# compounds that are from a single reference (Yamagata 2017).
yamagata.first <- yamagata %>% filter(pKa.reference == 'Poulin & Haddad, 2013')
yamagata.second <- yamagata %>% filter(pKa.reference == 'Yamagata 2017', 
                                       CASRN != '#NA')
# Adding Clint values for multiple reference compounds
chem.physical_and_invitro.data <- add_chemtable(yamagata.first, 
                                                current.table=chem.physical_and_invitro.data,
                                           data.list = list(Compound = 'Compound',
                                                            CAS = 'CASRN', 
                                                            DTXSID = 'DTXSID',
                                                            Species = 'Species', 
                                                            Clint = 'Clint', 
                                                            Reference = 'Clint.Reference'),
                                           overwrite = FALSE)

# Adding Funbound.plasma values for multiple reference compounds
chem.physical_and_invitro.data <- 
  add_chemtable(yamagata.first,
    current.table=chem.physical_and_invitro.data,
    data.list = list(
      Compound = 'Compound',
      CAS = 'CASRN',
      DTXSID = 'DTXSID',
      Species = 'Species',
      Funbound.plasma = 'Funbound.plasma'),
    reference = "Sternbeck 2012",
    overwrite = FALSE)

# Adding Rblood2plasma values for multiple reference compounds
chem.physical_and_invitro.data <- add_chemtable(yamagata.first, 
                                                current.table=chem.physical_and_invitro.data,
                                                data.list = list(Compound = 'Compound',
                                                                 CAS = 'CASRN', 
                                                                 DTXSID = 'DTXSID',
                                                                 Species = 'Species', 
                                                                 Rblood2plasma = 'Rblood2plasma', 
                                                                 Reference = 'Rblood2plasma.Ref'),
                                                overwrite = FALSE)

# Adding Clint, Funbound.plasma, and Rblood2plasma values for single reference 
# compounds
chem.physical_and_invitro.data <- add_chemtable(yamagata.second, 
                                            current.table=chem.physical_and_invitro.data,
                                            data.list = list(Compound = 'Compound',
                                                             CAS = 'CASRN',
                                                             DTXSID = 'DTXSID', 
                                                             Species = 'Species', 
                                                             Rblood2plasma = 'Rblood2plasma', 
                                                             Funbound.plasma = 'Funbound.plasma', 
                                                             Clint = 'Clint'),
                                            reference = 'Yamagata 2017', overwrite = FALSE)

# Zanelli 2012 Data
cat("\nLoading HTTK data from Zanelli 2012\n")

zanelli.2012.data <- as.data.frame(readxl::read_xlsx(
  path = "httk upload 1.xlsx",
  sheet = "Zanelli 2012"))
chem.physical_and_invitro.data <- add_chemtable(zanelli.2012.data, 
                                         current.table=chem.physical_and_invitro.data, 
                                         data.list = list(Compound = 'Compound',
                                                          CAS = 'CASRN',
                                                          DTXSID = 'DTXSID', 
                                                          Species = 'species', 
                                                          Clint = 'Clint'),
                                         reference = 'Zanelli 2012', overwrite = FALSE)

# Zanelli 2019 Data
# Zanelli 2019 has data for the same compounds on two different internal 
# standards, however all these compounds already exist in the 
# chem.physical_and_invitro.data with Clint values, thus no new data is 
# being added.
cat("\nLoading HTTK data from Zanelli 2019\n")
 
zanelli.2019.data.1 <- as.data.frame(readxl::read_xlsx(
  path = "httk upload 1.xlsx",
  sheet = "Zanelli 2019 ISTD MSC1815677"))
chem.physical_and_invitro.data <- add_chemtable(zanelli.2019.data.1, 
                                         current.table=chem.physical_and_invitro.data, 
                                         data.list = list(Compound = 'Compound',
                                                          CAS = 'CASRN', 
                                                          Species = 'Species', 
                                                          Clint = 'Clint'),
                                         reference = 'Zanelli 2019', overwrite = FALSE)

zanelli.2019.data.2 <- as.data.frame(readxl::read_xlsx(
  path = "httk upload 1.xlsx",
  sheet = "Zanelli 2019 ISTD Dextro"))
chem.physical_and_invitro.data <- add_chemtable(zanelli.2019.data.2, 
                                                current.table=chem.physical_and_invitro.data, 
                                                data.list = list(Compound = 'Compound',
                                                                 CAS = 'CASRN', 
                                                                 Species = 'Species', 
                                                                 Clint = 'Clint'),
                                                reference = 'Zanelli 2019', overwrite = FALSE)

# Add new Pab measurements from Honda2025:
cat("\nLoading HTTK data from Honda 2025\n")

caco2.dt <- read.csv("Honda2025/TableAllCaco2PabData_10e-6cmps.txt",sep="\t")
caco2.dt <- subset(caco2.dt,regexpr("DTXSID",dtxsid)!=-1)
caco2.cas <- read.csv("Honda2025/CASRN-fromCCD.csv")

caco2.unique <- NULL
for (this.dtxsid in sort(unique(caco2.dt$dtxsid)))
{
  this.subset <- subset(caco2.dt, dtxsid==this.dtxsid)
  if (nrow(this.subset)>1)
  {
    # Prefer our data over literature:
    if ("EPA" %in% this.subset$Data.Origin)
    {
      this.subset <- subset(this.subset, Data.Origin %in% "EPA") 
    }
    if (nrow(this.subset)>1)
    {
      this.row <- this.subset[1,]
      this.row[,"Pab"] <- median(this.subset$Pab)
      this.row[,"Data.Origin"] <- paste0("Median of ", 
                                         paste(sort(unique(this.subset$Data.Origin)),
                                               collapse=", "),
                                         " reported in Honda 2025")
    } else {
      # only one row in subset:
      this.row <- this.subset
    }
  } else {
    # only one row in subset:
    this.row <- this.subset
  }
  this.row[,"Compound"] <- unique(caco2.cas[caco2.cas$DTXSID==this.dtxsid,
                                            "PREFERRED_NAME"])
  this.row[,"CAS"] <- unique(caco2.cas[caco2.cas$DTXSID==this.dtxsid,"CASRN"])
  caco2.unique <- rbind(caco2.unique, this.row)
}
caco2.dt[caco2.dt$Data.Origin %in% "ChEMBL","Data.Origin"] <-
  "ChEMBL reported in Honda 2025"
caco2.unique$Pab <- signif(as.numeric(caco2.unique$Pab), 4)
caco2.unique <- subset(caco2.unique, !is.na(CAS))

caco2.unique <- fix_ids(caco2.unique, 
                        cas.col="CAS", 
                        search.col="dtxsid", 
                        add.dtxsid=TRUE)
# Remove non-ASCII characters:
caco2.unique[caco2.unique$dtxsid%in% "DTXSID401313244","Compound"] <-
  "11-Keto-beta-boswellic acid"
caco2.unique[caco2.unique$dtxsid%in% "DTXSID601303401","Compound"] <-
  "Acetyl-11-keto-beta-boswellic acid"
caco2.unique[caco2.unique$dtxsid%in% "DTXSID701188254","Compound"] <-
  "7,9-Dimethylpyrido[3',2':4,5]thieno[3,2-d]pyrimidin-4-amine"

# Handle new chemical data first:
epa.caco2 <- subset(caco2.unique, Data.Origin %in%
                      c("EPA",
                        "Median of EPA reported in Honda 2025"))

SD.low <- 0.31
SD.high <- 0.13
SD.thresh <- 1 # 10^-6 cm/s
# Need a column of all numeric Pab's (no NA's) for calculations:
epa.caco2$NumericPab <- epa.caco2$Pab
epa.caco2[is.na(epa.caco2$Pab),"NumericPab"] <- 0
# Assign all chems the low Pab standard deviation:
epa.caco2$SD <- SD.low
# Assign the chemicals with high Pab's the lower standard deviation
# (Honda 2023 Figure 2):
epa.caco2[epa.caco2$NumericPab >= SD.thresh, "SD"] <- SD.high
# Calculate the confidence intervals (remembering the standard deviations are
# on the log10 scale:
epa.caco2$Pab.Low95 <- signif(10^(log10(epa.caco2$NumericPab) -
                                    1.96*epa.caco2$SD),
                              3)
epa.caco2$Pab.High95 <- signif(10^(log10(epa.caco2$NumericPab) +
                                     1.96*epa.caco2$SD),
                               3)
# Concatenate the measured values and intervals using commas for use by
# invitro_mc
epa.caco2[,"PabInterval"] <- paste(
  signif(epa.caco2$Pab,3),
  epa.caco2$Pab.Low95,
  epa.caco2$Pab.High95,
  sep=",")
# Return the NA Pab's to NA:
epa.caco2[is.na(epa.caco2$Pab),"PabInterval"] <- NA

chem.physical_and_invitro.data <- add_chemtable(epa.caco2,
                                  current.table=chem.physical_and_invitro.data,
                                  data.list = list(
                                    Compound='Compound',
                                    CAS = 'CAS',
                                    DTXSID='dtxsid',
                                    Caco2.Pab="PabInterval"),
                                  overwrite=TRUE,
                                  reference = 'Honda 2025',
                                  species="Human") 

#
# Add literature Pab measurements compiled by Honda2023:
#
cat("\nLoading literature data collected by Honda 2025...\n")
lit.caco2.dt <- subset(caco2.unique, !(Data.Origin %in%
                                         c("EPA",
                                           "Median of EPA reported in Honda 2025")))

# Need a column of all numeric Pab's (no NA's) for calculations:
lit.caco2.dt$NumericPab <- lit.caco2.dt$Pab
lit.caco2.dt[is.na(lit.caco2.dt$Pab),"NumericPab"] <- 0
# Assign all chems the low Pab standard deviation (with 0.1 extra for literature):
lit.caco2.dt$SD <- (SD.low + 0.05)
# Assign the chemicals with high Pab's the lower standard deviation
# (Honda 2023 Figure 2):
lit.caco2.dt[lit.caco2.dt$NumericPab >= SD.thresh, "SD"] <- (SD.high + 0.05)
# Calculate the confidence intervals (remembering the standard deviations are
# on the log10 scale):
lit.caco2.dt$Pab.Low95 <- signif(10^(log10(lit.caco2.dt$NumericPab) -
                                    1.96*lit.caco2.dt$SD),
                              3)
lit.caco2.dt$Pab.High95 <- signif(10^(log10(lit.caco2.dt$NumericPab) +
                                     1.96*lit.caco2.dt$SD),
                               3)
# Concatenate the measured values and intervals using commas for use by
# invitro_mc
lit.caco2.dt[,"PabInterval"] <- paste(
  signif(lit.caco2.dt$Pab,3),
  lit.caco2.dt$Pab.Low95,
  lit.caco2.dt$Pab.High95,
  sep=",")
# Return the NA Pab's to NA:
lit.caco2.dt[is.na(lit.caco2.dt$lit_pab),"PabInterval"] <- NA

chem.physical_and_invitro.data <- add_chemtable(lit.caco2.dt,
                                  current.table=chem.physical_and_invitro.data,
                                  data.list = list(
                                    Compound='Compound',
                                    CAS = 'CAS',
                                    DTXSID='dtxsid',
                                    Caco2.Pab="PabInterval",
                                    Reference="Data.Origin"),
                                  overwrite=FALSE,
                                  species="Human") 

# Rename data for distribution with R package
honda2023.data <- caco2.unique[,1:5]

# Load QSPR predictions:
cat("\nLoading Honda 2025 QSPR prediction chemicals...\n")
load("Honda2025/httk_qspr_preds.RData")    
honda2023.qspr <- httk.caco2.qspr
honda2023.qspr1 <- honda2023.qspr[1:3500,]
honda2023.qspr2 <- honda2023.qspr[3501:7000,]
honda2023.qspr3 <- honda2023.qspr[7001:nrow(honda2023.qspr),]
honda2023.qspr1 <- fix_ids(honda2023.qspr1, 
                          search.col="DTXSID", 
                             cas.col="CAS")
honda2023.qspr2 <- fix_ids(honda2023.qspr2, 
                           search.col="DTXSID", 
                           cas.col="CAS")
honda2023.qspr3 <- fix_ids(honda2023.qspr3, 
                           search.col="DTXSID", 
                           cas.col="CAS")
honda2023.qspr <- rbind(honda2023.qspr1, honda2023.qspr2, honda2023.qspr3)
# Add dummy phys-chem value to make sure these chemicals are in the table:
chem.physical_and_invitro.data <- add_chemtable(
  honda2023.qspr,
  current.table=chem.physical_and_invitro.data,
  data.list = list(
    CAS = 'CAS',
    DTXSID='DTXSID',
    MW="Pab.Class.Pred"),
  overwrite=FALSE,
  reference = 'Honda 2025',
  species="Human") 

#
# Begin loading In Vivo Data Collected by Honda 2025:
#
cat("\nLoading in vivo data from Honda 2025...\n")
load("Honda2025/all_gut_data.RData")
gut.data <- as.data.frame(gut.data)
gut.data <- fix_ids(gut.data, 
                    search.col = "dtxsid",
                    cas.col = "casrn")
#
# Kim 2014 in vivo data:
#
cat("\nLoading HTTK data from Kim 2014...\n")
chem.physical_and_invitro.data <- add_chemtable(
  subset(gut.data, !is.na(kim_fbioh)),
  current.table = chem.physical_and_invitro.data,
  data.list=list(
    CAS="casrn",
    DTXSID="dtxsid",
    Foral="kim_fbioh"
  ),                                                                        
  reference="Kim 2014",
  species="Human")   

#
# Varma 2010 in vivo data:
#
cat("\nLoading HTTK data from Varma 2010...\n")
chem.physical_and_invitro.data <- add_chemtable(
  subset(gut.data, !is.na(vo_F)),
  current.table = chem.physical_and_invitro.data,
  data.list=list(
    CAS="casrn",
    DTXSID="dtxsid",
    Foral="vo_F"
  ),                                                                        
  reference="Varma 2010",
  species="Human")
  
chem.physical_and_invitro.data <- add_chemtable(
  subset(gut.data, !is.na(vo_Fh)),
  current.table = chem.physical_and_invitro.data,
  data.list=list(
    CAS="casrn",
    DTXSID="dtxsid",
    Fhep="vo_Fh"
  ),                                                                        
  reference="Varma 2010",
  species="Human")

chem.physical_and_invitro.data <- add_chemtable(
  subset(gut.data, !is.na(vo_Fg)),
  current.table = chem.physical_and_invitro.data,
  data.list=list(
    CAS="casrn",
    DTXSID="dtxsid",
    Fgut="vo_Fg"
  ),                                                                        
  reference="Varma 2010",
  species="Human")

chem.physical_and_invitro.data <- add_chemtable(
  subset(gut.data, !is.na(vo_Fa)),
  current.table = chem.physical_and_invitro.data,
  data.list=list(
    CAS="casrn",
    DTXSID="dtxsid",
    Fabs="vo_Fa"
  ),                                                                        
  reference="Varma 2010",
  species="Human")
      
#
# Wambaugh 2018 in vivo data:
#
cat("\nLoading HTTK data from Wambaugh 2018...\n")
chem.physical_and_invitro.data <- add_chemtable(
  subset(gut.data, !is.na(pk_fbior)),
  current.table = chem.physical_and_invitro.data,
  data.list=list(
    CAS="casrn",
    DTXSID="dtxsid",
    Foral="pk_fbior"
  ),
  species="Rat",                                                                        
  reference="Wambaugh 2018")
  
#
# Musther 2014 in vivo data:
#
cat("\nLoading HTTK data from Musther 2014...\n")
chem.physical_and_invitro.data <- add_chemtable(
  subset(gut.data, !is.na(musther_Fbio_human)),
  current.table = chem.physical_and_invitro.data,
  data.list=list(
    CAS="casrn",
    DTXSID="dtxsid",
    Foral="musther_Fbio_human"
  ),
  species="Human",                                                                        
  reference="Musther 2014")

#
# End Honda 2025 literature data
#

#PFAS:
# Identify PFAS chemical class using CCD master list:
cat("PFAS identification from PFAS8a7v3-2025-04-29.csv\n")
PFAS <- read.csv("chemicallists/Chemical List PFAS8a7v3-2025-12-04.csv")
# Remove URLs:
PFAS$DTXSID <- gsub("https://comptox.epa.gov/dashboard/chemical/details/","",PFAS$DTXSID)

cat("\nLoading PFAS HTTK data from Smeltz 2023...\n")
Smeltz2023PPBUCBayes <- as.data.frame(
  read_excel("Smeltz2023/tx3c00003_si_001.xlsx",
  sheet="Table S7 PPB-UC-Level4"))
length(unique(Smeltz2023PPBUCBayes$DTXSID))
# Add CASRN:
Smeltz2023PPBUCBayes <- merge(Smeltz2023PPBUCBayes,
                            PFAS[,c("DTXSID","CASRN")],
                            all.x=TRUE)
# Add reference chemical n-butylparaben:
Smeltz2023PPBUCBayes[Smeltz2023PPBUCBayes$DTXSID=="DTXSID3020209",
                   "CASRN"] <-"94-26-8"

Smeltz2023PPBUCBayes$Human.Funbound.plasma <- paste(
  signif(Smeltz2023PPBUCBayes$Fup.Med ,3),
  signif(Smeltz2023PPBUCBayes$Fup.Low ,3),
  signif(Smeltz2023PPBUCBayes$Fup.High ,3),
  sep=",")
Smeltz2023PPBUCBayes[Smeltz2023PPBUCBayes$Human.Funbound.plasma=="NA,NA,NA", 
  "Human.Funbound.plasma"] <-NA
                     
chem.physical_and_invitro.data <- add_chemtable(Smeltz2023PPBUCBayes,
  current.table=chem.physical_and_invitro.data,
  data.list=list(Compound="Compound",
    DTXSID="DTXSID",
    CAS="CASRN",
    Funbound.plasma="Human.Funbound.plasma"
    ),
  reference="Smeltz 2023",
  species="Human",
  overwrite=TRUE)
  
Smeltz2023PPBREDBayes <- as.data.frame(
  read_excel("Smeltz2023/tx3c00003_si_001.xlsx",
  sheet="Table S8 PPB-RED-Level4"))
length(unique(Smeltz2023PPBREDBayes$DTXSID))
# Add CASRN:
Smeltz2023PPBREDBayes <- merge(Smeltz2023PPBREDBayes,
                            PFAS[,c("DTXSID","CASRN")],
                            all.x=TRUE)
# Add reference chemical n-butylparaben:
Smeltz2023PPBREDBayes[Smeltz2023PPBREDBayes$DTXSID=="DTXSID3020209",
                   "CASRN"] <-"94-26-8"

Smeltz2023PPBREDBayes$Human.Funbound.plasma <- paste(
  signif(Smeltz2023PPBREDBayes$Fup.Med ,3),
  signif(Smeltz2023PPBREDBayes$Fup.Low ,3),
  signif(Smeltz2023PPBREDBayes$Fup.High ,3),
  sep=",")
Smeltz2023PPBREDBayes[Smeltz2023PPBREDBayes$Human.Funbound.plasma=="NA,NA,NA", 
  "Human.Funbound.plasma"] <-NA
                     
chem.physical_and_invitro.data <- add_chemtable(Smeltz2023PPBREDBayes,
  current.table=chem.physical_and_invitro.data,
  data.list=list(Compound="Compound.Name",
    DTXSID="DTXSID",
    CAS="CASRN",
    Funbound.plasma="Human.Funbound.plasma"
    ),
  reference="Smeltz 2023",
  species="Human",
  overwrite=TRUE)  

Smeltz2023PPBManual <- as.data.frame(
  read_excel("Smeltz2023/tx3c00003_si_001.xlsx",
  sheet="Table S4  UC-RED_Data",
  skip=1))
Smeltz2023PPBManual <- subset(Smeltz2023PPBManual,
                              !is.na(DTXSID))
colnames(Smeltz2023PPBManual)[2] <- "Compound"

Smeltz2023PPBManual <- merge(Smeltz2023PPBManual,
                            PFAS[,c("DTXSID","CASRN")],
                            all.x=TRUE)
Smeltz2023PPBManual$fup.uc <- signif(as.numeric(
                                Smeltz2023PPBManual[,"Mean fu"]),4)
# Add reference chemical n-butylparaben:
Smeltz2023PPBManual[Smeltz2023PPBManual$DTXSID=="DTXSID3020209",
                   "CASRN"] <-"94-26-8"
Smeltz2023PPBManual[Smeltz2023PPBManual$DTXSID=="DTXSID30170109",
                   "CASRN"] <-"1763-28-6"
                           
chem.physical_and_invitro.data <- add_chemtable(Smeltz2023PPBManual,
  current.table=chem.physical_and_invitro.data,
  data.list=list(Compound="Compound",
    DTXSID="DTXSID",
     CAS="CASRN",
    Funbound.plasma="fup.uc"
    ),
  reference="Smeltz 2023",
  species="Human",
  overwrite=FALSE)
  
#
#
#
#
cat("\nLoading PFAS HTTK data from Kreutz 2023...\n")

# PPB from invitroTKstats
Kreutz2023PPBBayes <- as.data.frame(
  read_excel("Kreutz2023/toxics-2360536-supplementary.xlsx",
  sheet="Table_S8_PPB_UC-Level4"))
length(unique(Kreutz2023PPBBayes$DTXSID))
# Wrong name:      
Kreutz2023PPBBayes[Kreutz2023PPBBayes$DTXSID=="DTXSID50382621",
                   "Compound"] <- "7:3 Fluorotelomer alcohol"

Kreutz2023PPBBayes <- merge(Kreutz2023PPBBayes,
                            PFAS[,c("DTXSID","CASRN")],
                            all.x=TRUE)
# Add missing CAS's:
Kreutz2023PPBBayes[Kreutz2023PPBBayes$DTXSID=="DTXSID5023792",
                   "CASRN"] <-"99-99-0"
Kreutz2023PPBBayes[Kreutz2023PPBBayes$DTXSID=="DTXSID30395037",
                   "CASRN"] <-"58244-27-2"     
Kreutz2023PPBBayes[Kreutz2023PPBBayes$DTXSID=="DTXSID80382093",
                   "CASRN"] <-"31253-34-6"              
                                               
Kreutz2023PPBBayes$Human.Funbound.plasma <- paste(
  signif(Kreutz2023PPBBayes$Fup.Med ,3),
  signif(Kreutz2023PPBBayes$Fup.Low ,3),
  signif(Kreutz2023PPBBayes$Fup.High ,3),
  sep=",")
Kreutz2023PPBBayes[Kreutz2023PPBBayes$Human.Funbound.plasma=="NA,NA,NA", 
  "Human.Funbound.plasma"] <-NA
                     
chem.physical_and_invitro.data <- add_chemtable(Kreutz2023PPBBayes,
  current.table=chem.physical_and_invitro.data,
  data.list=list(Compound="Compound",
    DTXSID="DTXSID",
    CAS="CASRN",
    Funbound.plasma="Human.Funbound.plasma"
    ),
  reference="Kreutz 2023",
  species="Human",
  overwrite=TRUE)
  
# Clint from invitroTKstats  
Kreutz2023ClintBayes <- as.data.frame(
  read_excel("Kreutz2023/toxics-2360536-supplementary.xlsx",
  sheet="Table_S9_Clint_Level4"))  

length(unique(Kreutz2023ClintBayes$DTXSID))
Kreutz2023ClintBayes <- merge(Kreutz2023ClintBayes,
                            PFAS[,c("DTXSID","CASRN")],
                            all.x=TRUE)
                            
# Add reference chemical Ametryn:
Kreutz2023ClintBayes[Kreutz2023ClintBayes$DTXSID=="DTXSID1023869",
                   "CASRN"] <-"834-12-8"
Kreutz2023ClintBayes$Human.Clint <- paste(
  signif(Kreutz2023ClintBayes$Clint.1.Med ,3),
  signif(Kreutz2023ClintBayes$Clint.1.Low ,3),
  signif(Kreutz2023ClintBayes$Clint.1.High ,3),
  signif(Kreutz2023ClintBayes$Clint.pValue, 3),
  sep=",")
Kreutz2023ClintBayes[Kreutz2023ClintBayes$Human.Clint=="NA,NA,NA,NA", 
  "Human.Clint"] <-NA
                
chem.physical_and_invitro.data <- add_chemtable(Kreutz2023ClintBayes,
  current.table=chem.physical_and_invitro.data,
  data.list=list(Compound="Compound.Name",
    DTXSID="DTXSID",
    CAS="CASRN",
    Clint="Human.Clint"
    ),
  reference="Kreutz 2023",
  species="Human",
  overwrite=TRUE)
  
# Manually calculated values  
Kreutz2023Manual <- as.data.frame(
  read_excel("Kreutz2023/toxics-2360536-supplementary.xlsx",
  sheet="Table S3-TK_Data_Summary"))                        
  
colnames(Kreutz2023Manual)[2] <- "Name"
colnames(Kreutz2023Manual)[5] <- "fup"

Kreutz2023Manual <- merge(Kreutz2023Manual,
                            PFAS[,c("DTXSID","CASRN")],
                            all.x=TRUE)
                            
# Add missing CAS's:
Kreutz2023Manual[Kreutz2023Manual$DTXSID=="DTXSID60238701",
                   "CASRN"] <-"918-21-8"
Kreutz2023Manual[Kreutz2023Manual$DTXSID=="DTXSID30395037",
                   "CASRN"] <-"58244-27-2"     
Kreutz2023Manual[Kreutz2023Manual$DTXSID=="DTXSID80382093",
                   "CASRN"] <-"31253-34-6"  
                                                 

Kreutz2023Manual$fup <- signif(as.numeric(Kreutz2023Manual$fup),4) 
Kreutz2023Manual$clint <- signif(as.numeric(Kreutz2023Manual$Bkgd_adj_Clint),4)

chem.physical_and_invitro.data <- add_chemtable(Kreutz2023Manual,
  current.table=chem.physical_and_invitro.data,
  data.list=list(Compound="Name",
    DTXSID="DTXSID",
    CAS="CASRN",
    Funbound.plasma="fup",
    Clint="clint"
    ),
  reference="Kreutz 2023",
  species="Human",
  overwrite=FALSE)

#
#  
cat("\nLoading PFAS HTTK data from Crizer 2024...\n")
Crizer2023ClintBayes <- as.data.frame(
                          read_excel("Crizer2023/toxics-3180049-supplementary.xlsx",
                                   sheet="Table_S6_Clint-Level4"))

Crizer2023ClintBayes <- merge(Crizer2023ClintBayes ,
                              PFAS[,c("DTXSID","CASRN")],
                              all.x=TRUE,
                              by="DTXSID")

Crizer2023ClintBayes$Human.Clint <- paste(
  signif(Crizer2023ClintBayes$Clint.1.Med, 3),
  signif(Crizer2023ClintBayes$Clint.1.Low, 3),
  signif(Crizer2023ClintBayes$Clint.1.High, 3),
  signif(Crizer2023ClintBayes$Clint.pValue, 3),
  sep=",")
Crizer2023ClintBayes[Crizer2023ClintBayes$Human.Clint=="NA,NA,NA,NA", 
                     "Human.Clint"] <-NA

chem.physical_and_invitro.data <- add_chemtable(Crizer2023ClintBayes,
                                                current.table=chem.physical_and_invitro.data,
                                                data.list=list(Compound="Compound.Name",
                                                               DTXSID="DTXSID",
                                                               CAS="CASRN",
                                                               Clint="Human.Clint",
                                                               Clint.pValue="Clint.pValue"
                                                ),
                                                reference="Crizer 2024",
                                                species="Human",
                                                overwrite=TRUE)


Crizer2023ClintManual <- as.data.frame(
                          read_excel("Crizer2023/toxics-3180049-supplementary.xlsx",
                                   sheet="Table_S4_Clint_Data_Summary"))
colnames(Crizer2023ClintManual)[9] <- "Clint"
Crizer2023ClintManual <- subset(Crizer2023ClintManual,
  !is.na(Crizer2023ClintManual$Clint))
length(unique(Crizer2023ClintManual$DTXSID))
Crizer2023ClintManual[,"p-value"] <- 
  signif(as.numeric(Crizer2023ClintManual[,"p-value"]),4)
Crizer2023ClintManual[is.na(Crizer2023ClintManual[,"p-value"]),
                            "p-value"] <- 1.0 

chem.physical_and_invitro.data <- add_chemtable(Crizer2023ClintManual,
  current.table=chem.physical_and_invitro.data,
  data.list=list(Compound="NAME",
    DTXSID="DTXSID",
    CAS="CASRN",
    CLint="Clint",
    Clint.pValue="p-value"
    ),
  reference="Crizer 2024",
  species="Human",
  overwrite=FALSE)

chem.physical_and_invitro.data <- add_chemtable(
  subset(gut.data, !is.na(musther_Fbio_mouse)),
  current.table = chem.physical_and_invitro.data,
  data.list=list(
    CAS="casrn",
    DTXSID="dtxsid",
    Foral="musther_Fbio_mouse"
  ),
  species="Mouse",                                                                        
  reference="Musther 2014")

chem.physical_and_invitro.data <- add_chemtable(
  subset(gut.data, !is.na(musther_Fbio_rat)),
  current.table = chem.physical_and_invitro.data,
  data.list=list(
    CAS="casrn",
    DTXSID="dtxsid",
    Foral="musther_Fbio_rat"
  ),
  species="Rat",                                                                        
  reference="Musther 2014")

  chem.physical_and_invitro.data <- add_chemtable(
  subset(gut.data, !is.na(musther_Fbio_dog)),
  current.table = chem.physical_and_invitro.data,
  data.list=list(
    CAS="casrn",
    DTXSID="dtxsid",
    Foral="musther_Fbio_dog"
  ),
  species="Dog",                                                                        
  reference="Musther 2014")

  chem.physical_and_invitro.data <- add_chemtable(
  subset(gut.data, !is.na(musther_Fbio_monkey)),
  current.table = chem.physical_and_invitro.data,
  data.list=list(
    CAS="casrn",
    DTXSID="dtxsid",
    Foral="musther_Fbio_monkey"
  ),
  species="Monkey",                                                                        
  reference="Musther 2014")

## Load in Dawson 2021 Predictions ##
cat("\nLoading HTTK predictions from Dawson 2021...\n")
dawson.clint.1 <- 
  read.csv("Dawson2021/Novel_clint_predictions_with_AD_Main29_descs_from_Opera2.9.csv")
dawson.clint.2 <- 
  read.csv("Dawson2021/Novel_clint_predictions_with_AD_Trainset29_descs_from_Opera2.9.csv")
dawson.fup.1 <- 
  read.csv("Dawson2021/Novel_fup_predictions_with_AD_Main29_descs_from_Opera2.9.csv")
dawson.fup.2 <- 
  read.csv("Dawson2021/Novel_fup_predictions_with_AD_Trainset29_descs_from_Opera2.9.csv")
# These chemical DTXSIDs appear to be wrong:
dawson.clint.1 <- subset(dawson.clint.1,
                         !(CASRN %in% c("16728-99-7", "53631-70-2")))
dawson.fup.1 <- subset(dawson.fup.1,
                       !(CASRN %in% c("16728-99-7", "53631-70-2")))

cat("\nLoading HTTK predictions from Dawson 2021 model, November 2025 batch...\n")
dawson.clint.3 <- 
  read.csv("Dawson2021/Novel_clint_predictions_with_AD_NewHTTK_November_2025_descs_from_Opera2.9.2.csv")
dawson.clint.3.cas <- get_cheminfo_from_search(dawson.clint.3$MoleculeID)
colnames(dawson.clint.3.cas)[colnames(dawson.clint.3.cas)=="CAS"] <- "CASRN"
dawson.clint.3 <- merge(dawson.clint.3,
                        dawson.clint.3.cas,
                        by.x ="MoleculeID",
                        by.y="DTXSID")[,colnames(dawson.clint.1)]

dawson.fup.3 <- 
  read.csv("Dawson2021/Novel_fup_predictions_with_AD_NewHTTK_November_2025_descs_from_Opera2.9.2.csv")
dawson.fup.3.cas <- get_cheminfo_from_search(dawson.fup.3$MoleculeID)
colnames(dawson.fup.3.cas)[colnames(dawson.fup.3.cas)=="CAS"] <- "CASRN"
dawson.fup.3 <- merge(dawson.fup.3,
                        dawson.fup.3.cas,
                        by.x ="MoleculeID",
                        by.y="DTXSID")[,colnames(dawson.fup.1)]

cat("\nLoading HTTK predictions from Dawson 2021 model, April 2026 batch...\n")
dawson.clint.4 <- 
  read.csv("Dawson2021/Novel_clint_predictions_with_AD_NewHTTK_April_2026_descs_from_Opera2.9.2.csv")
dawson.clint.4.cas <- get_cheminfo_from_search(dawson.clint.4$MoleculeID)
colnames(dawson.clint.4.cas)[colnames(dawson.clint.4.cas)=="CAS"] <- "CASRN"
dawson.clint.4 <- merge(dawson.clint.4,
                        dawson.clint.4.cas,
                        by.x ="MoleculeID",
                        by.y="DTXSID")[,colnames(dawson.clint.1)]
dawson.fup.4 <- 
  read.csv("Dawson2021/Novel_fup_predictions_with_AD_NewHTTK_April_2026_descs_from_Opera2.9.2.csv")
dawson.fup.4.cas <- get_cheminfo_from_search(dawson.fup.4$MoleculeID)
colnames(dawson.fup.4.cas)[colnames(dawson.fup.4.cas)=="CAS"] <- "CASRN"
dawson.fup.4 <- merge(dawson.fup.4,
                      dawson.fup.4.cas,
                      by.x ="MoleculeID",
                      by.y="DTXSID")[,colnames(dawson.fup.1)]

cat("\nLoading HTTK predictions from Dawson 2021 model, June 2026 batch...\n")
dawson.fup.5 <- read.csv(
  "Dawson2021/Novel_fup_predictions_with_AD_missinginvivo_descs_from_OPERA2.9.2.csv")
dawson.fup.5.cas <- get_cheminfo_from_search(dawson.fup.5$MoleculeID)
colnames(dawson.fup.5.cas)[colnames(dawson.fup.5.cas)=="CAS"] <- "CASRN"
dawson.fup.5 <- merge(dawson.fup.5,
                      dawson.fup.5.cas,
                      by.x ="MoleculeID",
                      by.y="DTXSID")[,colnames(dawson.fup.1)]

dawson.clint.5 <- read.csv(
  "Dawson2021/Novel_clint_predictions_with_AD_missinginvivo_descs_from_OPERA2.9.2.csv")
dawson.clint.5.cas <- get_cheminfo_from_search(dawson.clint.5$MoleculeID)
colnames(dawson.clint.5.cas)[colnames(dawson.clint.5.cas)=="CAS"] <- "CASRN"
dawson.clint.5 <- merge(dawson.clint.5,
                      dawson.clint.5.cas,
                      by.x ="MoleculeID",
                      by.y="DTXSID")[,colnames(dawson.clint.1)]


cat("Adding all chemicals with Dawson 2021 model predictions to table...\n")
# Store the chemical physprop so that the chemicals are registered, but don't add Fup and Clint yet:
dawson.clint <- rbind(dawson.clint.1, 
                      dawson.clint.2, 
                      dawson.clint.3, 
                      dawson.clint.4,
                      dawson.clint.5)
dawson.fup <- rbind(dawson.fup.1, 
                    dawson.fup.2, 
                    dawson.fup.3, 
                    dawson.fup.4,
                    dawson.fup.5)
dawson.clint <- subset(dawson.clint, !duplicated(MoleculeID))
dawson.fup <- subset(dawson.fup, !duplicated(MoleculeID))
dawson.qspr <- merge(dawson.clint,
                     dawson.fup,
                     by="MoleculeID",
                     all.x=TRUE, all.y = TRUE)[, c("MoleculeID","LogP_pred")]
  
# Make sure CASRN are correct:
dawson.qspr.api <- get_cheminfo_from_search(dawson.qspr$MoleculeID)
dawson.qspr <- merge(dawson.qspr[,!(colnames(dawson.qspr) %in% c("CASRN"))],
                     dawson.qspr.api[,c("DTXSID","CAS")],
                     by.x="MoleculeID",
                     by.y="DTXSID",
                     all.x=TRUE)
colnames(dawson.qspr)[colnames(dawson.qspr)=="CAS"] <- "CASRN"
dawson.qspr$DTXSID <- dawson.qspr$MoleculeID
dawson.qspr[regexpr("CHEMBL",dawson.qspr$DTXSID)!=-1,"DTXSID"] <- NA
dawson.qspr <- subset(dawson.qspr,!is.na(DTXSID) | !is.na(CASRN))
chem.physical_and_invitro.data <- add_chemtable(dawson.qspr,
                current.table = chem.physical_and_invitro.data, 
                data.list = list(Compound='MoleculeID',
                                 CAS = 'CASRN',
                                 DTXSID='DTXSID',
                                 logP="LogP_pred"
                                 ), species="Human",
                                 overwrite=FALSE,
                                 reference="Dawson 2021 QSPR")

# Create dawson2023 PFAS Half-Life Machine Learning Prediction Table
#   we add this here because we need phys-chem for these chemicals
cat("\nLoading Dawson 2023 PFAS Half-Life ML predictions...\n")
dawson2023 <- read.csv("Dawson2023/S3_Dawsonetal_PFAS_HL_101122.csv")
dawson2023 <- fix_ids(dawson2023, search.col = "DTXSID", cas.col = "CASRN")

# Reduce object size by using factors:
for (this.col in colnames(dawson2023))
{
  dawson2023[,this.col] <- as.factor(dawson2023[,this.col])
}


chem.physical_and_invitro.data <- add_chemtable(subset(dawson2023,
                                                       !duplicated(DTXSID)),
                current.table = chem.physical_and_invitro.data, 
                data.list = list(CAS = 'CASRN',
                                 DTXSID='DTXSID',
                                 logP="LogP_pred"
                                 ), species="Human",
                                 overwrite=FALSE,
                                 reference="Dawson 2023")

# Save only needed columns:                                 
dawson2023 <- dawson2023[,c(
                          "DTXSID",
                          "Species",
                          "Sex",
                          "DosingAdj",
                          "ClassPredFull",
                          "ClassModDomain",
                          "AMAD")]
#
# END dawson2023 Creation
#

# Load in vivo clearances for evaluation:
pfas.clearance <- read.csv("Dawson2023/PFAS-Clearance.txt")

#
# Poothong et al. (2017) PFAS Blood:Plasma Ratios
#
poothong2017 <- as.data.frame(read_excel("Poothong2017.xlsx",skip=1))
poothong2017 <- as.data.frame(t(poothong2017[c(1,3,19:24),]))
colnames(poothong2017) <- poothong2017[1,]
poothong2017 <- poothong2017[2:15,]
for (i in 1+c(2,5:7))
{
 poothong2017[,i] <- as.numeric(poothong2017[,i])
}
poothong2017$RB2P <- signif(1/poothong2017[,"Median concentration ratio"],3)

chem.physical_and_invitro.data <- add_chemtable(poothong2017, 
               current.table=chem.physical_and_invitro.data, 
               species="Human",
               reference="Poothong 2017",
               data.list=list(
                 CAS="CASRN",
                 DTXSID="DTXSID",
                 Rblood2plasma="RB2P"))
#
# END Poothong et al. (2017)
#

#
# Droge (2019) PFAS Membrane Affinities
#
droge2019 <- as.data.frame(read_excel("Droge2019.xlsx",skip=1))
colnames(droge2019)[5] <- "logMA"

chem.physical_and_invitro.data <- add_chemtable(droge2019, 
               current.table=chem.physical_and_invitro.data, 
               reference="Droge 2019",
               data.list=list(
                 CAS="CASRN",
                 DTXSID="DTXSID",
                 logMA="logMA"))
#
# 
#
## Load Lynn 2025 fup data
cat("\nLoading HTTK data from Lynn 2025...\n")
lynn2025 <- as.data.frame(read_excel("Lynn-2025-ThreeSpeciesFup.xlsx",
                       sheet="Table S10",
                       skip=1))
# Select 1 uM data:
lynn2025 <- subset(lynn2025, lynn2025[,7] == 1)
                       
chem.physical_and_invitro.data <- add_chemtable(subset(lynn2025,
                                                       Species %in%
                                                       c("Human","Rat")),
                current.table = chem.physical_and_invitro.data, 
                data.list = list(Compound="Chemical",
                                 CAS = "CAS#",
                                 DTXSID="DTXSID",
                                 Funbound.plasma = "fup mean",
                                 Species="Species"
                                 ),
                                 overwrite=FALSE,
                                 reference="Lynn 2025")       

#                               
#                               
## Load Nicol 2024 fup data
cat("\nLoading HTTK data from Nicol 2024...\n")
nicol2024 <- read.csv("Nicol2024-S1S2CCD.txt", sep="\t")
chem.physical_and_invitro.data <- add_chemtable(nicol2024,
                current.table = chem.physical_and_invitro.data, 
                data.list = list(Compound="PREFERRED_NAME",
                                 CAS = "CASRN",
                                 DTXSID="DTXSID",
                                 Funbound.plasma = "Human.Plasma"
                                 ),
                                 species="Human",
                                 overwrite=FALSE,
                                 reference="Nicol 2024")

#
# Create pradeep2020 QSPR predictions table and add those chemicals to 
# main table (mostly Tox21, so should already be there due to Sipes 2017)
#
cat("\nLoading chemicals with Pradeep 2020 predictions...\n")

## Load in Predictions ##
# load chem data
pradeep.chem <- as.data.frame(readxl::read_xlsx(
  path = "pradeep-Tox21_httk_predictions.xlsx",
  sheet = 1
))
# load clint data
pradeep.clint <- as.data.frame(readxl::read_xlsx(
  path = "pradeep-Tox21_httk_predictions.xlsx",
  sheet = 3
))
# rename column name for chemical identifier - DTXSID
pradeep.clint <- dplyr::rename(
  pradeep.clint,    # data
  "DTXSID" = "...1" # new_name = old_name
)
# load fup data
pradeep.fup <- as.data.frame(readxl::read_xlsx(
  path = "pradeep-Tox21_httk_predictions.xlsx",
  sheet = 2
))
# rename column name for chemical identifier - DTXSID - & Predicted 'Fub' values
pradeep.fup <- dplyr::rename(
  pradeep.fup,             # data
  "DTXSID" = "dsstox_sid" # new_name = old_name
)
# join prediction tables by chemical identifier
pradeep_full <- dplyr::full_join(
  pradeep.clint, # clint data
  pradeep.fup,   # fup data
  by = 'DTXSID'  # chemical ID
) %>%
  dplyr::left_join(.,             # clint and fup data
                   pradeep.chem,  # chemical information data
                   by = "DTXSID") # chemical ID

pradeep2020 <- dplyr::select(
  pradeep_full, # data
  c('DTXSID',"CASRN",'pred_clint_rf','Consensus (SVM,RF)') # vars to keep
)

pradeep2020.api <- get_cheminfo_from_search(pradeep2020$DTXSID)
pradeep2020 <- merge(pradeep2020[,c(1,3,4)],
                      pradeep2020.api[,c("DTXSID","CAS")],
                      by.x="DTXSID",
                      by.y="DTXSID",
                      all.x=TRUE)
colnames(pradeep2020)[colnames(pradeep2020)=="CAS"] <- "CASRN"

# Store the chemical physprop so that the chemicals are registered, but don't add Fup and Clint yet:
chem.physical_and_invitro.data <- add_chemtable(pradeep2020,
                                                current.table = chem.physical_and_invitro.data, 
                                                data.list = list(CAS = "CASRN",
                                                                 DTXSID = "DTXSID",
                                                                 MW= "pred_clint_rf"
                                                ),
                                                species="Human",
                                                overwrite=FALSE,
                                                reference="Pradeep 2020 QSPR") #
# END pradeep2020 Creation
#

# Tess 2023 Data
cat("\nLoading HTTK data from Tess 2023\n")
tess <- as.data.frame(readxl::read_xlsx("Tess-2023-SupTable2.xlsm",skip=2))
tess <- fix_ids(tess, search.col="Compound Name", cas.col="CASRN", add.dtxsid = TRUE)
chem.physical_and_invitro.data <- add_chemtable(tess, 
                                                current.table=chem.physical_and_invitro.data,
                                                data.list = list(
                                                  Compound = 'Compound Name',
                                                  CAS = 'CASRN', 
                                                  DTXSID = 'DTXSID',
                                                  Clint = 'hts\r\nhHEP\r\nCLint,app',
                                                  Funbound.plasma = 'fu,p',
                                                  Rblood2plasma = "Rbp"),
                                                reference = 'Tess 2023',
                                                species = "Human",
                                                overwrite = FALSE)
# A relay assay was used for slow metabolism chemicals:
chem.physical_and_invitro.data <- add_chemtable(tess, 
                                                current.table=chem.physical_and_invitro.data,
                                                data.list = list(
                                                  Compound = 'Compound Name',
                                                  CAS = 'CASRN', 
                                                  DTXSID = 'DTXSID',
                                                  Clint = "relay\r\nhHEP\r\nCLint,app"),
                                                reference = 'Tess 2023',
                                                species = "Human",
                                                overwrite = FALSE)

# Jones 2022 Data
cat("\nLoading HTTK data from Jones 2022\n")
jones2022 <- as.data.frame(readxl::read_xlsx("Jones-2022-SupTable1.xlsx"))
jones2022 <- fix_ids(jones2022, search.col="Drug", cas.col="CASRN", add.dtxsid = TRUE)
# Clint provided in units of ml/min/kg BW
# Paper used 135 10^6 hep / g liver
# Paper used 25.7 g liver / kg BW
jones2022$clint.ulpminpmill <- signif(as.numeric(jones2022[,"Clint (mL/min/kg)"])*
                                        1000/25.7/135,
                                      3)
chem.physical_and_invitro.data <- add_chemtable(jones2022, 
                                                current.table=chem.physical_and_invitro.data,
                                                data.list = list(
                                                  Compound = 'Drug',
                                                  CAS = 'CASRN', 
                                                  DTXSID = 'DTXSID',
                                                  Clint = 'clint.ulpminpmill',
                                                  Funbound.plasma = 'fu,p'),
                                                reference = 'Jones 2022',
                                                species = "Human",
                                                overwrite = FALSE)

#
# Mamada 2021 data
#
cat("\nLoading HTTK data from Mamada 2021\n")
mamada1 <- as.data.frame(read_excel("data/Mamada2021-SupplementalTables.xlsx",
                         sheet="Table S1",
                         skip=1))
# Clean up compound names:
# Get rid of trailing "a,b"
mamada1$compound <- gsub("a,b","",mamada1$compound)
# Get rid of trailing "a" or "b"
mamada1[substrRight(mamada1$compound,1) %in% c("a","b"),
        "compound"] <-
  sapply(mamada1[substrRight(mamada1$compound,1) %in% c("a","b"),
                 "compound"], function(x) substr(x,1,nchar(x)-1))
mamada2 <- as.data.frame(read_excel("data/Mamada2021-SupplementalTables.xlsx",
                         sheet="Table S2",
                         skip=1))
# Get rid of trailing "a"
mamada2[substrRight(mamada2$compound,1)=="a",
        "compound"] <-
  sapply(mamada2[substrRight(mamada2$compound,1)=="a",
                 "compound"], function(x) substr(x,1,nchar(x)-1))
mamada1 <- fix_ids(mamada1, search.col="compound", add.cas=TRUE, add.dtxsid = TRUE)
mamada2 <- fix_ids(mamada2, search.col="compound", add.cas=TRUE, add.dtxsid = TRUE)
chem.physical_and_invitro.data <- add_chemtable(mamada1, 
                                                current.table=chem.physical_and_invitro.data,
                                                data.list = list(
                                                  Compound = 'compound',
                                                  CAS = 'CAS', 
                                                  DTXSID = 'DTXSID',
                                                  Rblood2plasma = "Rb_Human",
                                                  Funbound.plasma = 'fp_Human'),
                                                reference = 'Mamada 2021',
                                                species = "Human",
                                                overwrite = FALSE)
chem.physical_and_invitro.data <- add_chemtable(mamada2, 
                                                current.table=chem.physical_and_invitro.data,
                                                data.list = list(
                                                  Compound = 'compound',
                                                  CAS = 'CAS', 
                                                  DTXSID = 'DTXSID',
                                                  Rblood2plasma = "Rb_Human"),
                                                reference = 'Mamada 2021',
                                                species = "Human",
                                                overwrite = FALSE)

#
# Cai 2026 data:
#
cat("\nLoading HTTK data from Cai 2026\n")
cai2026 <- as.data.frame(read_excel("data/Cai-2026-SupTable1.xlsx", skip=2))
cai2026$Analyte <- sapply(strsplit(cai2026[,"Drug measured"], " \\("),
                          function(x) x[[1]])
cai2026 <- fix_ids(cai2026, search.col="Analyte", add.cas=TRUE, add.dtxsid = TRUE)
clean_cai_col <- function(table.in, originalcolname, newcolname)
{
  table.out <- table.in
  
  table.out[,newcolname] <- sapply(strsplit(table.out[,originalcolname], "±"),
                            function(x) x[[1]])
  table.out[,newcolname] <- sapply(strsplit(table.out[,newcolname], ": "),
                          function(x) ifelse(length(x) > 1, x[[1]][2], x[[1]][1]))
  table.out[,newcolname] <- gsub(" ","", table.out[,newcolname])
  table.out[,newcolname] <- gsub("~","", table.out[,newcolname])
  table.out[,newcolname] <- gsub("%","", table.out[,newcolname])
  table.out[,newcolname] <- sapply(strsplit(table.out[,newcolname], "\\("),
                          function(x) x[[1]])
  table.out[,newcolname] <- sapply(strsplit(table.out[,newcolname], ";"),
                          function(x) ifelse( length(x) > 0, x[[1]], NA))
  table.out[,newcolname] <- sapply(table.out[,newcolname], function(x)
                          ifelse(regexpr("-",x)!=-1, # first type of dash
                            (as.numeric(strsplit(x,"-")[[1]][1]) +
                              as.numeric(strsplit(x,"-")[[1]][2]))/2,
                            ifelse(regexpr("–",x)!=-1, # second type of dash
                              (as.numeric(strsplit(x,"–")[[1]][1]) +
                                as.numeric(strsplit(x,"–")[[1]][2]))/2,
                              ifelse(regexpr("—",x)!=-1, # third type of dash,
                                     (as.numeric(strsplit(x,"—")[[1]][1]) +
                                        as.numeric(strsplit(x,"—")[[1]][2]))/2,       
                              as.numeric(x)))))
  table.out[,newcolname] <- signif(table.out[newcolname], 3)
  return(table.out)
}
cai2026 <- clean_cai_col(cai2026, "Bioavailability (ORAL)", "Foral")
cai2026$Foral <- signif(cai2026$Foral/100, 3)
cai2026 <- clean_cai_col(cai2026, "Urinary Excretion", "UEF")
cai2026$UEF <- signif(cai2026$UEF/100, 3)
cai2026 <- clean_cai_col(cai2026, "Plasma Bound", "Fbound")
cai2026$Fup <- signif(1-cai2026$Fbound/100, 3)
cai2026 <- clean_cai_col(cai2026, "Total Clearance", "Cltot.mLpminpkg")
cai2026 <- clean_cai_col(cai2026, "Volume of Distribution", "Vdist.Lpkg")
cai2026 <- clean_cai_col(cai2026, "Half Life", "Thalf.h")
cai2026[!(regexpr("day", tolower(cai2026[, "Half Life"])) %in% c(NA, -1)), "Thalf.h"] <-
  cai2026[!(regexpr("day", tolower(cai2026[, "Half Life"])) %in% c(NA, -1)), "Thalf.h"] * 24
chem.physical_and_invitro.data <- add_chemtable(cai2026, 
                                                current.table=chem.physical_and_invitro.data,
                                                data.list = list(
                                                  Compound = "Analyte",
                                                  CAS = 'CAS', 
                                                  DTXSID = 'DTXSID',
                                                  Foral = "Foral",
                                                  Funbound.plasma = "Fup"),
                                                reference = 'Cai 2026',
                                                species = "Human",
                                                overwrite = FALSE)

# 
# Ellison 2026 Tox Model Animal Clint Data
#
cat("\nLoading HTTK data from Ellison 2026\n")
Ellison2026 <- as.data.frame(read_excel("data/Ellison2026-Supplemental.xlsx",sheet=4,skip=2))
Ellison2026 <- subset(Ellison2026, `Test Conc` == 0.1)
Ellison2026[, "HEP\r\nClInt\r\n (µl/min/10^6)"] <- 
  as.numeric(unlist(Ellison2026[, "HEP\r\nClInt\r\n (µl/min/10^6)"]))
Ellison2026[Ellison2026[,"Is Slope \r\nNon-Zero?\r\nHEP"]=="N", 
            "HEP\r\nClInt\r\n (µl/min/10^6)"] <- 0
Ellison2026[Ellison2026[,"HEP\r\nClInt\r\n (µl/min/10^6)"] < 0, 
            "HEP\r\nClInt\r\n (µl/min/10^6)"] <- 0

chem.physical_and_invitro.data <- add_chemtable(Ellison2026, 
                                                current.table=chem.physical_and_invitro.data,
                                                data.list = list(
                                                  Compound = "Test Chemical",
                                                  CAS = 'CAS', 
                                                  DTXSID = 'DTXSID',
                                                  Clint = "HEP\r\nClInt\r\n (µl/min/10^6)",
                                                  Species = "Species"
                                                  ),
                                                reference = 'Ellison 2026',
                                                overwrite = FALSE)

#
# Huth 2026 Oral absorption
#
cat("\nLoading HTTK data from Huth 2026\n")
Huth2026 <- as.data.frame(read_excel("data/huth-etal-2026-suppl-data.xlsx",sheet=1,skip=0))
Huth2026 <- subset(Huth2026, !is.na(Drug))
Huth2026 <- fix_ids(Huth2026, search.col="Drug", add.dtxsid = TRUE)

chem.physical_and_invitro.data <- add_chemtable(Huth2026 , 
                                                current.table=chem.physical_and_invitro.data,
                                                data.list = list(
                                                  Compound = "Drug",
                                                  CAS = 'CAS', 
                                                  DTXSID = 'DTXSID',
                                                  Foral = "F"
                                                ),
                                                species="Human",
                                                reference = 'Huth 2026',
                                                overwrite = FALSE)

#
# Kazmi 2026 Highly Bound Fup Consortium Study
#
cat("\nLoading HTTK data from Kazmi 2026\n")
Kazmi2026 <- as.data.frame(read_excel("data/kazmi-etal-suppl2.xlsx",sheet=1,skip=0))
Kazmi2026 <- fix_ids(Kazmi2026, search.col="Compound ID", add.dtxsid = TRUE)
Kazmi2026 <- Kazmi2026 |> 
  group_by(`Compound ID`,CAS,DTXSID) |> 
  summarise(mean_Fup = mean(as.numeric(`Percent Free (in 100% Plasma)`), na.rm = TRUE)/100)

chem.physical_and_invitro.data <- add_chemtable(Kazmi2026, 
                                                current.table=chem.physical_and_invitro.data,
                                                data.list = list(
                                                  Compound = "Compound ID",
                                                  CAS = 'CAS', 
                                                  DTXSID = 'DTXSID',
                                                  Funbound.plasma = "mean_Fup"
                                                ),
                                                species="Human",
                                                reference = 'Kazmi 2026',
                                                overwrite = TRUE)

# 
# Gogola 2025 Precision fup measurement for highly bound chemicals
#
cat("\nLoading HTTK data from Gogola 2025\n")
Gogola2025 <- as.data.frame(read_excel("data/Gogola-2025-Table3.xlsx",sheet=1,skip=0))
Gogola2025 <- subset(Gogola2025, !is.na(Compound))
# Use standard errors to calculate confidence interval:
Gogola2025[,"Fup"] <- unlist(lapply(lapply(strsplit(Gogola2025[,3], "±"), 
                                function(x) as.numeric(gsub(" ","",gsub(" ","",x)))), 
                         function(x) paste(x[1],x[1]-1.96*x[2],x[1]+1.96*x[2],sep=",")))
Gogola2025 <- fix_ids(Gogola2025, search.col="Compound",add.dtxsid = TRUE)

chem.physical_and_invitro.data <- add_chemtable(Gogola2025, 
                                                current.table=chem.physical_and_invitro.data,
                                                data.list = list(
                                                  Compound = "Compound",
                                                  CAS = 'CAS', 
                                                  DTXSID = 'DTXSID',
                                                  Funbound.plasma = "Fup"
                                                ),
                                                species="Human",
                                                reference = 'Gogola 2025',
                                                overwrite = TRUE)

#
#
#
#
#
#
#
#
#
# ADD NEW DATA HERE:


#
#
#
#
#
#
#
#
#
#
# STOP ADDING NEW DATA AFTER THIS, SUBSEQUENT CODE IS TO INTERACT WITH DASHBOARD
#
#
#
#
#
#
#
#
#
#

#
#
# Summarize how many chemicals
#
#
cat(paste0("\nThere are ", 
           length(unique(c(chem.physical_and_invitro.data$chemprop$chem_id_fk,
                           chem.physical_and_invitro.data$invitrotk$chem_id_fk))), 
           " chemicals with at least partial phys-chem and in vitro data.\n"))

#
# GET NEW PHYSCHEM PROPERTIES IF POSSIBLE
#

cat("Start refining chemical propeties...\n")

# Find DTXSIDs for chemicals that don't have them
cheminfo.by.name <- NULL
cheminfo.by.cas <- NULL
NODTXSID.table <- chem.physical_and_invitro.data$chemicals |> 
  filter(is.na(DTXSID))
cat(paste0("There are ", 
           nrow(NODTXSID.table), 
           " chemicals with missing DTXSID.\n"))
if (nrow(NODTXSID.table)>0)
{
  cat("Looking up missing DTXSID by CAS with API...\n")
  cheminfo.by.cas <- get_cheminfo_from_search(NODTXSID.table$CASRN)

  # Find chemicals where CAS did not give a DTXSID: 
  NOCAS.table <- subset(NODTXSID.table,
                        CASRN %in% subset(cheminfo.by.cas, is.na(DTXSID))$searchValue)
  if (nrow(NOCAS.table)>0)
  {
    NOCAS.table <- merge(NOCAS.table,
                       chem.physical_and_invitro.data$synonyms,
                       by.x="chem_id",
                       by.y="chem_id_fk",
                       all.x=TRUE)
    if (any(!is.na(NOCAS.table$synonym_formal)))
    {
       cat("Looking up missing DTXSID by Compound Name with API...\n")
       cheminfo.by.name <- get_cheminfo_from_search(NOCAS.table$synonym_formal)
    } 
  }
}
  
if (!is.null(cheminfo.by.cas))
  chem.physical_and_invitro.data <- add_chemtable(cheminfo.by.cas,
                          current.table = chem.physical_and_invitro.data,
                          data.list = list(
                            Compound = "Compound",
                            CAS = 'CAS', 
                            DTXSID = 'DTXSID'
                          ),
                          reference="CCD")

if (!is.null(cheminfo.by.name))
  chem.physical_and_invitro.data <- add_chemtable(cheminfo.by.name,
                                                       current.table = chem.physical_and_invitro.data,
                                                       data.list = list(
                                                         Compound = "Compound",
                                                         CAS = 'CAS', 
                                                         DTXSID = 'DTXSID'
                                                       ),
                                                       reference="CCD")

cat("There are",nrow(subset(chem.physical_and_invitro.data$chemicals,is.na(DTXSID))),
    "chemicals with missing DTXSID after API lookup.\n")

#
#
# Obtain chemical properties using R Package ctxR
#
#
cat("\nLoad phys-chem properties for all chemicals from API based on DTXSID...\n")
CCD <- as.data.frame(get_chemical_details_batch(
         DTXSID=chem.physical_and_invitro.data$chemicals$DTXSID, 
         Projection = 'chemicaldetailall'))

# Calculate log10 Henry's law constant:
CCD[,"logHenry_calc"] <- log10(as.numeric(CCD[,
  "henrysLawAtm"]))
# Calculate log10 water solubility:
CCD[,"logWSol_calc"] <- log10(as.numeric(CCD[,
  "waterSolubilityOpera"]))
#calculate water:air partition coefficient (Kwa = Koa / Kow):
CCD[,"LogPwa_calc"] <- CCD[,"octanolAirPartitionCoeff"] - 
                       CCD[,"octanolWaterPartition"]
  
# Set a reasonable precision for numbers:
CCD <- set.precision(CCD)

# No duplicated values:
CCD <- subset(CCD, !duplicated(CCD))

chem.physical_and_invitro.data <- suppressWarnings(add_chemtable(CCD,
  current.table = chem.physical_and_invitro.data,
  data.list=list(
    CAS='casrn',
    Compound="preferredName",
    DTXSID="dtxsid",
    MW='averageMass',
    SMILES.desalt='qsarReadySmiles',
    Formula="molFormula",
    logP="octanolWaterPartition",
    logHenry = "logHenry_calc",
    logWSol = "logWSol_calc",
    logPwa = "LogPwa_calc",
    #pKa_Donor="pkaaOperaPred",
    #pKa_Accept="pkabOperaPred",
    MP = "meltingPointDegcOperaPred"
  ),                                                                        
  reference="CCD",
  overwrite=TRUE
  )
  )
 
PhysChem.ref <- paste('Chemical Insights API', Sys.Date())

#
#
# pKa's aren't quite right on the API yet, wherever possible
# use values predicted by ChemAxon (From Caroline Stevens)
#
# Important to recall that in the case of pKa, "NA" is a prediction that there
# is no ionization and does not necessarily mean that that there is no 
# prediction. So we need to check if there is a "NA" and a reference (which means
# that the given reference predicted no ionization) vs. "NA" and no reference
# (which means no prediction has been attempted for that chemical. #
#
#
cat("\nReading HTTK-AllChems_pKa.xlsx\n")
chemaxon.preds <- as.data.frame(
  read_excel("HTTK-AllChems_pKa.xlsx",
             sheet="ChemAxon",
             skip=1))
# Acidic/donor electrons:
chemaxon.preds$pKa_Donor <- apply(chemaxon.preds, 1, function(x) 
  paste(
    signif(as.numeric(x["apKa1"]),3),
    signif(as.numeric(x["apKa2"]),3),
    signif(as.numeric(x["apKa3"]),3),
    signif(as.numeric(x["apKa4"]),3),
    signif(as.numeric(x["apKa5"]),3),
    signif(as.numeric(x["apKa6"]),3),
    sep=","))
chemaxon.preds$pKa_Donor <- gsub(",NA","",chemaxon.preds$pKa_Donor)
chemaxon.preds$pKa_Donor <- gsub("NA"," ",chemaxon.preds$pKa_Donor)
# Basic/acceptor electrons:
chemaxon.preds$pKa_Accept <- apply(chemaxon.preds, 1, function(x) 
  paste(
    signif(as.numeric(x["bpKa1"]),3),
    signif(as.numeric(x["bpKa2"]),3),
    signif(as.numeric(x["bpKa3"]),3),
    signif(as.numeric(x["bpKa4"]),3),
    signif(as.numeric(x["bpKa5"]),3),
    signif(as.numeric(x["bpKa6"]),3),
    sep=","))
chemaxon.preds$pKa_Accept <- gsub(",NA","",chemaxon.preds$pKa_Accept)
chemaxon.preds$pKa_Accept <- gsub("NA"," ",chemaxon.preds$pKa_Accept)
chemaxon.preds <- fix_ids(chemaxon.preds, cas.col = "CAS #")
chem.physical_and_invitro.data <- add_chemtable(
  chemaxon.preds,
  current.table = chem.physical_and_invitro.data,
  data.list=list(CAS='CAS #',
    pKa_Donor="pKa_Donor",
    pKa_Accept="pKa_Accept"
    ),
  reference="ChemAxon",
  overwrite=TRUE)

#
#
# Dashboard API is missing predictions for some chemicals, so add these in
# from manual run of OPERA
#
#
missing.physchem <- chem.physical_and_invitro.data$chemprop %>%
  filter(property %in% c("logHenry", "MW", "logP", "pKa_Accept", "pKa_Donor")) %>%
  distinct(chem_id_fk, property) %>%
  group_by(chem_id_fk) %>%
  filter(n_distinct(property) < 5) %>%
  ungroup() %>%
  distinct(chem_id_fk) %>%
  left_join(chem.physical_and_invitro.data$chemicals, by = c("chem_id_fk" = "chem_id"))

missing.with.smiles <- subset(missing.physchem, !is.na(SMILES.desalt))[,c("SMILES.desalt","DTXSID")]
cat(paste0("\nThere are ",nrow(missing.with.smiles),
           " chemicals with missing phys-chem properties that have SMILES to allow OPERA predictions.\n"))
if (nrow(missing.with.smiles)>0)
{
    write.table(missing.with.smiles,
              file="HTTK-MissingPhysChem.smi",
              row.names=FALSE,
              sep="\t",
              col.names=FALSE,
              quote=FALSE)
  cat("Make OPERA predictions for chemicals with no API properties using HTTK-MissingPhysChem.smi\n")
  browser()
  OPERA.VERSION <- "2.9"
  cat(paste("Reading HTTK-MissingPhysChem-smi_OPERA",OPERA.VERSION,"Pred.csv\n",sep=""))
  opera.preds <- read.csv(paste(
    "HTTK-MissingPhysChem-smi_OPERA",OPERA.VERSION,"Pred.csv",sep=""))
  
  #
  # Convert parameters to expected form:
  #
  # Calculate water:air partition coefficient (Kwa = Koa / Kow) using log10 
  # values -- logPwa = logKoa - logKow:
  opera.preds[,"LogPwa_calc"] <- opera.preds[,"LogKOA_pred"] - 
    opera.preds[,"LogP_pred"]
  
  # Set a reasonable precision for numbers:
  opera.preds <- set.precision(opera.preds)

  #
  # Clean up pKa predictions (must run after set precision):
  #
  opera.preds[is.na(opera.preds$pKa_a_pred),"pKa_a_pred"] <- " "
  opera.preds[is.na(opera.preds$pKa_b_pred),"pKa_b_pred"] <- " "
  opera.preds <- fix_ids(opera.preds, cas.col = "MoleculeID")
  
  chem.physical_and_invitro.data <- add_chemtable(
    opera.preds,
    current.table = chem.physical_and_invitro.data,
    data.list=list(CAS='MoleculeID',
                   MW='MolWeight',
                   logP="LogP_pred",
                   logHenry = "LogHL_pred",
                   logWSol = "LogWS_pred",
                   MP = "MP_pred",
                   logPwa = "LogPwa_calc",
                   pKa_Donor = "pKa_a_pred",
                   pKa_Accept = "pKa_b_pred"
    ),
    reference=paste("OPERAv",OPERA.VERSION,sep="")
    )
  missing.physchem <- chem.physical_and_invitro.data$chemprop %>%
    filter(property %in% c("logHenry", "MW", "logP", "pKa_Accept", "pKa_Donor")) %>%
    distinct(chem_id_fk, property) %>%
    group_by(chem_id_fk) %>%
    filter(n_distinct(property) < 5) %>%
    ungroup() %>%
    distinct(chem_id_fk) %>%
    left_join(chem.physical_and_invitro.data$chemicals, by = c("chem_id_fk" = "chem_id"))
  cat(paste0("There are now ",nrow(missing.physchem),
             " chemicals with missing phys-chem properties.\n"))
}

#
# Add nitrite phys-chem to HTTK:
#
nitrite.pchem <- data.frame(
    CAS='14797-65-0',
    Compound="Nitrite ion",
    DTXSID="DTXSID5024219",
    logP=-5.00e-3,
    logHenry = 2.06E-07, # Abdollah Encyclopedia of Toxicology 2014
    logWSol = 4.80,
    pKa_Donor=" ",
    pKa_Accept=3.15,
    MP = 220,
    MW = 46.006
  )

chem.physical_and_invitro.data <- add_chemtable(nitrite.pchem,
  current.table = chem.physical_and_invitro.data,
  data.list=list(
    CAS = "CAS",
    Compound = "Compound",
    DTXSID = "DTXSID",
    logP = "logP",
    logHenry = "logHenry",
    logWSol = "logWSol",
    pKa_Donor="pKa_Donor",
    pKa_Accept="pKa_Accept",
    MP = "MP",
    MW = "MW"
    ),                                                                        
  reference="CCD",
  overwrite=FALSE)
#
# Add cacodylic acid phys-chem to HTTK:
#

# From CCD June 2026:
cacodylicacid.pchem <- data.frame(
  CAS="75-60-5",
  Compound="Cacodylic Acid",
  DTXSID="DTXSID7020508",
  logP=-1.06, # ACD/Labs
  logHenry = -Inf, # Texas Natural Resource Conservation Commission, 1998
  logWSol = log10(14.5), # Opera 2.8 experimental
  pKa_Donor=6.3, # ACD/Labs
  pKa_Accept=" ",
  MP = 195,
  MW = 137.998 
)

chem.physical_and_invitro.data <- add_chemtable(cacodylicacid.pchem,
                                                current.table = chem.physical_and_invitro.data,
                                                data.list=list(
                                                  CAS = "CAS",
                                                  Compound = "Compound",
                                                  DTXSID = "DTXSID",
                                                  logP = "logP",
                                                  logHenry = "logHenry",
                                                  logWSol = "logWSol",
                                                  pKa_Donor="pKa_Donor",
                                                  pKa_Accept="pKa_Accept",
                                                  MP = "MP",
                                                  MW = "MW"
                                                ),                                                                        
                                                reference="CCD",
                                                overwrite=FALSE)

#
#
# Annotate important chemicals classes as concatenated list:
#
#
cat("\nAnnotate PFAS chemical class...\n")
PFAS <- subset(PFAS, DTXSID %in% chem.physical_and_invitro.data$chemicals$DTXSID)
PFAS$Chemical.Class <- "PFAS"
dawson2023$Chemical.Class <- "PFAS"

chem.physical_and_invitro.data <- add_chemtable(
  PFAS,
  current.table = chem.physical_and_invitro.data,
  data.list = list(
   DTXSID = 'DTXSID',
   Chemical.Class = "Chemical.Class"
  ),
  reference="CCD")
chem.physical_and_invitro.data <- add_chemtable(subset(dawson2023,!duplicated(DTXSID)),
                                                     current.table = chem.physical_and_invitro.data,
                                                     data.list = list(
                                                       DTXSID = 'DTXSID',
                                                       Chemical.Class = "Chemical.Class"
                                                     ),
                                                     reference="Dawson 2023")

chem.physical_and_invitro.data <- add_chemtable(data.frame(
    DTXSID="DTXSID30395037",
    Chemical.Class="PFAS"
  ),
  current.table = chem.physical_and_invitro.data,
  data.list = list(
   DTXSID = 'DTXSID',
   Chemical.Class = "Chemical.Class"
  ),
  reference="Dawson 2023")

#
#
# Find chemical names
#
#
cat("\nRemove synonyms that contain \"dtxsid\"...\n")
chem.physical_and_invitro.data$synonyms <-
  chem.physical_and_invitro.data$synonyms |>
  filter(regexpr("dtxsid",synonym_text  )==-1)

cat("\nLook up preferred name for all chemicals by DTXSID and add as synonym...\n")
names.by.dtxsid <- chemical_equal_batch(
  word_list=chem.physical_and_invitro.data$chemicals$DTXSID)
chem.physical_and_invitro.data <- add_chemtable(
  names.by.dtxsid,
  current.table = chem.physical_and_invitro.data,
  data.list = list(
   Compound = "preferredName",
   CAS = 'casrn', 
   DTXSID = 'dtxsid'
  ),
  reference="CCD")

no.name <- chem.physical_and_invitro.data$chemicals |>
  filter( !(chem_id %in% 
              chem.physical_and_invitro.data$synonyms$chem_id_fk))

if (nrow(no.name)>0)
{
  cat(paste0(dim(no.name)[1],
             " chemicals have no names in synonyms and will be looked up by CAS with API...\n"))
  names.by.cas <- chemical_equal_batch(word_list=no.name$CASRN)
  chem.physical_and_invitro.data <- add_chemtable(names.by.cas,
                                                       current.table = chem.physical_and_invitro.data,
                                                       data.list = list(
                                                         Compound = "preferredName",
                                                         CAS = 'casrn', 
                                                         DTXSID = 'dtxsid'
                                                       ),
                                                       reference="CCD")
  no.name <- chem.physical_and_invitro.data$chemicals |>
    filter( !(chem_id %in% 
                chem.physical_and_invitro.data$synonyms$chem_id_fk))
}

no.name <- chem.physical_and_invitro.data$chemicals |>
  filter( !(chem_id %in% 
              chem.physical_and_invitro.data$synonyms$chem_id_fk))  
cat(paste0(dim(no.name)[1]," chemicals with no name in synonyms remaining...\n"))

# Resolve duplicate synonyms t using CCD DTXSID match to name:
duplicate_synonyms <- chem.physical_and_invitro.data$synonyms %>%
  group_by(synonym_text) %>%
  filter(n_distinct(chem_id_fk) > 1) %>%
  arrange(synonym_text, chem_id_fk) %>%
  ungroup() %>%
  left_join(chem.physical_and_invitro.data$chemicals, by=c("chem_id_fk"="chem_id"))

name.by.dtxsid <- chemical_equal_batch(word_list =
                                         unique(duplicate_synonyms$DTXSID))
name.by.dtxsid$synonym <- sapply(name.by.dtxsid$preferredName, normalize_synonym)
bad.synonyms <- name.by.dtxsid$synonym[duplicated(name.by.dtxsid$synonym)] 

# Remove synonyms that just don't work:
chem.physical_and_invitro.data$synonyms <-
  chem.physical_and_invitro.data$synonyms |>
  filter(!(synonym_text %in% duplicate_synonyms$synonym_text))

# Add back the correct synonyms:
good.synonyms <- subset(name.by.dtxsid, !(synonym %in% bad.synonyms))
chem.physical_and_invitro.data <- add_chemtable(
  good.synonyms,
  current.table = chem.physical_and_invitro.data,
  data.list = list(
    Compound = "preferredName",
    CAS = 'casrn', 
    DTXSID = 'dtxsid'
  ),
  reference="CCD")  

#
#
# CREATE .SMI FILE FOR ALL CHEMICALS (Not needed currently, but just in case)
#
#

cat(paste0("\nAfter auto-curation there are now ", 
            length(unique(c(chem.physical_and_invitro.data$chemprop$chem_id_fk,
                            chem.physical_and_invitro.data$invitrotk$chem_id_fk))), 
            " chemicals with at least partial phys-chem and in vitro data.\n"))

write.table(subset(chem.physical_and_invitro.data$chemicals, 
                   !is.na(SMILES.desalt))[,c("SMILES.desalt","CASRN")],
  file="HTTK-AllChems.smi",
  row.names=FALSE,
  sep="\t",
  col.names=FALSE,
  quote=FALSE)
cat("Chemical QSAR-ready SMILES written to HTTK-AllChems.smi")
cat(" use that file to generate phys-chem properties including pKa.\n")

#
#
#
# END TABLE chem.physical_and_invitro.data 
#
#
#



#
# Create dawson2021 QSPR predictions table
#

dawson2021_full <- merge(dawson.clint[, c(
  "MoleculeID", "CASRN", 
  "ClintPredictBin_MD", 
  "ClintPredictBin_SD",
  "Outlier")],
  dawson.fup[, c(
    "MoleculeID", "CASRN", "Fup.RF.pred", "Outlier")],
  by="MoleculeID")

dawson.nocas <- subset(dawson2021_full, CASRN.x=="")
cat("Looking up missing Dawson CASRN by DTXSID with API...\n")
dawson.newcas <- chemical_equal_batch(word_list=dawson.nocas$MoleculeID)
# Assign new CAS where we found them:
for (this.cas in unique(dawson.newcas$casrn))
  if (!is.na(this.cas))
  {
    this.new.index <- which(dawson.newcas$casrn == this.cas)
    this.main.index <- which(dawson2021_full$MoleculeID == dawson.newcas[this.new.index, "searchValue"])
    dawson2021_full[this.main.index, "CASRN.x"] <-
      this.cas
  }
# Eliminate Chembl data without other chemical identifiers:
dawson2021_full <-subset(dawson2021_full,CASRN.x!="")

dawson2021      <- dawson2021_full[,c("CASRN.x",
                                      "ClintPredictBin_MD", 
                                      "ClintPredictBin_SD",
                                      "Outlier.x",
                                      "Fup.RF.pred",
                                      "Outlier.y"
)]

colnames(dawson2021) <- c("CASRN",
                          "QSAR_Clint","QSAR_Clint_SD","Clint QSAR AD Outlier",
                          "QSAR_Fup","Fup QSAR AD Outlier")

dawson2021 <- subset(dawson2021,!duplicated(CASRN))

for (this.col in c("QSAR_Clint", "QSAR_Clint_SD", "QSAR_Fup"))
{
  dawson2021[,this.col] <- signif(dawson2021[,this.col],3) 
}

#
# END dawson2021 Creation
#

#
# CREATE TABLE Wetmore.data
#

cat("Creating table Wetmore.data...\n")
Wetmore.data <- as.data.frame(
  read_excel("Supp_Table_8_SimCyp_IVIVE_input_output_083011.xls",skip=1))

Wetmore.data.1 <- Wetmore.data[Wetmore.data[,"Concentration..uM."]==1,]
Wetmore.data.10 <- Wetmore.data[Wetmore.data[,"Concentration..uM."]==10,]
Wetmore.data.abridged <- NULL
Wetmore.data.1.CASlist <- unique(Wetmore.data.1[,"CASRN"])
Wetmore.data.10.CASlist <- unique(Wetmore.data.10[,"CASRN"])
good.cols <- c(1:19)
for (this.CAS in unique(Wetmore.data[,"CASRN"]))
{
  if (this.CAS %in% Wetmore.data.1.CASlist) Wetmore.data.abridged <- 
    rbind(Wetmore.data.abridged,
    Wetmore.data.1[Wetmore.data.1[,"CASRN"]==this.CAS,good.cols][1,])
  if (this.CAS %in% Wetmore.data.10.CASlist) Wetmore.data.abridged <- 
    rbind(Wetmore.data.abridged,
    Wetmore.data.10[Wetmore.data.10[,"CASRN"]==this.CAS,good.cols][1,])
}
Wetmore.data.abridged <- cbind(Wetmore.data.abridged,"Human")
colnames(Wetmore.data.abridged)[20] <- "Species"
Wetmore.data.abridged$Reference <- "Wetmore 2012"

Wetmore.rat.data <- as.data.frame(
  read_excel("toxsci_12_0787_File012.xls",skip=4))
Wetmore.rat.data.1 <- Wetmore.rat.data[Wetmore.rat.data[,"Conc.uM."]==1,]
Wetmore.rat.data.10 <- Wetmore.rat.data[Wetmore.rat.data[,"Conc.uM."]==10,]
Wetmore.rat.data.abridged <- NULL
Wetmore.rat.data.1.CASlist <- unique(Wetmore.rat.data.1[,"CASRN"])
Wetmore.rat.data.10.CASlist <- unique(Wetmore.rat.data.10[,"CASRN"])
good.cols <- c(1,2,3,4,9,9,5,10,6,11,7,8,12,15,16)
for (this.CAS in unique(Wetmore.rat.data[,"CASRN"]))
{
  if (this.CAS %in% Wetmore.rat.data.1.CASlist) Wetmore.rat.data.abridged <- rbind(Wetmore.rat.data.abridged,Wetmore.rat.data.1[Wetmore.rat.data.1[,"CASRN"]==this.CAS,good.cols][1,])
  if (this.CAS %in% Wetmore.rat.data.10.CASlist) Wetmore.rat.data.abridged <- rbind(Wetmore.rat.data.abridged,Wetmore.rat.data.10[Wetmore.rat.data.10[,"CASRN"]==this.CAS,good.cols][1,])
}

Wetmore.rat.data.abridged[,5] <- Wetmore.rat.data.abridged[,5]*100
Wetmore.rat.data.abridged <- cbind(Wetmore.rat.data.abridged,NA)
Wetmore.rat.data.abridged <- cbind(Wetmore.rat.data.abridged,NA)
Wetmore.rat.data.abridged <- cbind(Wetmore.rat.data.abridged,NA)
Wetmore.rat.data.abridged <- cbind(Wetmore.rat.data.abridged,NA)
Wetmore.rat.data.abridged <- cbind(Wetmore.rat.data.abridged,"Rat")
Wetmore.rat.data.abridged[,18] <- Wetmore.rat.data.abridged[,15]
Wetmore.rat.data.abridged[,15] <- Wetmore.rat.data.abridged[,14]
Wetmore.rat.data.abridged[,14] <- NA
Wetmore.rat.data.abridged$Reference <- "Wetmore 2013"
colnames(Wetmore.rat.data.abridged) <- colnames(Wetmore.data.abridged)

Wetmore.data <- rbind(Wetmore.data.abridged,Wetmore.rat.data.abridged)
colnames(Wetmore.data)[2] <- "CAS"

#Get rid of mixture milbemectin:
Wetmore.data <- Wetmore.data[Wetmore.data$CAS!="51596-11-3",]

WetmorePhaseII.css.table <- read_excel("Supp_Table_4_122914.xlsx",sheet=5,skip=0)

for (this.cas in unique(WetmorePhaseII.css.table$CASRN))
{
  this.row <- Wetmore.data[1,]
  this.row[] <- NA
  this.row["Species"] <- "Human"
  fub.index <- which(WetmorePhaseII.fup.table$CAS == this.cas)[1]
  clint.index <- which(WetmorePhaseII.clint.table$X.1 == this.cas)[1]
  this.row["Compound"] <- WetmorePhaseII.fup.table[fub.index,"Name"]
  this.row["CAS"] <- this.cas
  this.row["Reference"] <- "Wetmore 2015"
  if (this.cas %in% WetmorePhaseII.css.table$CASRN)
  {
    for (this.conc in unique(subset(WetmorePhaseII.css.table,CASRN==this.cas)$Conc))
    {
      this.row["Concentration..uM."] <- this.conc
      css.index <- which(WetmorePhaseII.css.table$CASRN == this.cas & WetmorePhaseII.css.table$Conc==this.conc)[1]
      this.row["MW"] <- WetmorePhaseII.css.table[css.index,"Molec.Wt."]
      this.row["Raw.Experimental.Percentage.Unbound"] <- WetmorePhaseII.css.table[css.index,"Fu"]*100
      this.row["Entered.Experimental.Percentage.Unbound"] <- WetmorePhaseII.css.table[css.index,"Fu.2"]*100
      if (WetmorePhaseII.css.table[css.index,"Fu.1"]=="Def") this.row["source_PPB"] <- "D"
      else this.row["source_PPB"] <- "E" 
      this.row["Renal_Clearance"] <- WetmorePhaseII.css.table[css.index,"Renal.Cl"]
      this.row["Css_lower_5th_perc.uM."] <- WetmorePhaseII.css.table[css.index,"Css_Lower_5th_perc.uM."]
      this.row["Css_median_perc.uM."] <- WetmorePhaseII.css.table[css.index,"Css_Median_perc.uM."]
      this.row["Css_upper_95th_perc.uM."] <- WetmorePhaseII.css.table[css.index,"Css_upper_95th_perc.uM."]
      this.row["Css_lower_5th_perc.mg.L."] <- WetmorePhaseII.css.table[css.index,"Css_Lower_5th_perc.uM."]/10^6*this.row["MW"]*1000
      this.row["Css_median_perc.mg.L."] <- WetmorePhaseII.css.table[css.index,"Css_Median_perc.uM."]/10^6*this.row["MW"]*1000
      this.row["Css_upper_95th_perc.mg.L."] <- WetmorePhaseII.css.table[css.index,"Css_upper_95th_perc.uM."]/10^6*this.row["MW"]*1000
      this.row["Fub"] <-  WetmorePhaseII.css.table[css.index,"Fu"]
      this.row["Met_Stab"] <- NA
      this.row["Met_Stab_entered"] <- WetmorePhaseII.css.table[css.index,"Met.Stab.Ent"]
      this.row["r2"] <- NA
      this.row["p.val"] <- NA
      Wetmore.data <- rbind(Wetmore.data,this.row)    
    }
  }
}

if (any(duplicated(Wetmore.data))) stop("Duplicate entries in Wetmore.data")

#
# END TABLE Wetmore.data
#




#
# CREATE chem.lists 
#

cat("Creating chemical lists...\n")

# Read in the Tox21 and ToxCast lists from the Dashboard
extract.dtxsid <- function(x)
{
  return(gsub("https://comptox.epa.gov/dashboard/chemical/details/",
                "",
                x$DTXSID)
  )
}

Tox21 <- extract.dtxsid(
  read.csv("chemicallists/Chemical List TOX21SL-2025-12-04.csv"))
ToxCast <- extract.dtxsid(
  read.csv("chemicallists/Chemical List TOXCAST-2025-12-04.csv"))
Pharma <- extract.dtxsid(
  read.csv("chemicallists/Chemical List DRUGBANKV2-2025-12-04.csv"))
SEEM <- read.csv("chemicallists/General-Exposure-Predictions-2022-04-29.txt",sep="\t")$DTXSID
NHANES <- extract.dtxsid(
  read.csv("chemicallists/Chemical List NHANES2019-2025-12-04.csv"))
PFAS <- extract.dtxsid(
  read.csv("chemicallists/Chemical List PFAS8a7v3-2025-12-04.csv"))

NHANES.serum <- read_excel("chemicallists/ACT-p2m-20150330.xlsx",sheet=1,skip=1)
NHANES.blood <- read_excel("chemicallists/ACT-p2m-20150330.xlsx",sheet=2,skip=1)
NHANES.urine <- read_excel("chemicallists/ACT-p2m-20150330.xlsx",sheet=3,skip=1)
NHANES.CAS <- sort(unique(c(
  NHANES.serum$CAS...3,
  NHANES.serum$CAS...6,
  NHANES.blood$CAS...3,
  NHANES.blood$CAS...6,
  NHANES.urine$CAS...3,
  NHANES.urine$CAS...6
  )))
NHANES.dtxsid <-  chemical_equal_batch(word_list=NHANES.CAS)$DTXSID

chem.lists <- list()

chem.lists[["Tox21"]] <- Tox21
chem.lists[["ToxCast"]] <- ToxCast
chem.lists[["Pharma"]] <- Pharma
chem.lists[["PFAS"]] <- PFAS
chem.lists[["SEEM"]] <- subset(
  SEEM,
  SEEM %in% chem.physical_and_invitro.data$DTXSID
  )
chem.lists[["NHANES"]] <- unique(NHANES,NHANES.dtxsid)

#
# END chem.lists 
#




#
#
#
#
#
# Add in vivo data from CvTdb:
# https://github.com/USEPA/CompTox-PK-CvTdb
# Add TK parameter estimates from invivoPKfit:
# https://CRAN.R-project.org/package=invivoPKfit

cat("Creating in vivo data tables...\n")

fittable <- read.csv("CvTdb/20250805_pk000_evalTKstats.csv")

KELIM.COL <- "kelim"
HALFLIFE.COL <- "halflife.tkstats"
MODEL.COL <- "model"
VDIST.COL <- "Vss.tkstats"
V1.COL <- "V1"  
K12.COL <- "k12"
K21.COL <- "k21"
KGUTABS.COL <- "kgutabs"
FGUTABS.COL <- "Fgutabs"
TIMEUNITS.COL <- "Time.Units"
DTXSID.COL <- "Chemical"
SIGFIGS <- 4

fittable[,"DTXSID"] <- fittable[,DTXSID.COL]
fittable[,"Model"] <- fittable[,MODEL.COL]
fittable[fittable$Model=="model_1comp","Model"] <- "1Comp"
fittable[fittable$Model=="model_2comp","Model"] <- "2Comp"

fittable[,"Vdist"] <- signif(as.numeric(fittable[,VDIST.COL]), SIGFIGS)  

for (this.col in c(K12.COL, K21.COL, 
                   KELIM.COL, KGUTABS.COL))
{
  fittable[,this.col] <- signif(as.numeric(fittable[,this.col])*24, SIGFIGS) # 1/day
}
fittable[,HALFLIFE.COL] <- signif(as.numeric(fittable[,HALFLIFE.COL])/24, SIGFIGS) # day
fittable[,TIMEUNITS.COL] <- "days"
fittable[,"halflife"] <- fittable[,HALFLIFE.COL]
fittable[,"kelim"] <- fittable[,KELIM.COL]
fittable[,"V1"] <- fittable[,V1.COL]
fittable[,"k12"] <- fittable[,K12.COL]
fittable[,"k21"] <- fittable[,K21.COL]
fittable[,"Fgutabs"] <- fittable[,FGUTABS.COL]
fittable[,"kgutabs"] <- fittable[,KGUTABS.COL]
#
# This table contains one line per treatment (dose/species/etc.):
chem.invivo.PK.summary.data <- fittable
# 
# This table contains one line per chemical (PK params only):
chemchem.invivo.PK.aggregate.data <- subset(fittable, tolower(Media)=="plasma")
chem.invivo.PK.aggregate.data <- subset(fittable, !duplicated(DTXSID))
# Normalize Css from mg/L/dose to 1 mg/kg/day:
chem.invivo.PK.aggregate.data$Css.tkstats <- signif(
  chem.invivo.PK.aggregate.data$Css.tkstats/
  chem.invivo.PK.aggregate.data$Dose,
  4)
# Drop treatment related columns:
chem.invivo.PK.aggregate.data <-
  chem.invivo.PK.aggregate.data[, 
  !(colnames(chem.invivo.PK.aggregate.data) %in% 
    c("Reference","Route","Media","Dose",
      "Dose.Units","Conc.Units","Time.Units"))]
# Get table of DTXSID->CAS:
invivocas <- as.data.frame(subset(chem.physical_and_invitro.data$chemicals,
                    DTXSID %in% chem.invivo.PK.aggregate.data$DTXSID))
invivocas <- invivocas[1:nrow(invivocas),
                    c("DTXSID","CASRN")]
# add the CAS:
chem.invivo.PK.summary.data <- merge(chem.invivo.PK.summary.data,
                                     invivocas,
                                     all.x=TRUE,
                                     by="DTXSID")
chem.invivo.PK.aggregate.data <- merge(chem.invivo.PK.aggregate.data,
                                       invivocas,
                                       all.x=TRUE,
                                       by="DTXSID")
#
#
#
#
#
# Create Matrix pearce2017regression:
#
cat("Create Pearce 2017 regression coefficients table...\n")
pearce2017regression <- # regression parameter estimates from Pearce et al. (2017)
  matrix(data = c(-0.167,0.543,-0.117,0.377,   # brain
                  -0.325,0.574,-0.324,0.544,   # adipose
                  -0.006,0.267,-0.022,0.196,   # red blood cells
                  0.143, 0.764,0.14, 0.735,    # gut
                  0.116, 0.683,0.12, 0.534,    # heart
                  0.452, 0.673,0.443, 0.631,   # kidney
                  0.475, 0.621,0.487, 0.513,   # liver
                  0.087, 0.866,0.113, 0.75,    # lung
                  -0.022, 0.658,-0.025, 0.537, # muscle
                  -0.09, 0.566,-0.086, 0.498,  # skin
                  0.034, 0.765,0.011, 0.675,   # spleen
                  0.036, 0.781,0.025, 0.758),  # bone
         nrow = 12, ncol = 4,byrow = T,
         dimnames = list(c("brain","adipose","red blood cells",
                           "gut","heart","kidney",
                           "liver","lung","muscle",
                           "skin","spleen","bone"),
                         c("adj.fup.intercept","adj.fup.slope",
                           "fup.intercept","fup.slope"))
  )
# Write to text so Git can track changes:
write.table(pearce2017regression,file = "Pearce_2017_Regression.txt",quote = F,sep = "\t")

#
# END pearce2017regression Creation
#

#
# Kapraun 2019 human gestational parameters:
cat("Create Kapraun 2019 human gestational parameters table...\n")
#Now for the many parameters associated with the dynamic physiologic equations
#for pregnancy from Kapraun et al. (2019):
  kapraun2019 <- list(
  BW_cubic_theta1 = -0.010614,
  BW_cubic_theta2 = 0.029161,
  BW_cubic_theta3 = -5.0203e-4,
  Wadipose_linear_theta0 = 17.067,
  Wadipose_linear_theta1 = 0.14937,
  Wfkidney_gompertz_theta0 = 6.3327e-5,
  Wfkidney_gompertz_theta1 = 1.0409,
  Wfkidney_gompertz_theta2 = 0.076435,
  Wfthyroid_gompertz_theta0 = 0.0038483,
  Wfthyroid_gompertz_theta1 = 0.30799,
  Wfthyroid_gompertz_theta2 = 0.039800,
  Wfliver_gompertz_theta0 = 0.0074774,
  Wfliver_gompertz_theta1 = 0.65856,
  Wfliver_gompertz_theta2 = 0.061662,
  Wfbrain_gompertz_theta0 = 0.01574,
  Wfbrain_gompertz_theta1 = 0.70707,
  Wfbrain_gompertz_theta2 = 0.064827,
  Wfgut_gompertz_theta0 = 8.1828e-4,
  Wfgut_gompertz_theta1 = 0.65028,
  Wfgut_gompertz_theta2 = 0.047724,
  Wflung_gompertz_theta0 = 3.0454e-4,
  Wflung_gompertz_theta1 = 1.0667,
  Wflung_gompertz_theta2 = 0.084604,
  hematocrit_quadratic_theta0 = 39.192, 
  hematocrit_quadratic_theta1 = -0.10562,
  hematocrit_quadratic_theta2 = -7.1045e-4,
  fhematocrit_cubic_theta1 = 4.5061,
  fhematocrit_cubic_theta2 = -0.18487,
  fhematocrit_cubic_theta3 = 0.0026766,
  fBW_gompertz_theta0 = 0.0018282,
  fBW_gompertz_theta1 = 1.1735,
  fBW_gompertz_theta2 = 0.077577,
  Vplacenta_cubic_theta1 = -1.7646,
  Vplacenta_cubic_theta2 = 0.91775,
  Vplacenta_cubic_theta3 = -0.011543,
  Vamnf_logistic_theta0 = 822.34,
  Vamnf_logistic_theta1 = 0.26988,
  Vamnf_logistic_theta2 = 20.150,
  Vplasma_mod_logistic_theta0 = 1.2406,
  Vplasma_mod_logistic_theta1 = 0.31338,
  Vplasma_mod_logistic_theta2 = 17.813,
  Vplasma_mod_logistic_theta3 = 2.4958,
  venous_blood_fraction = 0.595,
  arterial_blood_fraction = 0.16,
  fblood_weight_ratio = 80, #in ml/kg
  Qcardiac_cubic_theta0 = 301.78,
  Qcardiac_cubic_theta1 = 3.2512,
  Qcardiac_cubic_theta2 = 0.15947,
  Qcardiac_cubic_theta3 = -0.0047059,
  term = 40.0, #weeks at delivery
  Qgut_percent_initial = 17.0,
  Qgut_percent_terminal = 12.5,
  Qkidney_cubic_theta0 = 53.248,
  Qkidney_cubic_theta1 = 3.6447,
  Qkidney_cubic_theta2 = -0.15357,
  Qkidney_cubic_theta3 = 0.0016968,
  Qliver_percent_initial = 27.0,
  Qliver_percent_terminal = 20.0,
  Qthyroid_percent_initial = 1.5,
  Qthyroid_percent_terminal = 1.1,
  Qplacenta_linear_theta1 = 0.059176,
  Qadipose_percent_initial = 8.5,
  Qadipose_percent_terminal = 7.8,
  Qgfr_quadratic_theta0 = 113.73,
  Qgfr_quadratic_theta1 = 3.5784,
  Qgfr_quadratic_theta2 = -0.067272,
  Qfrvtl_logistic_theta0 = 2466.5,
  Qfrvtl_logistic_theta1 = 0.14837,
  Qfrvtl_logistic_theta2 = 43.108,
  Qflvtl_logistic_theta0 = 506.30,
  Qflvtl_logistic_theta1 = 0.21916,
  Qflvtl_logistic_theta2 = 30.231,
  Qfda_logistic_theta0 = 1125.3,
  Qfda_logistic_theta1 = 0.18031,
  Qfda_logistic_theta2 = 35.939,
  Qfplacenta_logistic_theta0 = 262.20,
  Qfplacenta_logistic_theta1 = 0.22183,
  Qfplacenta_logistic_theta2 = 28.784,
  Qfdv_gompertz_theta0 = 1.892,
  Qfdv_gompertz_theta1 = 0.098249,
  Qfdv_gompertz_theta2 = 0.0064374,
  Qfnonplacental_percent = 75.0,
  Qfgut_percent = 6.8,
  Qfkidney_percent = 5.4,
  Qfbrain_percent = 14.3,
  Qbrain_percent = 12, #average of male/female ICRP 2002
  Qkidney_percent = 18, #average of male/female ICRP 2002
  Qgut_percent = 16, #average of male/female ICRP 2002
  Qfliver_percent = 6.5,
  Qfthyroid_percent = 1.5
  )
#
#
#

#
# Check references
#
cat("\nPerform reference checks...\n")
ref.list <- as.data.frame(read_excel("references.xlsx"))
for (this.ref in sort(unique(
  chem.physical_and_invitro.data$refs$reference)))
{
  if (!this.ref %in% ref.list$HTTK)
  {
    cat(paste0("Reference ", this.ref, " is not in the references.xlsx file.\n"))
  } else {
    this.row <- which(chem.physical_and_invitro.data$refs$reference == this.ref)
    chem.physical_and_invitro.data$refs[this.row, "pmid"] <-
      ref.list[ref.list$HTTK==this.ref,"PMID"]
    chem.physical_and_invitro.data$refs[this.row, "doi"] <-
      ref.list[ref.list$HTTK==this.ref,"DOI"]
    chem.physical_and_invitro.data$refs[this.row, "formal"] <-
      ref.list[ref.list$HTTK==this.ref,"Formal"]
  }
}
write.csv(ref.list, "AllDataReferences.csv", row.names=FALSE)

#
# HTTK Performance Benchmarks
#
cat("Load httk performance benchmarks...\n")
httk.performance <- as.data.frame(read_excel("httk-benchmarks.xlsx",sheet=1))
httk.performance[1,1] <- "1.1"

#
# WRITE OUT DATA
#
cat("Write out data...\n")
write.table(chem.physical_and_invitro.data$chemicals,
            file="HTTK-Chemicals.txt",row.names=F,quote=F,sep="\t")
write.table(chem.physical_and_invitro.data$chemprop,
            file="HTTK-ChemProps.txt",row.names=F,quote=F,sep="\t")
write.table(chem.physical_and_invitro.data$invitrotk,
            file="HTTK-invitroTKs.txt",row.names=F,quote=F,sep="\t")
write.table(chem.physical_and_invitro.data$synonyms,
            file="HTTK-Synonyms.txt",row.names=F,quote=F,sep="\t")
write.table(chem.physical_and_invitro.data$refs,
            file="HTTK-References.txt",row.names=F,quote=F,sep="\t")
write.table(chem.invivo.PK.aggregate.data,file="HTTK-Chem-InVivo-Aggregate-Data.txt",row.names=F,quote=F,sep="\t")
write.table(chem.invivo.PK.summary.data,file="HTTK-Chem-InVivo-Summary-Data.txt",row.names=F,quote=F,sep="\t")
write.table(physiology.data,file="HTTK-Physiology-Data.txt",row.names=F,quote=F,sep="\t")
write.table(tissue.data,file="HTTK-Tissue-Data.txt",row.names=F,quote=F,sep="\t")

sipes2017 <- sipes2017[,c(
  'CAS',
  'Human.Funbound.plasma',
  'Human.Clint')]

Tables.Rdata.stamp <- paste("This Tables.RData file was created on",Sys.Date(),"by script version",SCRIPT.VERSION)

# Drop SMILES for now to shrink package size:
chem.physical_and_invitro.data$chemicals <- 
  chem.physical_and_invitro.data$chemicals[
    1:nrow(chem.physical_and_invitro.data$chemicals),
       !(colnames(chem.physical_and_invitro.data$chemicals) %in% c(
         "SMILES.desalt",
         "SMILES.desalt.Reference"))]

pearce2017data <- pc.data

save(chem.physical_and_invitro.data,
     chem.invivo.PK.aggregate.data,
     chem.invivo.PK.summary.data,
     sipes2017,
     dawson2021,
     pradeep2020,
     dawson2023,
     pfas.clearance,
     sipes2017,
     physiology.data,
     pearce2017regression,
     kapraun2019,
     sipes2017,
     honda2023.qspr,
     honda2023.data,
     tissue.data,
     httk.performance,
     Tables.Rdata.stamp,
     pearce2017data,
     PhysChem.ref,
     file="Tables.RData",
     compress="xz",
     version=2)

cat("Move the Tables.RData to the httk/data directory.\n")
cat("Move the sysdata.rda to the httk/R directory.\n")

sysdata.rda.stamp <- paste("This sysdata.rdata file was created on",Sys.Date(),"by script version",SCRIPT.VERSION)

save(Wetmore.data,
     chem.lists,
     sysdata.rda.stamp,
     httk.performance,                 
     file="sysdata.rda",
     compress="xz",
     version=2)
     
# Create data file for Wambaugh 2025 PFAS vignette:
huh2011 <- as.data.frame(read_excel("PFAS2025Vignette/Huh-2011-HumanCL.xlsx"))
wallis2023 <- as.data.frame(read_excel("PFAS2025Vignette/Wallis-2023-PFASHL.xlsx"))
abraham2024 <- as.data.frame(read_excel("PFAS2025Vignette/Abraham-2024-PFASHL.xlsx"))
save(huh2011, wallis2023, abraham2024, file="PFAS2025.RData")

# Create data file for Meade 2025 dermal vignette:
load("DermalVignette/meade2023_Apr_18_2025.RData")
meade2025 <- supptab1_meade2023
load("DermalVignette/CvT_all_tables_2022-08-17.Rdata") 
  # Load CvT data that is not yet in CvT database (Annabel did this)
load("DermalVignette/CvT_all_tables_2023-07-05_noSQL.Rdata")
  #Add cumulative_amount column in SQL DB_series (we don't use any cumulative amounts from SQL data in final results)
  DB_series <- DB_series %>% mutate(cumulative_amount=NA)

# Bind data sets from database and noSQL collection.
DB_documents_noSQL<-DB_documents_noSQL[colnames(DB_documents_noSQL) %in% colnames(DB_documents)] #Keep only columns from DB_documents_noSQL that are also found in DB_documents
DB_documents <- rbind(DB_documents,DB_documents_noSQL)
DB_studies_noSQL<-DB_studies_noSQL[colnames(DB_studies_noSQL) %in% colnames(DB_studies)]
DB_studies <- rbind(DB_studies,DB_studies_noSQL)
DB_chemicals <- rbind(DB_chemicals,DB_chemicals_noSQL)
DB_subjects <- rbind(DB_subjects,DB_subjects_noSQL)
DB_series <- rbind(DB_series,DB_series_noSQL)
DB_conc_time_values_noSQL<-DB_conc_time_values_noSQL[colnames(DB_conc_time_values_noSQL) %in% colnames(DB_conc_time_values)]
DB_conc_time_values <- rbind(DB_conc_time_values,DB_conc_time_values_noSQL)

# Join necessary DBs: conc_time_values, series, studies, subjects
df.full <- DB_conc_time_values %>% 
  left_join(DB_series,by=c("fk_series_id"="id")) %>%
  left_join(DB_studies,by=c("fk_study_id"="id")) %>%
  left_join(DB_subjects,by=c("fk_subject_id"="id")) %>%
  left_join(DB_documents[,c("id","pmid")],by=c("fk_extraction_document_id" = "id")) %>%
  dplyr::rename(extraction_document_pmid=pmid) %>%
  select(!(ends_with(".x") | ends_with(".y"))) %>%
  filter(!is.na(test_substance_dtxsid)) %>% #remove series w/o defined chemicals (Changed from study to series AG)
  filter( !is.na(conc)) %>% #filter out NA data
  filter(!is.na(conc_medium_normalized)) %>% #remove series w/o defined medium (i.e., plasma, blood, urine, etc.)
  filter(test_substance_dtxsid==analyte_dtxsid | is.na(analyte_dtxsid)) #analyte (measured substance) and test substance must be the same

df.full <- distinct(df.full)

# Remove empty cells
df.full <- type_convert(df.full)
df.full <- df.full %>% filter(!is.na(conc))

# Get list of chemicals that have dermal data
df.dermal <- df.full %>% filter(administration_route_normalized=="dermal")
dermal_dtxsid <- unique(df.dermal$test_substance_dtxsid)

# Only keep data for chemicals that have dermal data
df <- df.full %>% filter(test_substance_dtxsid %in% dermal_dtxsid) 

load("DermalVignette/toxcast.RData")
dermal.toxcast <- toxcast.table
dermalCvT2025 <- df

load("DermalVignette/nonvolatilechems.RData")
dermal.nonvolatilechems <- chem.list

save(dermalCvT2025, 
     meade2025,
     dermal.toxcast,
     dermal.nonvolatilechems,
     file="CvTdermal.RData")

            
## Session Information ##
Sys.time() # capture date and time of generating data
sessionInfo() # capture package information for generating data
