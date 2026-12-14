#
#
# Load additional chemicals for ROCKS:
#
#
if (exists("PIPELINES_CONN_STR")) 
  {
    conn_str <- PIPELINES_CONN_STR
    } else conn_str <- Sys.getenv("PIPELINES_CONN_STR")
    if (nchar(conn_str) == 0) 
    {
      warning("PIPELINES_CONN_STR is not set, additional chemical data will not be available.")
      } else {
        library("DBI")
library("RPostgres")

cat("Accessing pipeline for additional chemical data...\n")

# Code from Andy Shapiro:
uri   <- httr::parse_url(conn_str)  # parse URI components without httr if preferred
# Pure-base alternative using regex:
m <- regmatches(conn_str, regexpr(
"postgres://([^:]+):([^@]+)@([^:/]+)(?::(\\d+))?/(.+)", conn_str, perl = TRUE
))
parts <- regmatches(conn_str, regexec(
"postgres://([^:]+):([^@]+)@([^:/]+)(?::(\\d+))?/(.+)", conn_str, perl = TRUE
))[[1]]

con <- dbConnect(
RPostgres::Postgres(),
user     = parts[2],
password = parts[3],
host     = parts[4],
port     = if (nchar(parts[5]) > 0) as.integer(parts[5]) else 5432L,
dbname   = parts[6]
)

rocks.httk <- DBI::dbGetQuery(con,
"
SELECT
ci.cichem,
ci.primary_name,
ci.casrn,
ci.dtxsid,
ci.average_mass as molweight,
hc.successful AS clint_successful,
hc.bin AS clint_bin,
hc.bin_md AS clint,
hc.is_outlier AS clint_outlier,
hf.successful AS fup_successful,
hf.prediction AS fup,
hf.is_outlier AS fup_outlier,
hp.successful AS papp_successful,
hp.prediction AS papp_bin,
hp.class_median AS papp,
hp.is_outlier AS papp_outlier,
logp.prediction AS logp,
logp.ad_flag AS logP_ad_flag,
logkoa.prediction AS logkoa,
logkoa.ad_flag AS logkoa_ad_flag,
logws.prediction AS logws,
logws.ad_flag AS logws_ad_flag,
pka.pka_a AS pka_donor,
pka.pka_b AS pka_accept,
pka.ad_flag AS pKa_ad_flag,
mp.prediction AS mp,
mp.ad_flag AS mp_ad_flag,
loghl.prediction AS loghl,
loghl.ad_flag AS loghl_ad_flag
FROM descriptors_httk_qspr_clint  hc
LEFT JOIN descriptors_httk_qspr_fup    hf ON hf.chemical_id = hc.chemical_id
LEFT JOIN descriptors_httk_qspr_papp    hp ON hp.chemical_id = hc.chemical_id
LEFT JOIN chemical_identifier     ci ON ci.chemical_id = hc.chemical_id
LEFT JOIN opera_logp_endpoint     logp on logp.molecule_id = hc.chemical_id
LEFT JOIN opera_koa_endpoint     logkoa on logkoa.molecule_id = hc.chemical_id
LEFT JOIN opera_ws_endpoint     logws on logws.molecule_id = hc.chemical_id
LEFT JOIN opera_pka_endpoint    pka on pka.molecule_id = hc.chemical_id
LEFT JOIN opera_mp_endpoint     mp on mp.molecule_id = hc.chemical_id
LEFT JOIN opera_hl_endpoint     loghl on loghl.molecule_id = hc.chemical_id
ORDER BY ci.cichem
"
)
cat(nrow(rocks.httk), "chemicals retrieved from pipeline.\n")
# WHERE hc.outlier = 0 AND hf.outlier = 0 AND logp.ad_flag = TRUE AND pka.ad_flag = TRUE 

# Restrict to just ROCKS:
root <- "https://ciiw.ulri.ul.org" 
collection_id <- 760 # ROCKS 2026 -- 238,117 chemicals
url <- sprintf("%s/api/chemistry/collections/%d/chemicals/", root, collection_id) 
resp <- httr2::request(url) |> httr2::req_headers( Authorization = paste("Token", Sys.getenv("CIIW_API_KEY")), Accept = "text/csv" ) |> httr2::req_url_query(format = "csv") |> httr2::req_timeout(300) |> httr2::req_perform() 
rocks <- resp |> httr2::resp_body_string() |> (\(bytes) read.csv(text = bytes))() |> tibble::as_tibble() 
cat(nrow(rocks), "chemicals in the ROCKS inventory.\n")

invivo.chems <- read.table("ChemsWithInvivoTK.tsv",header=TRUE,sep="\t",stringsAsFactors=FALSE)
invivo.chems <- subset(invivo.chems, !(cichem %in% rocks$cichem_id))
cat(nrow(invivo.chems), "chemicals with in vivo data but not in ROCKS added.\n")

rocks.httk <- subset(rocks.httk, cichem %in% c(rocks$cichem_id, invivo.chems$cichem))

rocks.httk.pfas <- subset(rocks.httk, dtxsid %in% httk::dawson2023$DTXSID)
cat(nrow(rocks.httk.pfas), "PFAS chemicals from ROCKS+ inventory with Dawson 2023 ML predictions.\n")
            
rocks.structures <- nrow(rocks.httk)
cat(nrow(rocks.httk), "chemicals from ROCKS+ inventory where HTTK was attempted.\n")

# Remove chemicals where HTTK predictions failed:
rocks.httk <- subset(rocks.httk, 
                     clint_successful == TRUE &
                       fup_successful == TRUE)
cat(nrow(rocks.httk), "chemicals from ROCKS+ inventory where descriptors could be generated.\n")

cat(nrow(subset(rocks.httk, clint_outlier %in% 1.0)), "chemicals outside AD of Clint model.\n")
cat(nrow(subset(rocks.httk, fup_outlier %in% 1.0)), "chemicals outside AD of Fup model.\n")
cat(nrow(subset(rocks.httk, papp_outlier %in% 1.0)), "chemicals outside AD of Papp model.\n")
# Hold on to Papp outliers since we can conservatively assume a high value
rocks.httk.wpapp <- subset(rocks.httk, 
      clint_outlier %in% 0.0 & 
        fup_outlier %in% 0.0 &
        papp_outlier %in% 0.0)

rocks.httk <- subset(rocks.httk, 
      clint_outlier %in% 0.0 & 
        fup_outlier %in% 0.0)

cat(nrow(subset(rocks.httk.wpapp, logp_ad_flag==FALSE)), 
"chemicals with Clint, Fup, and Papp but outside AD of logP model.\n")
cat(nrow(subset(rocks.httk.wpapp, pka_ad_flag==FALSE)), 
"chemicals with Clint, Fup, and Papp but outside AD of pKa model.\n")
rocks.httk <- subset(rocks.httk, logp_ad_flag == TRUE & pka_ad_flag == TRUE)

cat(nrow(rocks.httk), "chemicals from ROCKS inventory with Clint, and fup and in domain of those models, logP, and pKa.\n")

rocks.httk.pfas <- subset(rocks.httk.pfas, !(dtxsid %in% rocks.httk$dtxsid))
cat(nrow(rocks.httk.pfas), "PFAS chemicals from ROCKS+ inventory with Dawson 2023 ML predictions that are outside AD added.\n")
rocks.httk <- rbind(rocks.httk, rocks.httk.pfas)
      
# Deal with NA identifiers:
rocks.httk[is.na(rocks.httk$dtxsid), "dtxsid"] <-
rocks.httk[is.na(rocks.httk$dtxsid), "cichem"] 
rocks.httk[is.na(rocks.httk$casrn), "casrn"] <-
rocks.httk[is.na(rocks.httk$casrn), "dtxsid"] 
any(is.na(rocks.httk$casrn))
any(is.na(rocks.httk$dtxsid))

# Set NA pKa predicitons to ""
rocks.httk[is.na(rocks.httk$pka_accept), "pka_accept"] <- " "
rocks.httk[is.na(rocks.httk$pka_donor), "pka_donor"] <- " "

# Set out of domain values to NA:
rocks.httk[rocks.httk$clint_outlier %in% 1, "clint"] <- NA
rocks.httk[rocks.httk$fup_outlier %in% 1, "fup"] <- NA
rocks.httk[rocks.httk$logp_ad_flag %in% FALSE, "logp"] <- NA
rocks.httk[rocks.httk$logkoa_ad_flag %in% FALSE, "logkoa"] <- NA
rocks.httk[rocks.httk$logws_ad_flag %in% FALSE, "logws"] <- NA
rocks.httk[rocks.httk$pka_ad_flag %in% FALSE, "pka_accept"] <- NA
rocks.httk[rocks.httk$pka_ad_flag %in% FALSE, "pka_donor"] <- NA
rocks.httk[rocks.httk$mp_ad_flag %in% FALSE, "mp"] <- NA
rocks.httk[rocks.httk$loghl_ad_flag %in% FALSE, "loghl"] <- NA

# Assume conservative high absorption for out of domain Papp:
rocks.httk$Fabs <- NA
rocks.httk[rocks.httk$papp_outlier %in% 1, "papp_bin"] <- NA
rocks.httk[rocks.httk$papp_outlier %in% 1, "papp"] <- NA
 
# Calculate values:
#calculate water:air partition coefficient (Kwa = Koa / Kow):
rocks.httk[,"LogpPwa_calc"] <- rocks.httk[,"logkoa"] - 
rocks.httk[,"logp"]

cat("Adding",
nrow(rocks.httk),
"chemicals from ROCKS inventory to chem.physical_and_invitro.data...\n")

# Don't overwrite Clint and Fup:
chem.physical_and_invitro.data <- add_chemtable(
rocks.httk,
current.table=chem.physical_and_invitro.data,
data.list=list(
  Compound="primary_name",
  CAS="casrn",
  DTXSID="dtxsid",
  Funbound.plasma="fup",
  Clint="clint",
  Caco2.Pab="papp"
  ),
  species="Human",
  reference="CI2026",
  type="predicted"
  )
           
# Do overwrite physchemical properties:
chem.physical_and_invitro.data <- add_chemtable(
  rocks.httk,
  current.table=chem.physical_and_invitro.data,
  data.list=list(
    Compound="primary_name",
    CAS="casrn",
    DTXSID="dtxsid",
    MW='molweight',
    logP="logp",
    logHenry = "loghl",
    logWSol = "logws",
    MP = "mp",
    logPwa = "LogpPwa_calc",
    pKa_Donor = "pka_donor",
    pKa_Accept = "pka_accept"
    ),
  species="Human",
  reference="CI2026",
  overwrite=TRUE,
  type="predicted"
  )
    }

cat("Number of chemicals with data:", nrow(chem.physical_and_invitro.data$chemicals), "\n")
cat("Number of chemicals for which we can make sumclearancesplus predictions:", 
length(get_cheminfo(model="sumclearancesplus")), "\n")
