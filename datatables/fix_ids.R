# So the way you use this is give it a table and a column name to use to search.
# If there are already CAS numbers it checks them for accuracy. Set add.dtxsid=TRUE
# if you want it to add DTXSIDs.
#
# WetmorePhaseII.fup.table <- fix_ids(WetmorePhaseII.fup.table, 
#                                     search.col="Name", 
#                                     cas.col="CAS")
library(ctxR)

# Use Hui's chemical API:
chemical_api_server <- "https://dp.ulri.ul.org/chemical"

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
