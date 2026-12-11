library(httk)
library(data.table)
library(pbmcapply)
                                       
# Clear the memory:
rm(list=ls())

NUM.CPU <- detectCores() 

mc.cores <- max(1, NUM.CPU - 1)

# Can't using forking with multithreaded datatable:
setDTthreads(1)

# The following works (no monte carlo sampler):
dashboard.list <- pbmcapply::pbmclapply(get_cheminfo(info="dtxsid")[1:10],  
                              function(x)
                                calc_css(dtxsid=x),
                              mc.cores = mc.cores)

# This will hang:
dashboard.list <- pbmcapply::pbmclapply(get_cheminfo(info="dtxsid")[1:10],  
                              function(x)
                                calc_mc_css(dtxsid=x,suppress.messages=TRUE),
                              mc.cores = mc.cores)