tmp <- read.csv("Dashboard-HTTK-CssunitsuM.txt",sep="\t")
tmp[tmp$Parameter=="Css","Units"] <- "uM"
tmp[tmp$Parameter=="Caco2.Pab","Measured"] <- 
  sapply(strsplit(tmp[tmp$Parameter=="Caco2.Pab","Measured"],","), 
    function(x) as.numeric(x[[1]]))
tmp[tmp$Parameter=="Caco2.Pab" & tmp$Measured %in% c(0.23,2.1,20),"Predicted"] <- 
  tmp[tmp$Parameter=="Caco2.Pab" & tmp$Measured %in% c(0.23,2.1,20),"Measured"]
tmp[tmp$Parameter=="Caco2.Pab" & tmp$Measured %in% c(0.23,2.1,20),"Measured"] <- 
  NA
write.table(tmp, file="Dashboard-HTTK-CssunitsuM.txt", row.names=FALSE, quote=FALSE, sep="\t")
