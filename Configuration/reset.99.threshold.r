library("data.table")
library(RSQLite)
library(DBI)
setwd("/media/huijieqiao/Butterfly/GABI/GABI")

for (k in c(10, 25, 50, 100)){
  conn<-dbConnect(RSQLite::SQLite(), 
                  sprintf("../Configuration/conf.speciation_years_%d.sqlite", k))
  sim<-data.table(dbReadTable(conn, "simulations"))
  if ((nrow(sim[global_id==global_idx & nb==nbx & da==dax]))==0){
    asdf
  }
  sim[global_id==global_idx & nb==nbx & da==dax, speciation_years:=sp_year]
  dbWriteTable(conn, "simulations", sim, overwrite=T)
  dbDisconnect(conn)
}
