library(data.table)
library(RSQLite)
library(DBI)
setwd("/media/huijieqiao/Butterfly/GABI/GABI")
sp<-readRDS("../Data/Tables/N.Speciation.Extinction.All.NB.rda")
threshold<-2200
final<-sp[year==0 & N_SPECIES<=threshold]
for (k in c(10, 25, 50, 100)){
  conn<-dbConnect(RSQLite::SQLite(), 
                  sprintf("../Configuration/conf.speciation_years_%d.sqlite", k))
  sim<-data.table(dbReadTable(conn, "simulations"))
  if ((nrow(sim[global_id==global_idx & nb==nbx & da==dax]))==0){
    asdf
  }
  sim[, is_run := 0]
  match_keys <- unique(final[, .(seed_id, nb, da)])
  sim[match_keys, on = .(global_id==seed_id, nb, da), is_run := 1]
  table(sim$is_run)
  dbWriteTable(conn, "simulations", sim, overwrite=T)
  dbDisconnect(conn)
}


