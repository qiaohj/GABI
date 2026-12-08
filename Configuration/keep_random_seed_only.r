library(data.table)
library(sf)
library(RSQLite)
library(DBI)
library(ggplot2)
setwd("/media/huijieqiao/Butterfly/GABI/GABI")
all_ramdom_seeds_df<-readRDS("../Data/Tables/random.seeds.threshold.by.nb.distance.99.rda")
seeds<-unique(all_ramdom_seeds_df[, .(seed_id, nb, da)])
seeds$label<-sprintf("%d.%s.%s.SY_50", seeds$seed_id, seeds$nb, seeds$da)
spp<-50
for (spp in c(10, 25, 50, 100)){
  conn<-dbConnect(RSQLite::SQLite(), 
                  sprintf("../Configuration/conf.speciation_years_%d.sqlite", spp))
  simultions<-data.table(dbReadTable(conn, "simulations"))
  simultions$is_run<-0
  simultions[label %in% seeds$label, is_run:=1]
  dbWriteTable(conn, "simulations", simultions, overwrite=T)
  dbDisconnect(conn)
}
