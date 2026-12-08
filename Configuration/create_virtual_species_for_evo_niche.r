library(data.table)
library(sf)
library(RSQLite)
library(DBI)
library(ggplot2)
setwd("/media/huijieqiao/Butterfly/GABI/GABI")
#species_evo_type
#1: niche conservatism
#2: niche shift (directional)
#3: niche expansion (directional)
#4: niche expansion (omnidirectional)
#5: niche shift (random in box center)
#6: niche shift (random symmetrical change in box limit)
#7: niche shift (random asymmetrical change in box limit)

conn<-dbConnect(RSQLite::SQLite(), 
                sprintf("../Configuration/conf.speciation_years_%d.sqlite", 50))
simulations<-data.table(dbReadTable(conn, "simulations"))
dbDisconnect(conn)

simulations_1<-copy(simulations)
simulations_1$directional_speed<-NULL
simulations_1$directional_speed<-0.1
simulations_1$species_evo_type<-2

simulations_2<-copy(simulations)
simulations_2$directional_speed<-NULL
simulations_2$directional_speed<-0.5
simulations_2$species_evo_type<-2

simulations_3<-copy(simulations)
simulations_3$directional_speed<-NULL
simulations_3$directional_speed<-0.1
simulations_3$species_evo_type<-5

simulations_4<-copy(simulations)
simulations_4$directional_speed<-NULL
simulations_4$directional_speed<-0.5
simulations_4$species_evo_type<-5

new_sim<-rbindlist(list(simulations_1, simulations_2, simulations_3, simulations_4))
new_sim[, .(N=.N), by=.(directional_speed, species_evo_type, is_run)]


conn<-dbConnect(RSQLite::SQLite(), 
                sprintf("../Configuration/conf.speciation_years_%d_niche_evo.sqlite", 50))

dbWriteTable(conn, "simulations", new_sim, overwrite=T)
dbDisconnect(conn)

conn<-dbConnect(RSQLite::SQLite(), 
                sprintf("../Configuration/conf.speciation_years_%d_niche_evo.sqlite", 50))
simulations<-data.table(dbReadTable(conn, "simulations"))
simulations$label<-sprintf("%d.%s.%s.SY_%d.%d.%d",
                           simulations$global_id,
                           simulations$nb, simulations$da,
                           50, simulations$species_evo_type, simulations$directional_speed *100)
dbWriteTable(conn, "simulations", simulations, overwrite=T)
dbDisconnect(conn)

conn<-dbConnect(RSQLite::SQLite(), "/media/huijieqiao/Almost_Broken/Niche_Conservatism/Configuration/conf.sqlite")
sim<-data.table(dbReadTable(conn, "simulations"))
dbDisconnect(conn)

conn<-dbConnect(RSQLite::SQLite(), 
                sprintf("../Configuration/conf.speciation_years_%d_niche_evo.sqlite", 50))
simulations<-data.table(dbReadTable(conn, "simulations"))
cols<-c(colnames(sim), c("continent_id", "species_id", "continent"))
cols[cols!=colnames(simulations)]
simulations<-simulations[,..cols]
dbWriteTable(conn, "simulations", simulations, overwrite=T)
dbDisconnect(conn)

conn<-dbConnect(RSQLite::SQLite(), 
                sprintf("../Configuration/conf.speciation_years_%d_niche_evo.sqlite", 50))
table(simulations$species_evo_type)
simulations<-data.table(dbReadTable(conn, "simulations"))
simulations1<-simulations[species_evo_type==2]
simulations2<-simulations[species_evo_type==5 & directional_speed==0.1]
simulations2$directional_speed<-0.01
simulations2$label<-sprintf("%d.%s.%s.SY_%d.%d.%d",
                            simulations2$global_id,
                            simulations2$nb, simulations2$da,
                            50, simulations2$species_evo_type, simulations2$directional_speed *100)
simulations<-rbindlist(list(simulations1, simulations2))
dbWriteTable(conn, "simulations", simulations, overwrite=T)
dbDisconnect(conn)


if (F){
  conn<-dbConnect(RSQLite::SQLite(), "/media/huijieqiao/Almost_Broken/Niche_Conservatism/Configuration/conf.sqlite")
  sim<-data.table(dbReadTable(conn, "simulations"))
  dbDisconnect(conn)
  head(sim)
  
  table(sim$niche_breadth_evolution_random_range)
  colnames(sim)
  sim[is_run==1,.(N=.N), by=list(species_evo_type, 
                                 species_evo_level, 
                                 niche_envolution_individual_ratio, 
                                 niche_breadth_evolution_ratio, 
                                 niche_breadth_evolution_random_range, 
                                 niche_breadth_evolution_parent_level,
                                 group_extinction_threshold,
                                 directional_speed)]
  
  
  sim[global_id==81 & species_evo_type==2 & nb=="BROAD" & da=="GOOD"]
  
  
}

