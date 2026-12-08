library(ggplot2)
library(data.table)
library(RSQLite)
library(DBI)
library(ape)
library(phangorn)
library(phytools)
library(geiger)
library(stringr)
library(tidyverse)
#library(plotKML)
#library(ggtree)

setwd("/media/huijieqiao/Butterfly/GABI/GABI")
#source("commons/functions.r")
setDTthreads(1)
print(sprintf("Number of core(s) is(are) %d.", getDTthreads()))

sp_year<-50


base_db<-sprintf("../Configuration/conf.speciation_years_%d.sqlite", sp_year)
mydb <- dbConnect(RSQLite::SQLite(), base_db)
simulations<-dbReadTable(mydb, "simulations")
dbDisconnect(mydb)
simulations<-data.table(simulations)

#
i=233


template<-"%d.%s.%s.SY_%d"
simulations$speciation_years<-sp_year
all_df<-simulations
all_df<-all_df[sample(nrow(all_df), nrow(all_df)),]
#item<-all_df[nb=="BROAD"&da=="GOOD"&global_id==1361&species_evo_type==2&directional_speed==0.1]
#item<-all_df[nb=="BROAD"&da=="GOOD"&global_id==1567&species_evo_type==2&directional_speed==0.1]
i=1
all_df<-all_df[which(all_df$species_evo_level==0),]
table(all_df$species_evo_type)
table(all_df$species_evo_level)
#all_df<-all_df[label=="6529.MODERATE.POOR"]
for (i in c(1:nrow(all_df))){
  
  
  item<-all_df[i,]
  
  sp<-sprintf(template, item$global_id, item$nb, item$da, item$speciation_years)
  
  print(paste(i, nrow(all_df), sp))
  
  
  base<-"/media/huijieqiao/Butterfly/GABI/Results"
  #base<-"/media/huijieqiao/Butterfly/GABI/Results.NULL"
  
  ttt<-sprintf("%s/%s/%s.N.speciation.extinction.rda", base, sp, sp)
  
  if (file.exists(ttt)){
    print("skip")
    next()
    size<-file.size(ttt)
    if (size>100){
      
      print(sprintf("rm -rf %s", ttt))
      next()
    }
    print("redo")
    #next()
  }
  log<-sprintf("%s/%s/%s.log", base, sp, sp)
  
  if (!file.exists(log)){
    next()
  }
  log<-sprintf("%s/%s/%s.sqlite", base, sp, sp)
  if (!file.exists(log)){
    next()
  }
    
  saveRDS(NULL, ttt)
  
  mydb <- dbConnect(RSQLite::SQLite(), log)
  trees<-dbReadTable(mydb, "trees")
  dbDisconnect(mydb)
  if (nrow(trees)==0){
    text.string<-sprintf("SP%d @ 1899-0:1899;", item$global_id)
  }else{
    
    text.string<-trees[1,2]
    text.string<-gsub("\\]", "#", gsub("\\[", "#", text.string))
    if (!grepl("\\(", text.string)){
      text.string<-sprintf("(a:0)%s", text.string)
    }
  }
  
  vert.tree<-read.tree(text=text.string)
  #plot(vert.tree)
  #nodelabels()
  nodes<-data.table(label=c(vert.tree$node.label, vert.tree$tip.label),
                    type=c(rep("node", length(vert.tree$node.label)),
                           rep("leaf", length(vert.tree$tip.label)))
  )
  nodes<-nodes[label!="a"]
  if (nrow(nodes)==1){
    nodes$type<-"leaf"
  }
  nodes[, c("PX","PY") := data.table(str_split_fixed(label,"@",2))]
  nodes[, c("from","to") := data.table(str_split_fixed(PY,"-",2))]
  nodes$from<-as.numeric(nodes$from)
  nodes$to<-as.numeric(nodes$to)
  nodes[is.na(to)]$to<-nodes[is.na(to)]$from
  nodes$event<-"SPECIATION"
  nodes[(type=="leaf")&(to==0), "event"]<-"NONE"
  nodes[(type=="leaf")&(to!=0), "event"]<-"EXTINCTION"
  
  event_df<-data.table(year=c(0:1899),
                       N_SPECIES=0,
                       N_SPECIATION=0,
                       N_EXTINCTION=0,
                       N_SPECIATION_YEAR=0,
                       N_EXTINCTION_YEAR=0,
                       N_ALL_SPECIES=0)
  
  
  event_df[year==1899]$N_SPECIES<-1
  for (j in c(1898:0)){
    #sub_df<-df[(year==j),]
    if (j==0){
      event_df[year==j]$N_SPECIES<-nrow(nodes[from>=j&to<=j & type=="leaf"])
    }else{
      event_df[year==j]$N_SPECIES<-nrow(nodes[from>=j&to<=j])
    }
    
    event_df[year==j]$N_ALL_SPECIES<-nrow(nodes[from>=j])
    sub_node<-nodes[to>=j]
    event_df[year==j]$N_SPECIATION<-nrow(sub_node[event=="SPECIATION"])
    event_df[year==j]$N_EXTINCTION<-nrow(sub_node[event=="EXTINCTION"])
    
    sub_node<-nodes[to==j]
    event_df[year==j]$N_SPECIATION_YEAR<-nrow(sub_node[event=="SPECIATION"])
    event_df[year==j]$N_EXTINCTION_YEAR<-nrow(sub_node[event=="EXTINCTION"])
    
  }
  saveRDS(event_df, ttt)
}

if (F){
  df_full<-list()
  for (i in c(1:nrow(all_df))){
    
    
    item<-all_df[i,]
    
    sp<-sprintf(template, item$global_id, item$nb, item$da, item$speciation_years)
    
    
    
    base<-"/media/huijieqiao/Butterfly/GABI/Results"
    
    ttt<-sprintf("%s/%s/%s.N.speciation.extinction.rda", base, sp, sp)
    if ((i %% 10000)==0){
      print(paste("", i, nrow(all_df), sp))
    }
    if (!file.exists(ttt)){
      print(paste("NOT EXIST", i, nrow(all_df), sp))
      asdf
      next()
    }
    df<-readRDS(ttt)
    if (is.null(df)){
      print(paste("NULL", i, nrow(all_df), sp))
      asdf
      next()
    }
    df$seed_id<-item$species_id
    df$da<-item$da
    df$nb<-item$nb
    df$continent<-item$continent
    df_full[[i]]<-df
  }
  df_full<-rbindlist(df_full)
  saveRDS(df_full, sprintf("../Data/Tables/N.Speciation.Extinction.All.NB_%d.rda", sp_year))
  df_full_old<-readRDS("../Data/20261002/Tables/N.Speciation.Extinction.All.NB.rda")
  df_full<-readRDS(sprintf("../Data/Tables/N.Speciation.Extinction.All.NB_%d.rda", sp_year))
  
  df_full_final<-df_full[year==0]
  df_full_final_old<-df_full_old[year==0]
  
  result <- df_full_final[N_SPECIES > 0, .(  q50 = quantile(N_SPECIES, 0.5),  
                                             q90 = quantile(N_SPECIES, 0.9),  
                                             q95 = quantile(N_SPECIES, 0.95),  
                                             q99 = quantile(N_SPECIES, 0.99)), 
                          by = .(nb, continent)]
  summary(df_full_final[nb=="TINY"]$N_SPECIES)
  setorderv(result, "nb")
  result_old <- df_full_final_old[N_SPECIES > 0, .(  q50 = quantile(N_SPECIES, 0.5),  
                                             q90 = quantile(N_SPECIES, 0.9),  
                                             q95 = quantile(N_SPECIES, 0.95),  
                                             q99 = quantile(N_SPECIES, 0.99)), 
                          by = .(nb, continent)]
  setorderv(result_old, "nb")
  summary(df_full_final_old[nb=="NARROW"]$N_SPECIES)
  summary(df_full_final_old[nb=="TINY"]$N_SPECIES)
  
  df_full_final_old[nb=="NARROW" & N_SPECIES==1928]
  df_full[nb=="NARROW" & seed_id==12659]
  
  conn<-dbConnect(RSQLite::SQLite(), "../Configuration/conf.speciation_years_50.sqlite")
  simulations<-data.table(dbReadTable(conn, "simulations"))
  dbDisconnect(conn)
  
  conn<-dbConnect(RSQLite::SQLite(), "/media/huijieqiao/QNAP80T/GABI/Result.Science.R1/Configuration/conf.null.sqlite")
  simulations_old<-data.table(dbReadTable(conn, "simulations"))
  dbDisconnect(conn)
  simulations[nb=="BROAD" & global_id==12659]
  simulations_old[nb=="BROAD" & global_id==12659]
  
}

