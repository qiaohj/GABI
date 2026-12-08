library(data.table)
library(sf)
library(RSQLite)
library(DBI)
library(ggplot2)
library(ggh4x)
library(ape)
library(phytools)
#library(ggtree)
library(phangorn)
getDTthreads()
parallel::detectCores(logical = FALSE)

setwd("/media/huijieqiao/Butterfly/GABI/GABI")
if (F){
  sp_year<-50
  sp<-readRDS(sprintf("../Data/Tables/virtual.species_%d.rda", sp_year))
  
  sp$Parent<-sub("-[^-]*$", "", sp$sp_id)
  sp$year<-as.numeric(sp$year)
  sp[sp_id==Parent, Parent:=""]
  head(sp)
  
  species.type.N<-readRDS(sprintf("../Data/Tables/species.type.N_%d.rda", sp_year))
  
  if (F){
    species.type.N[, seed_id := sub("-.*", "", sp_id)]
    ddd<-species.type.N[seed_id=="9974" & NB=="NARROW" & DA=="GOOD"]
    ddd
    length(unique(ddd$sp_id))
    length(unique(ddd[to==0]$sp_id))
    
    ddd.row<-readRDS("../Data/temp.N.sp/33100.BIG.GOOD.rda")
    length(unique(ddd.row$sp_id))
    nrow(ddd.row[type=="Speciation"])
    
  }
  
  colnames(species.type.N)[c(8, 14)]<-c("origin_continent", "seed_continent")
  species.type.N[origin_continent!=seed_continent]
  
  species.type<-species.type.N[, c("sp_id", "NB", "DA", "from", "to", "type",
                                   "origin_continent", "seed_continent", "bridge1", "bridge2")]
  colnames(sp)[c(6,7)]<-c("NB", "DA")
  colnames(species.type)
  
  sp_full<-merge(sp, species.type, by=c("sp_id", "NB", "DA"))
  
  colnames(sp_full)[5]<-"current_continent"
  sp_full$year<-sp_full$year * -1
  
  sp_full.N<-sp_full[, .(N=uniqueN(current_continent)), 
                     by=.(year, sp_id, NB, DA, seed_id, Parent, 
                          from, to, origin_continent, seed_continent)]
  
  sp_full$species.label.year<-sprintf("%s.%s.%s.%d", sp_full$sp_id,
                                      sp_full$NB, sp_full$DA, sp_full$year)
  sp_full.N$species.label.year<-sprintf("%s.%s.%s.%d", sp_full.N$sp_id,
                                        sp_full.N$NB, sp_full.N$DA, sp_full.N$year)
  
  bridge1.labels<-unique(sp_full[current_continent=="bridge1"]$species.label.year)
  bridge2.labels<-unique(sp_full[current_continent=="bridge2"]$species.label.year)
  sa.labels<-unique(sp_full[current_continent=="South America"]$species.label.year)
  na.labels<-unique(sp_full[current_continent=="North America"]$species.label.year)
  
  sp_full.N$current_continent<-""
  sp_full.N[species.label.year %in% bridge1.labels,
            current_continent:="bridge1"]
  sp_full.N[species.label.year %in% bridge2.labels,
            current_continent:="bridge2"]
  sp_full.N[species.label.year %in% sa.labels,
            current_continent:="South America"]
  sp_full.N[species.label.year %in% na.labels,
            current_continent:="North America"]
  sp_full.N[species.label.year %in% sa.labels & species.label.year %in% na.labels,
            current_continent:="Two continents"]
  table(sp_full.N$current_continent)
  
  sp_full.N$bridge<-""
  sp_full.N[species.label.year %in% bridge1.labels,
            bridge:="bridge1"]
  sp_full.N[species.label.year %in% bridge2.labels,
            bridge:="bridge2"]
  sp_full.N[species.label.year %in% bridge1.labels & 
              species.label.year %in% bridge2.labels,
            bridge:="Two bridges"]
  table(sp_full.N$bridge)
  
  sp_full.N[current_continent=="bridge1"]
  
  sp_prev<-sp_full.N[, c("current_continent", "sp_id", "NB", "DA", "year")]
  
  sp_prev$year<-sp_prev$year+1
  
  colnames(sp_prev)[1]<-"previous_continent"
  
  sp_full_continents<-merge(sp_full.N, sp_prev, by=c("sp_id", "NB", "DA", "year"), all=T)
  
  #sp_full_continents[year>0]
  
  sp_full_continents<-sp_full_continents[year<=0]
  #sp_full_continents[is.na(seed_id)]
  
  sp_full_continents[is.na(previous_continent), previous_continent:="Unknown"]
  sp_full_continents[is.na(current_continent), current_continent:="Unknown"]
  
  sp_full_continents[is.na(bridge), bridge:=""]
  
  sp_full_continents$seed_id<-as.numeric(sp_full_continents$seed_id)
  sp_full_continents[sp_id==Parent, Parent:=""]
  sp_full_continents$label<-sprintf("%d.%s.%s", sp_full_continents$seed_id,
                                    sp_full_continents$NB, sp_full_continents$DA)
  sp_full_continents$parent.label<-sprintf("%s.%s.%s", sp_full_continents$Parent,
                                           sp_full_continents$NB, sp_full_continents$DA)
  sp_full_continents$species.label<-sprintf("%s.%s.%s", sp_full_continents$sp_id,
                                            sp_full_continents$NB, sp_full_continents$DA)
  
  
  
  sp_parent<-sp_full_continents[species.label %in% sp_full_continents$parent.label, 
                                c("species.label", "year", "current_continent")]
  sp_parent$year<-sp_parent$year+1
  colnames(sp_parent)[c(1,3)]<-c("parent.label", "parent_continent")
  sp_full_continents<-merge(sp_full_continents, sp_parent, by=c("parent.label", "year"), all.x=T)
  sp_full_continents[is.na(parent_continent), parent_continent:=""]
  
  
  
  sp_full_extinct<-sp_full_continents[current_continent=="Unknown"]
  sp_full_extinct<-sp_full_extinct[!species.label %in% sp_full_continents$parent.label]
  sp_full_extinct$seed_id<-NULL
  sp_full_extinct$Parent<-NULL
  sp_full_extinct$from<-NULL
  sp_full_extinct$to<-NULL
  sp_full_extinct$origin_continent<-NULL
  sp_full_extinct$seed_continent<-NULL
  sp_full_extinct$label<-NULL
  sp_full_extinct$N<-0
  
  sp_raw<-unique(sp_full_continents[, c("sp_id", "seed_id", "Parent", "from", "to", "origin_continent", "seed_continent",
                                        "NB", "DA", "label")])
  
  sp_full_extinct<-merge(sp_full_extinct, sp_raw, by=c("sp_id", "NB", "DA"))
  sp_full_extinct<-sp_full_extinct[!is.na(seed_id)]
  
  sp_full_continents<-sp_full_continents[current_continent!="Unknown"]
  sp_full_continents<-rbindlist(list(sp_full_continents, sp_full_extinct), use.names=T)
  
  #Remove the seed parents
  sp_full_continents[parent_continent=="Unknown" & year-from==1, parent_continent:=""]
  #sp_full_continents[type=="Speciation" & is.na(parent_continent)]
  
  
  sp_full_continents$type<-""
  sp_full_continents$gain.continent<-""
  sp_full_continents$loss.continent<-""
  
  combinations<-sp_full_continents[, .(N=.N), 
                                   by=list(parent_continent, previous_continent,
                                           current_continent, type, gain.continent,
                                           loss.continent)]
  dim(combinations)
  setorderv(combinations, c("previous_continent", "current_continent", "parent_continent"))
  if (F){
    
    oldcombinations<-fread("/media/huijieqiao/Butterfly/GABI/Data/20251213/Tables/full.combination.csv")
    combination.new<-merge(combinations[,c("parent_continent",
                                           "previous_continent",
                                           "current_continent", "N"
    )], oldcombinations, 
    by=c("parent_continent",
         "previous_continent",
         "current_continent"
    ), all=T)
    
    fwrite(combination.new, 
           "../Data/Tables/full.combination.csv")
  }
  
  ##Detect the type of species
  combinations<-fread( "../Data/Tables/full.combination.csv")
  dim(combinations)
  i=1
  for (i in c(1:nrow(combinations))){
    com<-combinations[i]
    print(paste(i, nrow(combinations), com$previous_continent, 
                com$current_continent, com$parent_continent,
                com$type,com$gain.continent,
                com$loss.continent))
    sp_full_continents[previous_continent==com$previous_continent &
                         current_continent==com$current_continent &
                         parent_continent==com$parent_continent, 
                       `:=`(type=com$type, gain.continent=com$gain.continent, 
                            loss.continent=com$loss.continent)]
    
  }
  event.N<-sp_full_continents[,.(N=.N), by=list(parent_continent, previous_continent, current_continent, type)]
  fwrite(event.N, 
         "../Data/full.event.N.csv")
  table(sp_full_continents$type)
  
  sp_full_continents$south.america<-0
  sp_full_continents$north.america<-0
  sp_full_continents[gain.continent %in% c("North America", "Two continents"),
                     north.america:=1]
  
  sp_full_continents[gain.continent %in% c("South America", "Two continents"),
                     south.america:=1]
  
  sp_full_continents[loss.continent %in% c("North America", "Two continents"),
                     north.america:=-1]
  
  sp_full_continents[loss.continent %in% c("South America", "Two continents"),
                     south.america:=-1]
  #sp_full_continents[south.america==1 & north.america==1]
  if (F){
    xxx<-sp_full_continents[,.(N=length(unique(sp_id))), by=list(Parent)]
    xxx[N==3]
    sp_full_continents[Parent=="33100-2-1-2-2-1" & type=="Speciation"]
  }
  idx <- sp_full_continents[
    type == "Speciation" & current_continent %in% c("North America", "South America"), 
    .I[2],
    by = .(Parent, current_continent)
  ]$V1
  
  sp_full_continents[na.omit(idx), gain.continent := ""]
  if (F){
    xxx<-sp_full_continents[seed_id==11871 & NB=="MODERATE" & DA=="GOOD"]
    length(unique(xxx$sp_id))
    length(unique(xxx[year==0]$sp_id))
    
    
  }
  saveRDS(sp_full_continents, "../Data/Tables/sp_full_continents.rda")
  
}

if (F){
  sp<-readRDS("../Data/Tables/virtual.species.NULL.rda")
  sp$Parent<-sub("-[^-]*$", "", sp$sp_id)
  sp$year<-as.numeric(sp$year)
  sp[sp_id==Parent, Parent:=""]
  head(sp)
  length(unique(sp$label))
  species.type.N<-readRDS("../Data/Tables/species.type.N.NULL.rda")
  species.type.N$sp_id<-as.character(species.type.N$sp_id)
  species.type.N$Parent<-as.character(species.type.N$Parent)
  species.type.N[sp_id==Parent, Parent:=""]
  if (F){
    species.type.N[, seed_id := sub("-.*", "", sp_id)]
    length(unique(sprintf("%s.%s.%s", species.type.N$seed_id, species.type.N$NB, species.type.N$DA)))
    length(unique(species.type.N$seed_id))
    length(unique(species.type.N$s))
    sp[seed_id=="11871" & nb=="BIG" & da=="GOOD"]
    
    ddd<-species.type.N[seed_id=="11871" & NB=="BIG" & DA=="GOOD"]
    ddd
    length(unique(ddd$sp_id))
    
    ddd.row<-readRDS("../Data/temp.N.sp/11871.BIG.GOOD.rda")
    length(unique(ddd.row$sp_id))
    nrow(ddd.row[type=="Speciation"])
    
  }
  
  colnames(species.type.N)[c(8, 12)]<-c("origin_continent", "seed_continent")
  species.type.N[origin_continent!=seed_continent]
  
  species.type<-species.type.N[, c("sp_id", "NB", "DA", "from", "to", "type",
                                   "origin_continent", "seed_continent")]
  colnames(sp)[c(6,7)]<-c("NB", "DA")
  colnames(species.type)
  
  sp_full<-merge(sp, species.type, by=c("sp_id", "NB", "DA"))
  
  colnames(sp_full)[5]<-"current_continent"
  sp_full$year<-sp_full$year * -1
  
  sp_full.N<-sp_full[, .(N=uniqueN(current_continent)), 
                     by=.(year, sp_id, NB, DA, seed_id, Parent, 
                          from, to, origin_continent, seed_continent)]
  
  sp_full$species.label.year<-sprintf("%s.%s.%s.%d", sp_full$sp_id,
                                      sp_full$NB, sp_full$DA, sp_full$year)
  sp_full.N$species.label.year<-sprintf("%s.%s.%s.%d", sp_full.N$sp_id,
                                        sp_full.N$NB, sp_full.N$DA, sp_full.N$year)
  sp_full.N$current_continent<-""
  bridge1.labels<-unique(sp_full[current_continent=="bridge1"]$species.label.year)
  bridge2.labels<-unique(sp_full[current_continent=="bridge2"]$species.label.year)
  sa.labels<-unique(sp_full[current_continent=="South America"]$species.label.year)
  na.labels<-unique(sp_full[current_continent=="North America"]$species.label.year)
  
  sp_full.N[species.label.year %in% bridge1.labels,
            current_continent:="bridge1"]
  sp_full.N[species.label.year %in% bridge2.labels,
            current_continent:="bridge2"]
  sp_full.N[species.label.year %in% sa.labels,
            current_continent:="South America"]
  sp_full.N[species.label.year %in% na.labels,
            current_continent:="North America"]
  sp_full.N[species.label.year %in% sa.labels & species.label.year %in% na.labels,
            current_continent:="Two continents"]
  table(sp_full.N$current_continent)
  sp_full.N[current_continent=="bridge1"]
  
  sp_full.N$bridge<-""
  sp_full.N[species.label.year %in% bridge1.labels,
            bridge:="bridge1"]
  sp_full.N[species.label.year %in% bridge2.labels,
            bridge:="bridge2"]
  sp_full.N[species.label.year %in% bridge1.labels & species.label.year %in% bridge2.labels,
            bridge:="Two bridges"]
  table(sp_full.N$bridge)
  
  
  sp_prev<-sp_full.N[, c("current_continent", "sp_id", "NB", "DA", "year")]
  
  sp_prev$year<-sp_prev$year+1
  
  colnames(sp_prev)[1]<-"previous_continent"
  
  sp_full_continents<-merge(sp_full.N, sp_prev, by=c("sp_id", "NB", "DA", "year"), all=T)
  sp_full_continents.bak<-sp_full_continents
  
  #sp_full_continents[year>0]
  
  sp_full_continents<-sp_full_continents[year<=0]
  #sp_full_continents[is.na(seed_id)]
  
  sp_full_continents[is.na(previous_continent), previous_continent:="Unknown"]
  sp_full_continents[is.na(current_continent), current_continent:="Unknown"]
  if (F){
    table(sp_full_continents$current_continent)
  }
  sp_full_continents$seed_id<-as.numeric(sp_full_continents$seed_id)
  sp_full_continents[sp_id==Parent, Parent:=""]
  sp_full_continents$label<-sprintf("%d.%s.%s", sp_full_continents$seed_id,
                                    sp_full_continents$NB, sp_full_continents$DA)
  sp_full_continents$parent.label<-sprintf("%s.%s.%s", sp_full_continents$Parent,
                                           sp_full_continents$NB, sp_full_continents$DA)
  sp_full_continents$species.label<-sprintf("%s.%s.%s", sp_full_continents$sp_id,
                                            sp_full_continents$NB, sp_full_continents$DA)
  
  
  
  sp_parent<-sp_full_continents[species.label %in% sp_full_continents$parent.label, 
                                c("species.label", "year", "current_continent")]
  sp_parent$year<-sp_parent$year+1
  colnames(sp_parent)[c(1,3)]<-c("parent.label", "parent_continent")
  sp_full_continents<-merge(sp_full_continents, sp_parent, by=c("parent.label", "year"), all.x=T)
  sp_full_continents[is.na(parent_continent), parent_continent:=""]
  
  
  sp_full_extinct<-sp_full_continents[current_continent=="Unknown"]
  sp_full_extinct<-sp_full_extinct[!species.label %in% sp_full_continents$parent.label]
  sp_full_extinct$seed_id<-NULL
  sp_full_extinct$Parent<-NULL
  sp_full_extinct$from<-NULL
  sp_full_extinct$to<-NULL
  sp_full_extinct$origin_continent<-NULL
  sp_full_extinct$seed_continent<-NULL
  sp_full_extinct$label<-NULL
  sp_full_extinct$N<-0
  
  sp_raw<-unique(sp_full_continents[, c("sp_id", "seed_id", "Parent", "from", "to", "origin_continent", "seed_continent",
                                        "NB", "DA", "label")])
  
  sp_full_extinct<-merge(sp_full_extinct, sp_raw, by=c("sp_id", "NB", "DA"))
  sp_full_extinct<-sp_full_extinct[!is.na(seed_id)]
  
  sp_full_continents<-sp_full_continents[current_continent!="Unknown"]
  sp_full_continents<-rbindlist(list(sp_full_continents, sp_full_extinct), use.names=T)
  sp_full_continents[parent_continent=="Unknown" & year-from==1, parent_continent:=""]
  #sp_full_continents[type=="Speciation" & is.na(parent_continent)]
  
  #sp_full_continents[previous_continent=="North America" & current_continent=="North America" & parent_continent=="Unknown"]
  
  sp_full_continents$type<-""
  sp_full_continents$gain.continent<-""
  sp_full_continents$loss.continent<-""
  
  combinations<-sp_full_continents[, .(N=.N), 
                                   by=list(parent_continent, previous_continent,
                                           current_continent, type, gain.continent,
                                           loss.continent)]
  dim(combinations)
  setorderv(combinations, c("previous_continent", "current_continent", "parent_continent"))
  if (F){
    
    oldcombinations<-fread("/media/huijieqiao/Butterfly/GABI/Data/20251213/Tables/full.combination.csv")
    combination.new<-merge(combinations[,c("parent_continent",
                                           "previous_continent",
                                           "current_continent", "N"
    )], oldcombinations, 
    by=c("parent_continent",
         "previous_continent",
         "current_continent"
    ), all=T)
    
    fwrite(combination.new, 
           "../Data/Tables/full.combination.csv")
  }
  
  ##Detect the type of species
  combinations<-fread( "../Data/Tables/full.combination.csv")
  dim(combinations)
  i=1
  for (i in c(1:nrow(combinations))){
    com<-combinations[i]
    print(paste(i, nrow(combinations), com$previous_continent, 
                com$current_continent, com$parent_continent,
                com$type,com$gain.continent,
                com$loss.continent))
    sp_full_continents[previous_continent==com$previous_continent &
                         current_continent==com$current_continent &
                         parent_continent==com$parent_continent, 
                       `:=`(type=com$type, gain.continent=com$gain.continent, 
                            loss.continent=com$loss.continent)]
    
  }
  sp_full_continents[previous_continent=="South America" & current_continent=="Two bridges"]
  
  event.N<-sp_full_continents[type=="",.(N=.N), by=list(parent_continent, previous_continent, current_continent, type)]
  fwrite(event.N, 
         "../Data/full.event.N.csv")
  table(sp_full_continents$type)
  
  sp_full_continents$south.america<-0
  sp_full_continents$north.america<-0
  sp_full_continents[gain.continent %in% c("North America", "Two continents"),
                     north.america:=1]
  
  sp_full_continents[gain.continent %in% c("South America", "Two continents"),
                     south.america:=1]
  
  sp_full_continents[loss.continent %in% c("North America", "Two continents"),
                     north.america:=-1]
  
  sp_full_continents[loss.continent %in% c("South America", "Two continents"),
                     south.america:=-1]
  #sp_full_continents[south.america==1 & north.america==1]
  if (F){
    xxx<-sp_full_continents[,.(N=length(unique(sp_id))), by=list(Parent)]
    xxx[N==3]
    sp_full_continents[Parent=="33100-2-1-2-2-1" & type=="Speciation"]
  }
  idx <- sp_full_continents[
    type == "Speciation" & current_continent %in% c("North America", "South America"), 
    .I[2],
    by = .(Parent, current_continent)
  ]$V1
  sp_full_continents[na.omit(idx)]
  sp_full_continents[na.omit(idx), gain.continent := ""]
  
  sp_full_continents[type==""][1]
  
  saveRDS(sp_full_continents, "../Data/Tables/sp_full_continents.NULL.rda")
  
  #sp[year==1604 & seed_id==12 & NB=="TINY" & DA=="POOR"]
  sp_full_continents[year==-1604 & seed_id==12 & NB=="TINY" & DA=="POOR"]
}
