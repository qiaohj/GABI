library(data.table)
library(sf)
library(RSQLite)
library(DBI)
library(ggplot2)
setwd("/media/huijieqiao/Butterfly/GABI/GABI")
target<-"/media/huijieqiao/Butterfly/GABI/Results"
#target<-"/media/huijieqiao/Butterfly/GABI/Results"
seeds<-readRDS("../Data/Tables/random.seeds.threshold.by.nb.distance.99.rda")
seeds<-unique(seeds[,.(continent, seed_id, nb, da)])
speciation_years<-50
folders<-sprintf("/media/huijieqiao/Butterfly/GABI/Results/%d.%s.%s.SY_%d",
                 seeds$seed_id, seeds$nb, seeds$da, speciation_years)
length(folders)
ns<-read_sf("../Shape/isea3h8/N_S_America.shp")
ns<-data.table(ns)
ns$geometry<-NULL
f<-folders[1]
folders<-folders[sample(length(folders), length(folders))]
if (F){
  for (i in c(74:length(folders))){
    f<-folders[i]
    target<-sprintf("%s/continent_n_cells.rda", f)
    if (!file.exists(target)){
      next()
    }
    df<-readRDS(target)
    sp.x<-readRDS(sprintf("%s/%s.N.speciation.extinction.rda", f, basename(f)))
    
    
    n.sp<-length(unique(df[year==0]$sp_id))
    n.sp2<-sp.x[year==0]$N_SPECIES
    
    mydb <- dbConnect(RSQLite::SQLite(), "/media/huijieqiao/Butterfly/GABI/Results/39407.HUGE.GOOD.SY_50/39407.HUGE.GOOD.SY_50.sqlite")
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
    
    nodelabels<-vert.tree$node.label
    nnode<-Nnode(vert.tree)
    
    leaflabels<-vert.tree$tip.label
    nleaf<-Ntip(vert.tree)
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
    j=0
    for (j in c(1898:0)){
      #sub_df<-df[(year==j),]
      event_df[year==j]$N_SPECIES<-nrow(nodes[from>=j&to<=j & label=="SP2@198-0"])
      
      event_df[year==j]$N_ALL_SPECIES<-nrow(nodes[from>=j])
      sub_node<-nodes[to>=j]
      event_df[year==j]$N_SPECIATION<-nrow(sub_node[event=="SPECIATION"])
      event_df[year==j]$N_EXTINCTION<-nrow(sub_node[event=="EXTINCTION"])
      
      sub_node<-nodes[to==j]
      event_df[year==j]$N_SPECIATION_YEAR<-nrow(sub_node[event=="SPECIATION"])
      event_df[year==j]$N_EXTINCTION_YEAR<-nrow(sub_node[event=="EXTINCTION"])
      
    }
    
    xx<-fread("/media/huijieqiao/Butterfly/GABI/Results/39407.HUGE.GOOD.SY_50/39407.HUGE.GOOD.SY_50.log")
    xxxx<-xx[V1==0 & V6==1]
    length(unique(xxxx$V5))
    
    if (n.sp2==0 & n.sp==0){
      next()
    }
    
    if (n.sp2==0 & n.sp!=0){
      asdf1
    }
    if (n.sp/n.sp2<0.9){
      asdf2
    }
    if (file.size(target)<100){
      print(f)
      
      #unlink(target)
      
    }
    if (!file.exists(sprintf("%s/species.richness.rda", f))){
      print(f)
    }
  }
}

for (i in c(1:length(folders))){
  f<-folders[i]
  files<-list.files(f)
  
  #print(length(files))
  if (length(files)>=4){
    print(paste(f, i, length(folders)))
    target<-sprintf("%s/continent_n_cells.rda", f)
    if (file.exists(target)){
      next()
    }
    ff<-files[grepl("sqlite", files)]
    ff<-gsub("\\.sqlite", "", ff)
    saveRDS(NULL, target)
    log<-fread(sprintf("%s/%s.log", f, ff))
    colnames(log)<-c("year", "global_id", "group_id", "n", "sp_id", "suitable")
    log<-log[suitable==1]
    if (nrow(log)==0){
      next()
    }
    
    log.full<-merge(log, ns, by.x="global_id", by.y="seqnum")
    ids<-strsplit(ff, "\\.")[[1]]
    log.se<-log.full[, .(N=.N, 
                         seed_id=ids[1], 
                         nb=ids[2], da=ids[3]), 
                     by=list(year, continent, sp_id)]
    setorder(log.se, "year")
    saveRDS(log.se, target)
    
    log.div<-log.full[, .(N_SP=length(unique(sp_id)), 
                          seed_id=ids[1], 
                          nb=ids[2], da=ids[3]), 
                      by=list(year, continent, global_id)]
    saveRDS(log.div, sprintf("%s/species.richness.rda", f))
  }
}
