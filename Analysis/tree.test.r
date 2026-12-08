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

"5492.BROAD.POOR.SY_50"

log<-"~/mnt/Butterfly/GABI/Results/39407.HUGE.GOOD.SY_50/39407.HUGE.GOOD.SY_50.sqlite"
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

