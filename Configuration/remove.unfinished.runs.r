library(data.table)
library(RSQLite)
library(DBI)
setwd("/media/huijieqiao/Butterfly/GABI/GABI")
target<-"/media/huijieqiao/WD10T_12/GABI/Results_Shuffling"
folders<-list.dirs(target, full.names=T)
length(folders)

folders<-folders[2:length(folders)]
N<-0


for (f in folders){
  files<-list.files(f)
  if (length(files)<3){
    print(f)
    unlink(f, recursive=T)
    N<-N+1
  }
}
N
