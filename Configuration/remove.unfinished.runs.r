library(data.table)
library(RSQLite)
library(DBI)
setwd("/media/huijieqiao/Butterfly/GABI/GABI")
target<-"/media/huijieqiao/Butterfly/GABI/Results"
folders<-list.dirs(target, full.names=T)
length(folders)

folders<-folders[2:length(folders)]
N<-0

folders<-folders[!folders %in% c("/media/huijieqiao/Butterfly/GABI/Results/5060.HUGE.GOOD.SY_50",
                                 "/media/huijieqiao/Butterfly/GABI/Results/9245.BROAD.GOOD.SY_50",
                                 "/media/huijieqiao/Butterfly/GABI/Results/12584.HUGE.GOOD.SY_50",
                                 "/media/huijieqiao/Butterfly/GABI/Results/6130.BROAD.GOOD.SY_50",
                                 "/media/huijieqiao/Butterfly/GABI/Results/6375.BROAD.GOOD.SY_50",
                                 "/media/huijieqiao/Butterfly/GABI/Results/3755.BROAD.GOOD.SY_50")]
for (f in folders){
  files<-list.files(f)
  if (length(files)<3){
    print(f)
    unlink(f, recursive=T)
    N<-N+1
  }
}
N
