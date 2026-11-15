library(dggridR)
library(terra)
library(sf)
library(dplyr)
library(furrr)
library(RSQLite)
library(reshape2)
library(data.table)
library(ggplot2)
library(ggmap)
library(patchwork)
setwd("/media/huijieqiao/Butterfly/GABI/GABI")
source("Figures/common.r")
if (F){
  conn<-dbConnect(RSQLite::SQLite(), "../Configuration/configuration.sqlite")
  pr<-data.table(dbReadTable(conn, "pr"))
  tasmax<-data.table(dbReadTable(conn, "tasmax"))
  tasmin<-data.table(dbReadTable(conn, "tasmin"))
  dist<-data.table(dbReadTable(conn, "distances"))
  dbDisconnect(conn)
  pr_se<-pr[, .(v=mean(v), sd_v=sd(v)), by=list(year)]
  tasmax_se<-tasmax[, .(v=mean(v), sd_v=sd(v)), by=list(year)]
  tasmin_se<-tasmin[, .(v=mean(v), sd_v=sd(v)), by=list(year)]
  
  pr_continent<-merge(pr, cells, by="global_id")
  tasmax_continent<-merge(tasmax, cells, by="global_id")
  tasmin_continent<-merge(tasmin, cells, by="global_id")
  
  pr_se_continent<-pr_continent[, .(v=mean(v), sd_v=sd(v)), by=list(year, continent)]
  tasmax_se_continent<-tasmax_continent[, .(v=mean(v), sd_v=sd(v)), by=list(year, continent)]
  tasmin_se_continent<-tasmin_continent[, .(v=mean(v), sd_v=sd(v)), by=list(year, continent)]
  
  tasmax_se_continent$continent<-factor(tasmax_se_continent$continent,
                                        levels=c("North America",
                                                 "South America",
                                                 "bridge1",
                                                 "bridge2"),
                                        labels=c("North America",
                                                 "South America",
                                                 "Isthmus", 
                                                 "Caribbean"))
  tasmin_se_continent$continent<-factor(tasmin_se_continent$continent,
                                        levels=c("North America",
                                                 "South America",
                                                 "bridge1",
                                                 "bridge2"),
                                        labels=c("North America",
                                                 "South America",
                                                 "Isthmus", 
                                                 "Caribbean"))
  
  pr_se_continent$continent<-factor(pr_se_continent$continent,
                                    levels=c("North America",
                                             "South America",
                                             "bridge1",
                                             "bridge2"),
                                    labels=c("North America",
                                             "South America",
                                             "Isthmus", 
                                             "Caribbean"))
  
  
  
  max_tas_year<-tasmax_se[v==max(tasmax_se$v)]$year
  min_tas_year<-tasmin_se[v==min(tasmin_se$v)]$year
  max_pr_year<-pr_se[v==max(pr_se$v)]$year
  min_pr_year<-pr_se[v==min(pr_se$v)]$year
  
  wc_col<-c(color_low, color_high)
  x_label<-"Million years ago (Mya)"
  
  null_year<-data.frame(year=c(-3600, c(max_tas_year, min_tas_year, max_pr_year, min_pr_year) * -2),
                        label=c("Start", "Hottest", "Coldest", "Wettest", "Driest"))
  saveRDS(null_year, "../Data/Tables/null.year.rda")
  p_curve <- ggplot(tasmax_se, aes(x = year * -2, y=v))+
    geom_line(aes(y = v), colour = color_high)+
    geom_line(data=tasmin_se, aes(y = v), colour = color_mid2)+
    geom_line(data=pr_se, aes(y = v /3 - 300), colour = color_low)+
    geom_vline(aes(xintercept = -3600), linetype=2)+
    geom_vline(data=null_year, aes(xintercept = year),linetype=2)+
    geom_text(
      data = null_year,
      aes(x = year, y = Inf, label = label),
      vjust = 1.5,
      angle = 0,
      inherit.aes = FALSE
    )+
    scale_y_continuous(sec.axis = sec_axis(~(.+300) * 3, name = "Precipitation (mm/year)"))+
    scale_x_continuous(
      breaks = c(-3800, -3600, -3000, -2000, -1000, 0), 
      labels = c("3.8", "3.6", "3.0", "2.0", "1.0", "0.0")
    )+
    labs(y = "Temperature (°C)",
         x = x_label)+
    #xlim(-120, 0)+
    theme_bw()+
    theme(#axis.title.y = element_text(colour = color_high),
      #axis.line.y = element_line(color = color_high), 
      #axis.ticks.y = element_line(color = color_high),
      #axis.text.y = element_text(colour = color_high),
      axis.title.y.right = element_text(colour = color_low),
      axis.line.y.right = element_line(color = color_low), 
      axis.ticks.y.right = element_line(color = color_low),
      axis.text.y.right = element_text(colour = color_low))
  
  p_curve
  ggsave(p_curve, filename="../Figures/Climate_curve/Climate_curve_with_NULL.png", width=10, height=5)
  ggsave(p_curve, filename="../Figures/Climate_curve/Climate_curve_with_NULL.pdf", width=10, height=5, bg="white")
  
  set.seed(1024)
  new_years<-sample(unique(tasmax_se[year<1800]$year))
  
  saveRDS(new_years, "../Data/Tables/shuffling.year.rda")
  tasmax_se[year<1800]$year<-new_years
  tasmin_se[year<1800]$year<-new_years
  pr_se[year<1800]$year<-new_years
  
  
  p_curve <- ggplot(tasmax_se, aes(x = year * -2, y=v))+
    geom_line(aes(y = v), colour = color_high)+
    geom_line(data=tasmin_se, aes(y = v), colour = color_mid2)+
    geom_line(data=pr_se, aes(y = v /3 - 300), colour = color_low)+
    scale_y_continuous(sec.axis = sec_axis(~(.+300) * 3, name = "Precipitation (mm/year)"))+
    scale_x_continuous(
      breaks = c(-3800, -3600, -3000, -2000, -1000, 0), 
      labels = c("3.8", "3.6", "3.0", "2.0", "1.0", "0.0")
    )+
    labs(y = "Temperature (°C)",
         x = x_label)+
    #xlim(-120, 0)+
    theme_bw()+
    theme(#axis.title.y = element_text(colour = color_high),
      #axis.line.y = element_line(color = color_high), 
      #axis.ticks.y = element_line(color = color_high),
      #axis.text.y = element_text(colour = color_high),
      axis.title.y.right = element_text(colour = color_low),
      axis.line.y.right = element_line(color = color_low), 
      axis.ticks.y.right = element_line(color = color_low),
      axis.text.y.right = element_text(colour = color_low))
  
  p_curve
  ggsave(p_curve, filename="../Figures/Climate_curve/Climate_curve_shuffing.png", width=10, height=5)
  ggsave(p_curve, filename="../Figures/Climate_curve/Climate_curve_shuffing.pdf", width=10, height=5, bg="white")
}

if (F){
  null_year<-data.table(readRDS("../Data/Tables/null.year.rda"))
  
  conn<-dbConnect(RSQLite::SQLite(), "../Configuration/configuration.sqlite")
  environments<-data.table(dbReadTable(conn, "environments"))
  mask<-data.table(dbReadTable(conn, "mask"))
  pr<-data.table(dbReadTable(conn, "pr"))
  tasmax<-data.table(dbReadTable(conn, "tasmax"))
  tasmin<-data.table(dbReadTable(conn, "tasmin"))
  tasmean<-data.table(dbReadTable(conn, "tasmean"))
  dist<-data.table(dbReadTable(conn, "distances"))
  dbDisconnect(conn)
  
  for (l in null_year$label){
    print(l)
    item<-null_year[label==l]
    target<-sprintf("../Configuration/%s.sqlite", l)
    if (file.exists(target)){
      #next()
    }
    
    pr_new<-copy(pr)
    tasmax_new<-copy(tasmax)
    tasmin_new<-copy(tasmin)
    tasmean_new<-copy(tasmean)
    dist_new<-copy(dist)
    pr_new[year<=1800, v:=v[year==-1 * item$year/2], by=global_id]
    tasmax_new[year<=1800, v:=v[year==-1 * item$year/2], by=global_id]
    tasmin_new[year<=1800, v:=v[year==-1 * item$year/2], by=global_id]
    tasmean_new[year<=1800, v:=v[year==-1 * item$year/2], by=global_id]
    
    conn<-dbConnect(RSQLite::SQLite(), target)
    dbWriteTable(conn, "pr", pr_new, overwrite=T)
    dbWriteTable(conn, "tasmax", tasmax_new, overwrite=T)
    dbWriteTable(conn, "tasmin", tasmin_new, overwrite=T)
    dbWriteTable(conn, "tasmean", tasmean_new, overwrite=T)
    dbWriteTable(conn, "distances", dist_new, overwrite=T)
    dbWriteTable(conn, "environments", environments, overwrite=T)
    dbWriteTable(conn, "mask", mask, overwrite=T)
    dbDisconnect(conn)
  }
  
  shuffling.year<-readRDS("../Data/Tables/shuffling.year.rda")
  
  pr_new<-copy(pr)
  tasmax_new<-copy(tasmax)
  tasmin_new<-copy(tasmin)
  tasmean_new<-copy(tasmean)
  pr_new$old_year<-pr_new$year
  tasmax_new$old_year<-tasmax_new$year
  tasmin_new$old_year<-tasmin_new$year
  tasmean_new$old_year<-tasmean_new$year
  
  for (i in c(1:length(shuffling.year))){
    print(paste(i, length(shuffling.year)))
    pr_new[year==(i-1), v:=pr[year==shuffling.year[i]]$v]
    tasmax_new[year==(i-1), v:=tasmax[year==shuffling.year[i]]$v]
    tasmin_new[year==(i-1), v:=tasmin[year==shuffling.year[i]]$v]
    tasmean_new[year==(i-1), v:=tasmean_new[year==shuffling.year[i]]$v]
    
  }
  pr_new$old_year<-NULL
  tasmax_new$old_year<-NULL
  tasmin_new$old_year<-NULL
  tasmean_new$old_year<-NULL
  
  conn<-dbConnect(RSQLite::SQLite(), "../Configuration/shuffling.sqlite")
  dbWriteTable(conn, "pr", pr_new)
  dbWriteTable(conn, "tasmax", tasmax_new)
  dbWriteTable(conn, "tasmin", tasmin_new)
  dbWriteTable(conn, "tasmean", tasmean_new, overwrite=T)
  dbWriteTable(conn, "distances", dist_new)
  dbWriteTable(conn, "environments", environments, overwrite=T)
  dbWriteTable(conn, "mask", mask, overwrite=T)
  dbDisconnect(conn)
}

if (F){
  db<-c(
    "Coldest",
    "Driest",
    "Hottest",
    "shuffling",
    "Start",
    "Wettest"
  )
  all<-list()
  for (l in db){
    print(l)
    conn<-dbConnect(RSQLite::SQLite(), sprintf("../Configuration/%s.sqlite", l))
    pr<-data.table(dbReadTable(conn, "pr"))
    tasmax<-data.table(dbReadTable(conn, "tasmax"))
    tasmin<-data.table(dbReadTable(conn, "tasmin"))
    dist<-data.table(dbReadTable(conn, "distances"))
    dbDisconnect(conn)
    pr_se<-pr[, .(v=mean(v), sd_v=sd(v), senario=l, var="pr"), by=list(year)]
    tasmax_se<-tasmax[, .(v=mean(v), sd_v=sd(v), senario=l, var="tasmax"), by=list(year)]
    tasmin_se<-tasmin[, .(v=mean(v), sd_v=sd(v), senario=l, var="tasmin"), by=list(year)]
    all[[l]]<-rbindlist(list(pr_se, tasmax_se, tasmin_se))
  }
  all_df<-rbindlist(all)
  
  p_curve<-ggplot(all_df, aes(x = year * -2, y=v))+
    geom_line(aes(y = v, colour = senario))+
    scale_x_continuous(
      breaks = c(-3800, -3600, -3000, -2000, -1000, 0), 
      labels = c("3.8", "3.6", "3.0", "2.0", "1.0", "0.0")
    )+
    facet_wrap(~var, scale="free", nrow=3)+
    #xlim(-120, 0)+
    theme_bw()
  
  p_curve
  ggsave(p_curve, filename="../Figures/Climate_curve/Climate_curve_null.png", width=10, height=10)
  ggsave(p_curve, filename="../Figures/Climate_curve/Climate_curve_null.pdf", width=10, height=10, bg="white")
  
  
}