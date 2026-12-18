rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

library(tidyr)
library(dplyr)
library(purrr)
library(stringr)
library(readxl)
library(ggplot2)
library(jsonStrings)
options("jsonStrings.prettyPrint" = TRUE)
source("jsonV8.R")

# rclone sync CloudStor:Shared/NaPA/DataBase ./DataBase
DBDir <- "./DataBase/"

doit <- function (experiment, key)  {
  # Checks
  paw <- round(sum((experiment$DUL_mm.mm - experiment$CropLL_mm.mm) * experiment$Thickness_cm * 10), digits = 0)
  experiment <- experiment %>% 
    mutate(e0 = CropLL_mm.mm < AirDry_mm.mm,
           e1 = DUL_mm.mm < CropLL_mm.mm,
           e2 = CropLL_mm.mm < LL15_mm.mm,
           e3 = SAT_mm.mm < DUL_mm.mm,
           e4 = SAT_mm.mm > (1 - BD_g.cc) / 2.65,
           depth = MidPoint_mm)

  #simln <- jsonManip(paste0(paste0(unlist(strsplit(unique(experiment$`Experiments::SiteKey`), "_"))[c(2,4)], collapse=" "), ".apsimx"))
  #cmds <- read.csv(paste0(paste0(unlist(strsplit(unique(experiment$`Experiments::SiteKey`), "_"))[c(2,4)], collapse=" "), ".startingConditions.csv"))
  #cmds[grepl("*Initial*", cmds$command),]
  
  g <- experiment %>% 
    ggplot( aes(x = depth) ) +
    { if(any(!is.na(experiment$LL15_mm.mm))) geom_line(aes(y = LL15_mm.mm), colour = "orange") } +
    { if(any(!is.na(experiment$CropLL_mm.mm))) geom_line(aes(y = CropLL_mm.mm), colour = "green")  } +
    { if(any(!is.na(experiment$DUL_mm.mm))) geom_line(aes(y = DUL_mm.mm), colour = "blue") } +
    { if(any(!is.na(experiment$SAT_mm.mm))) geom_line(aes(y = SAT_mm.mm), colour = "brown") } +
    { if(any(experiment$e0, na.rm=T)) geom_point(aes(y = CropLL_mm.mm), colour = "red") } + 
    { if(any(experiment$e0, na.rm=T)) geom_text(aes(x=Inf, y=-Inf, hjust=1, vjust=1, label="cll < ad")) } +
    { if(any(experiment$e1, na.rm=T)) geom_point(aes(y = DUL_mm.mm), colour = "red") } + 
    { if(any(experiment$e1, na.rm=T)) geom_text(aes(x=Inf, y=-Inf, hjust=1, vjust=1, label="dul < cll")) } +
    { if(any(experiment$e2, na.rm=T)) geom_point(aes(y = LL15_mm.mm), colour = "red") } + 
    { if(any(experiment$e2, na.rm=T)) geom_text(aes(x=-Inf, y=Inf, hjust=1, vjust=1, label="cll < ll15")) } +
    { if(any(experiment$e3, na.rm=T)) geom_point(aes(y = SAT_mm.mm), colour = "red") } + 
    { if(any(experiment$e3, na.rm=T)) geom_text(aes(x=Inf, y=-Inf, hjust=1, vjust=1, label="sat < dul")) } +
    { if(any(experiment$e4, na.rm=T)) geom_point(aes(y = SAT_mm.mm), colour = "red") } + 
    { if(any(experiment$e4, na.rm=T)) geom_text(aes(x=Inf, y=-Inf, hjust=1, vjust=1, label="sat > maxSW (bd)")) } +
    geom_text(aes(x=Inf, y=-Inf, hjust=0, vjust=0, label=paste("PAW =" , paw, "mm"))) +
    scale_x_reverse() + #, labels = function(x) {-1 * x }) +
    coord_flip(ylim = c(extents$minx, extents$maxx)) +
    labs(y="Depth (mm)", x= "SW (mm/mm)", title=paste(unique(experiment$`Experiments::SiteKey`))) +
    theme_minimal()
  return(g)
}

sc <- read_xlsx(paste0(DBDir, 'NaPA_SoilCharacterisation.xlsx'))  %>% 
  mutate(MidPoint_mm = MidPoint_cm * 10) 
  
extents <- sc %>%
  summarise(minx = min(AirDry_mm.mm, DUL_mm.mm, LL15_mm.mm,	SAT_mm.mm,	CropLL_mm.mm, na.rm = T),
            maxx = max(AirDry_mm.mm, DUL_mm.mm, LL15_mm.mm,	SAT_mm.mm,	CropLL_mm.mm, na.rm = T),
            maxy = min(MidPoint_mm , na.rm=T),
            miny = max(MidPoint_mm , na.rm=T))
  
g <- sc %>%
  group_by(ExpNo) %>%
  filter(ExpNo==2022006) %>%
  group_map(doit) 
  
# fixme: include ISW. per plot vs site ranges as boxplots?
