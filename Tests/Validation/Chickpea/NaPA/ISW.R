rm(list=ls())

library(tidyr)
library(dplyr)
library(data.table)
library(purrr)
library(stringr)
library(readxl)
library(writexl)
library(apsimx)
library(ggplot2)
library(plotly)
library(ggpmisc)

#DBDir <- "../Dropbox-20260709/"
DBDir <- "../TeamsFolder-20260909/"

load("../NaPA-R/allApsim.RData")
observedPartitioning <- observedPartitioning %>%
  mutate(Clock.Today = as.Date(Clock.Today))

allApsim <- read_apsimx("./NaPA.db", simplify=FALSE)

predicted <- allApsim$HarvestReport %>% 
  separate(Experiment, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  mutate(Clock.Today = as.Date(Clock.Today)) %>%
  filter(TrialType == "Detailed", Year > 2021, 
         !(Site == "Kalkee" & Year == 2024),
         !(Site == "Gatton" & Year == 2024)) 

View(predicted %>%
  group_by(Site, Year, TOS) %>%
  summarise(ISW = mean(Chickpea_WaterAtSowing)))
