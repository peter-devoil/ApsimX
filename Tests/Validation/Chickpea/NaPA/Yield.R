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
library(yardstick)

#DBDir <- "../Dropbox-20260709/"
DBDir <- "../TeamsFolder-20260909/"

load("../NaPA-R/allApsim.RData")
observedPartitioning <- observedPartitioning %>%
  mutate(Clock.Today = as.Date(Clock.Today))

allApsim <- read_apsimx("./NaPA.db", simplify=FALSE)

predicted <- allApsim$DailyReport %>% 
  separate(Experiment, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  mutate(Clock.Today = as.Date(Clock.Today)) %>%
  filter(TrialType == "Detailed", Year > 2021, 
         !(Site == "Kalkee" & Year == 2024),
         !(Site == "Gatton" & Year == 2024)) 


#Biomass
meta <- predicted %>%
  select(SimulationName, Year, State, Site, TOS, Variety, WaterTrt) %>%
  unique()
g <- ggplot(predicted,
            aes(x=Clock.Today)) +
  geom_line(aes(y=Chickpea.AboveGround.Wt, group=SimulationID, colour=WaterTrt)) +
  geom_point(data=observedHarvests%>% merge(meta, by="SimulationName"),
             aes(y=Chickpea.AboveGround.Wt, colour=WaterTrt))  + 
  theme(legend.position = "none")  +
  facet_wrap(~paste(Site, Year), scales = "free_x") + theme_minimal()
g
#ggplotly(g, tooltip=c("Site", "WaterTrt"))

# Biomass by water trt
g <- ggplot(predicted , 
            aes(x=Clock.Today)) +
  geom_line(aes(y=Chickpea.AboveGround.Wt, group=SimulationID, colour=WaterTrt)) +
  geom_point(data=observedHarvests%>% merge(meta, by="SimulationName"), 
             aes(y=Chickpea.AboveGround.Wt, colour=WaterTrt))  + 
  facet_wrap(~Site + Year, scales = "free_x") + theme_minimal() +theme(legend.position = "none")
g
#ggplotly(g, tooltip=c("Site", "WaterTrt"))

#Pod number
df <- merge(predicted %>% select(Site, Year, SimulationName, Clock.Today, Chickpea.Pod.Number),
            observedHarvests %>% 
              select(SimulationName, Clock.Today,Chickpea.Grain.Wt, Chickpea.Pod.Number_m2) %>%
              rename(Chickpea.Pod.Number = Chickpea.Pod.Number_m2),
            by=c("SimulationName", "Clock.Today"), suffixes = c(".pred", ".obs")) %>%
  filter(complete.cases(.)) 

r2 <- rsq(df, Chickpea.Pod.Number.obs, 
          Chickpea.Pod.Number.pred)$.estimate
ggplot(df, aes(x=Chickpea.Pod.Number.obs, y=Chickpea.Pod.Number.pred, colour=Site)) +
  geom_abline(slope=1) +
  geom_point() +
  annotate("text", 
           x =50, y = 600, 
           label = paste("r²=", round(r2,3)),
           size = 3) +
  theme_minimal()


# Final harvest data
predicted <- allApsim$HarvestReport %>% 
  separate(Experiment, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  mutate(Clock.Today = as.Date(Clock.Today))

df <- merge(predicted %>% select(Site, Year, SimulationName, Clock.Today, Chickpea.Grain.Wt),
            observedHarvests %>% 
              select(SimulationName, Clock.Today,Chickpea.Grain.Wt) ,
            by=c("SimulationName"), suffixes = c(".pred", ".obs")) %>%
  filter(complete.cases(.)) 

r2 <- rsq(df, Chickpea.Grain.Wt.obs, 
          Chickpea.Grain.Wt.pred)$.estimate
ggplot(df, aes(x=Chickpea.Grain.Wt.obs, y=Chickpea.Grain.Wt.pred, colour=Site)) +
  geom_abline(slope=1) +
  geom_point() +
  annotate("text", 
           x =50, y = 600, 
           label = paste("r²=", round(r2,3)),
           size = 3) +
  theme_minimal()

