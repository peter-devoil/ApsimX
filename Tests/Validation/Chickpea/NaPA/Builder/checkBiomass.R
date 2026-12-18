rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

DBDir <- "../Dropbox-20260709/"

library(tidyr)
library(dplyr)
library(purrr)
library(stringr)
library(readxl)
library(ggplot2)
library(tidymodels)

# Simulations
load("allApsim.RData")
predicted <- apsim.harvest %>%  
  filter(CropHarvested=="Chickpea") %>%
  mutate(id = tolower(paste(Experiment, TOS, Variety, WaterTrt, sep="_")),
         HarvestDate = as.Date(Date),
         SowingDate = as.Date(Chickpea_SowingDate))

observed <- read.csv("ObservedHarvest.csv") %>%
  #separate(SiteKey, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove =F) %>%
  mutate(TOSDate = as.Date(TOSDate, format="%d/%m/%Y")) %>%
  rename(`Experiments::SiteKey` = `Experiments..SiteKey`) %>%
  mutate(id = tolower(paste(`Experiments::SiteKey`, TOS, Variety, WaterTrt, sep = "_"))) 

df <- observed %>% 
  filter(!is.na(Chickpea_BiomassWt), HarvestStage == "Maturity") %>%
  rename(Biomass.obs = Chickpea_BiomassWt) %>% # treatment means
  merge(predicted %>% select(id, Chickpea_BiomassWt) %>% rename(Biomass.pred = Chickpea_BiomassWt))

ggplot(df) + 
  geom_abline(slope=1, colour="grey") +
  #geom_point(aes(x=Biomass.obs, y=Biomass.pred, colour=WaterTrt)) +
  geom_point(aes(x=Biomass.obs, y=Biomass.pred, colour=`Experiments::SiteKey`)) +
  coord_obs_pred() + 
  labs(title="Chickpea Biomass", x="Observed (g/m2)", y ="Predicted (g/m2)") + 
  theme_minimal()

