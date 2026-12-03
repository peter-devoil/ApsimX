rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/opt-chickpea/")

#DBDir <- "../Dropbox-20260709/"

DBDir <- "../TeamsFolder-20260909/"

library(tidyr)
library(dplyr)
library(lubridate)
library(data.table)
library(purrr)
library(stringr)
library(readxl)
library(apsimx)
library(ggplot2)
library(gridExtra)
library(plotly)


NaPA_Management <-read_xlsx(paste0(DBDir, 'Database/NaPA_Mod_Management.xlsx'), guess_max = 50000) %>%
  separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove = T) %>%
  mutate(WaterTrt = `Design::WaterTrt`,
         Variety = `Design::Variety`,
         #TOSDate = as.Date(`Design::TOSDate`, format="%d/%m/%Y"),
         #TOSDate = case_when(is.na(TOSDate) ~ as.Date(TOSDateJw), T ~ TOSDate), ## FIXME
         TOS = paste0("TOS", `Design::TOS`),
         TOSDate = as.Date(`Design::TOSDate`),
         RowSpacing_cm = `Design::RowSpacing_cm`,
         CropSown = ifelse(`Design::Crop`=="Mixed", MixedCropType, `Design::Crop`),
         CropSown = ifelse(CropSown %in% c("Desi", "Kabuli"), "Chickpea", CropSown),
         SiteKey = paste(Year, State, SiteName, CropSown, TrialType, sep = "_"),
         Crop = CropSown,
         #         id = ifelse(AgronomyTrt == "None", 
         #                     tolower(paste(Year, State, SiteName, Crop, TrialType, TOS, Variety, WaterTrt, sep = "_")),
         #                     tolower(paste(Year, State, SiteName, Crop, TrialType, TOS, Variety, WaterTrt, AgronomyTrt, sep = "_")))
         id = ifelse(is.na(`Design::AgronomyTrt`), 
                     tolower(paste(SiteKey, paste0("TOS", `Design::TOS`), `Design::Variety`, `Design::WaterTrt`, sep = "_")),
                     tolower(paste(SiteKey, paste0("TOS", `Design::TOS`), `Design::Variety`, `Design::WaterTrt`, `Design::AgronomyTrt`, sep = "_"))),
         Population = NA) %>%
  select(ExpNo, SiteKey, id, WaterTrt, Crop, Variety, TOS, TOSDate, Population, RowSpacing_cm, SowingDepth_mm, NApplied_kgha) %>%
  mutate(SowingDepth_mm = ifelse(SowingDepth_mm > 100, SowingDepth_mm / 10, SowingDepth_mm)) %>%
  filter(!is.na(SowingDepth_mm)) %>%
  unique()

load("../NaPA-R/allApsim.RData")
observed <- observedPhenology %>%
  select(id, Chickpea.Phenology.EmergenceDAS)
         
allApsim <- read_apsimx("./NaPA-all.db", simplify=FALSE)

df <- observedPhenology %>%
  select(SimulationName, id, Chickpea.Phenology.EmergenceDAS) %>%
  left_join(NaPA_Design %>% select(id, SiteName, TrialType, Crop, TOSDate) %>% unique(), by="id") %>%
  filter(TrialType == "Detailed", Crop == "Chickpea", 
         is.finite(Chickpea.Phenology.EmergenceDAS)) %>%
  mutate(Clock.Today = TOSDate + Chickpea.Phenology.EmergenceDAS)

predicted <- allApsim$DailyReport %>% 
  separate(Experiment, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  mutate(Clock.Today = as.Date(Clock.Today),
         SoilTemperature = `SoilTemperature.Value(1)`) %>%
  select(SimulationName, id, Year, Clock.Today, 
         Chickpea.Phenology.ThermalTime, 
         Weather.MinT, SoilTemperature)
  
df2 <- df %>%
  reframe(SimulationName, Clock.Today = seq(TOSDate, Clock.Today),
          EmergenceDAS = Chickpea.Phenology.EmergenceDAS, 
          .by=c(SimulationName, SiteName)) %>%
  left_join( predicted, by=c("SimulationName",  "Clock.Today")) %>%
  filter(complete.cases(.))

df3 <- df2 %>%
  group_by(SimulationName, SiteName, id,  EmergenceDAS) %>%
  summarise(TT_Air = sum(Chickpea.Phenology.ThermalTime),
            ST_Soil = sum(SoilTemperature)) %>%
  merge(NaPA_Management %>% select(id, ExpNo, SowingDepth_mm), by = "id") %>%
  mutate(sr = 90 + SowingDepth_mm * 0.002) %>%
  pivot_longer(cols=c(TT_Air, ST_Soil))

g <- ggplot(df3) + 
  geom_point(aes(x=EmergenceDAS, y = value, 
                 colour=SowingDepth_mm, 
                 text = paste("<br>", ExpNo, SiteName))) +
  theme_minimal() +
  facet_wrap(~name)


ggplotly(g)
