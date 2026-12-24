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
library(gridExtra)
library(yardstick)

DBDir <- "../TeamsFolder-20261216/"

load("./allApsim.RData")

allApsim <- read_apsimx("./NaPA-all.db", value="all", simplify=FALSE)

predicted <- allApsim$DailyReport %>% 
  separate(Experiment, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  mutate(Clock.Today = as.Date(Clock.Today),
         SiteYear = paste(Site, Year, sep="-")) %>%
  filter(TrialType == "Detailed", Year > 2021) 
#!(Site == "Kalkee" & Year == 2024),
#!(Site == "Gatton" & Year == 2024)) 

ggplot() + 
  geom_line(data = predicted, aes(x = Clock.Today, y=as.numeric(Chickpea.RootUptakesArbitrator.WaterDemand.MM), group=SimulationName, colour=TOS)) + 
  #geom_vline(aes(xintercept=StartPodding, colour="red")) +
  labs(x="", y = "SW Demand (mm)") +
  facet_wrap(~paste(Site , Year), scales = "free_x") +
  theme_minimal()

ggplot() + 
  geom_line(data = predicted, aes(x = Clock.Today, y=as.numeric(Chickpea.RootUptakesArbitrator.WaterSupply.MM), group=SimulationName, colour=WaterTrt)) + 
  #geom_vline(aes(xintercept=StartPodding, colour="red")) +
  labs(x="", y = "SW Supply (mm)") +
  facet_wrap(~paste(Site , Year), scales = "free_x") +
  theme_minimal()

ggplot() + 
  geom_line(data = predicted,
            aes(x = Clock.Today, 
                y=as.numeric(Chickpea.RootUptakesArbitrator.WaterSupply.MM), 
                group=SimulationName, colour=TOS)) + 
  #geom_vline(aes(xintercept=StartPodding, colour="red")) +
  labs(x="", y = "SW Supply (mm)") +
  facet_wrap(~paste(Site , Year), scales = "free_x") +
  theme_minimal()

df <- observedPhenology %>%
  select(SimulationName, 
         Chickpea.Phenology.EmergenceDAS,
         Chickpea.Phenology.StartFloweringDAS,
         Chickpea.Phenology.StartPoddingDAS,
         Chickpea.Phenology.MaturityDAS) %>%
  left_join(NaPA_Design %>% 
              mutate(SimulationName = paste0(Year,"_", State, "_", SiteName, "_",
                                             Crop, "_", TrialType, "TOS", TOS, "Variety", 
                                             Variety, "WaterTrt", WaterTrt, 
                                             ifelse(AgronomyTrt == "None", "", AgronomyTrt), sep = "")) %>%
              select(SimulationName, TrialType, SiteName, Crop, TOS, Year, TOSDate) %>% unique(), by="SimulationName") %>%
  rename(Site = SiteName) %>%
  filter(TrialType == "Detailed", Crop == "Chickpea",
         (Site == "Bolgart" & Year == 2024) | 
           (Site == "Dooen" & Year == 2023) |
           (Site == "Gatton" & Year == 2022) |
           (Site == "Gatton" & Year == 2023) |
           (Site == "Kalkee" & Year == 2022) |
           (Site == "Northam" & Year == 2023) |
           (Site == "WaggaWagga" & Year == 2022)) %>%
  mutate(StartFlowering = TOSDate + Chickpea.Phenology.StartFloweringDAS,
         StartPodding = TOSDate + Chickpea.Phenology.StartPoddingDAS,
         Maturity = TOSDate + Chickpea.Phenology.MaturityDAS)

ggplot() + 
  geom_line(data = predicted %>% mutate(
    SDR = as.numeric(Chickpea.RootUptakesArbitrator.WaterSupply.MM) / as.numeric(Chickpea.RootUptakesArbitrator.WaterDemand.MM),
    SDR_b = pmin(7.5, SDR)), 
    aes(x = Clock.Today, y=SDR_b, group=SimulationName, colour=WaterTrt)) + 
  geom_hline(yintercept=1, colour="blue") +
  geom_point(data = df, aes(x=StartFlowering, colour="Flowering"), y=1, size=2) +
  #geom_point(data = df, aes(x=StartPodding), y=1, colour="brown", size=2) +
  geom_point(data = df, aes(x=Maturity, colour="Maturity"), y=1, size=2) +
  labs(x="", y = "SDratio") +
  facet_wrap(~paste(Site, Year), scales = "free_x") +
  scale_y_continuous(limits=c(0,7.5)) +
  theme_minimal()

# Environment peri reproductive
df.e <- allApsim$DailyReport %>% 
  separate(Experiment, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  mutate(Clock.Today = as.Date(Clock.Today)) %>%
  select(SimulationName, id, Clock.Today, 
         Chickpea.Phenology.ThermalTime, 
         Weather.MinT)

ggplot() + 
  geom_line(data = predicted, 
            aes(x = Clock.Today, y=Weather.MinT, group=SimulationName, colour=WaterTrt)) + 
  geom_hline(yintercept=1, colour="blue") +
  geom_point(data = df, aes(x=StartFlowering, colour="Flowering"), y=1, size=2) +
  geom_point(data = df, aes(x=StartPodding), y=1, colour="brown", size=2) +
  geom_point(data = df, aes(x=Maturity, colour="Maturity"), y=1, size=2) +
  labs(x="", y = "Min T (oC)") +
  facet_wrap(~paste(Site, Year), scales = "free_x") +
  theme_minimal()
