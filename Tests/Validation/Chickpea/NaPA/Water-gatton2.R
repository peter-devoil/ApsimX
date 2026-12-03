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

setwd("~/work/Projects/GRDC NaPA 2022/opt-chickpea/")
DBDir <- "../TeamsFolder-20261123/"

load("../NaPA-R/allApsim.RData")
observedPartitioning <- observedPartitioning %>%
  mutate(Clock.Today = as.Date(Clock.Today))

allApsim <- read_apsimx("./NaPA.db", value="all", simplify=FALSE)

# Determine ISW
# Copied vvvvvvvvvvvv
NaPA_SoilWater<-read_xlsx(paste0(DBDir, 'Database/NaPA_Mod_SoilWater.xlsx'), guess_max = 50000) %>%
  separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  filter(Site %in% "Gatton" #as.character(unique(experiment$ExpNo)),
         #EventName == "PreSowing"
  ) 

experiment <- read_xlsx(paste0(DBDir, 'Database/NaPA_Design.xlsx'), guess_max = 5000) %>%
  separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  filter(Site %in% "Gatton") %>%
  select(ExpNo, TOS, TOSDate) %>% 
  unique() %>%
  mutate(TOSDate = as.Date(TOSDate, format="%d/%m/%Y"))

ISW <- NaPA_SoilWater %>%
  mutate(TOS = `Design::TOS`,
         Vol_mm.mm = suppressWarnings(as.numeric(Vol_mm.mm))) %>%
  select(PlotNo, TOS, SampleDate, LayerNo, CoreNo, midPoint_cm, Vol_mm.mm)  %>%
  merge(experiment %>% select(TOS, TOSDate) %>% unique(), by="TOS") %>%
  mutate(daysFromSowing = as.numeric(as.Date(SampleDate) - TOSDate)) %>%
  group_by(TOS) %>%
  filter(daysFromSowing == suppressWarnings(min(daysFromSowing, na.rm = T))) %>%
  ungroup()

ISW %>% select(TOS, TOSDate, SampleDate, daysFromSowing) %>% unique() %>% 
  mutate(note = paste("Initial Soil water for", TOS, "is", daysFromSowing, "days from sowing @", TOSDate)) %>%
  pull(note)

ISW.mean <- ISW %>% 
  group_by(TOS, LayerNo) %>%
  summarise(Vol_mm.mm = mean(Vol_mm.mm, na.rm = T),
            SampleDate = unique(SampleDate),
            midpoint = unique(midPoint_cm * 10),
            .groups="drop_last") 

ISW.apsim <-ISW.mean %>%
  group_by(TOS=paste0("TOS", TOS), SampleDate) %>%
  reframe(
    Vol_mm.mm = approx(midpoint, Vol_mm.mm,  phys$midpoint, rule = 2)$y,
    midpoint = phys$midpoint, 
    LayerNo = 1:nrow(phys))
# Copied ^^^^^^^^^^^^^^^^^^^

predicted <- allApsim$DailyReport %>% 
  separate(Experiment, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  mutate(Clock.Today = as.Date(Clock.Today),
         SiteYear = paste(Site, Year, sep="-")) %>%
  filter(Site == "Gatton") 

phys <- allApsim$Static %>%
  filter(SimulationName == predicted$SimulationName[1]) %>%
  pivot_longer(cols=contains("("), 
             names_to=c(".value", "LayerNo"),
             names_sep="\\(") %>% 
  mutate(LayerNo=as.numeric(gsub(")", "", LayerNo, fixed=T))) %>%
  arrange(LayerNo) %>%
  mutate(dlayer = cumsum(Soil.Physical.Thickness),
         midpoint = zoo::rollmean(c(0,dlayer),2))

##experiment <- read_xlsx(paste0(DBDir, 'Database/NaPA_Design.xlsx'), guess_max = 5000) %>%
#  filter(Site %in% "Gatton") %>%
#  select(ExpNo, PlotNo, PairPlotNo, TOS, TOSDate) %>% 
#  unique()
  
observed <- #read_xlsx("gattonSoilWater.xlsx") %>%
  NaPA_SoilWater %>%
  separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  filter(Site %in% "Gatton") %>%
  merge(read_xlsx(paste0(DBDir, 'Database/NaPA_Design.xlsx'), guess_max = 5000) %>%
          #filter(Site %in% "Gatton") %>%
          select(ExpNo, PlotNo, PairPlotNo, TOS, TOSDate) %>% 
          unique(), 
        by = c("ExpNo", "PlotNo")) %>%
  filter(!is.na(TOS)) %>%
  group_by(PlotNo, SampleDate) %>%
  mutate(
    Thickness = case_when(
      LayerDepth_cm == "0-10" ~ 100,
      LayerDepth_cm == "10-20" ~ 100,
      LayerDepth_cm == "20-50" ~ 300,
      LayerDepth_cm == "50-80" ~ 300,
      LayerDepth_cm == "80-110" ~ 300,
      LayerDepth_cm == "110-140" ~ 300),
    dlayer = cumsum(Thickness),
    midpoint = zoo::rollmean(c(0,dlayer),2),
    TOS = paste0("TOS", TOS)) 

ggplot() + 
  geom_line(data = predicted, aes(x = Clock.Today, y=as.numeric(Chickpea.RootUptakesArbitrator.WaterSupply.MM), 
                                  group=SimulationName, colour=WaterTrt)) + 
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

predicted.long <- predicted %>% 
  select(SimulationName, TOS, Clock.Today, contains("Volumetric")) %>%
  pivot_longer(cols=contains("Volumetric"), 
             names_to=c(".value", "LayerNo"),
             names_sep="\\(") %>% 
  mutate(LayerNo=as.numeric(gsub(")", "", LayerNo, fixed=T))) %>%
  filter(LayerNo < 7) %>%
  group_by(SimulationName) %>%
  arrange(LayerNo)%>%
  merge(predicted %>% select(SimulationName, TOS, WaterTrt) %>%unique())


ggplot() + 
  geom_line(data = predicted.long,
            aes(x = Clock.Today, 
                y=`Soil.Water.Volumetric`, 
                group=SimulationName, colour=TOS)) + 
  geom_hline(data=phys, aes(yintercept=Chickpea_CLL, colour="CLL")) +
  geom_hline(data=phys, aes(yintercept=Soil.Physical.DUL, colour="DUL")) +
  geom_hline(data=phys, aes(yintercept=Soil.Physical.SAT, colour="SAT")) +
  geom_point(data=observed, aes(x=as.Date(SampleDate), y=as.numeric(Vol_mm.mm), colour=TOS)) +
  geom_point(data=ISW, aes(x=SampleDate, Vol_mm.mm, colour="ISW")) +
  geom_point(data=ISW.apsim, aes(x=SampleDate, y=Vol_mm.mm), colour="red") +
  #labs(x="", y = "SW (mm/mm)") +
  facet_wrap(~LayerNo, scales = "free_x") +
  theme_minimal()

ggplot() + 
  geom_line(data = predicted %>% mutate(
    SDR = as.numeric(Chickpea.RootUptakesArbitrator.WaterSupply.MM) / as.numeric(Chickpea.RootUptakesArbitrator.WaterDemand.MM),
    SDR_b = pmin(7.5, SDR)), 
    aes(x = Clock.Today, y=SDR_b, group=SimulationName, colour=WaterTrt)) + 
  geom_hline(yintercept=1, colour="blue") +
  #geom_point(data = df, aes(x=StartFlowering, colour="Flowering"), y=1, size=2) +
  #geom_point(data = df, aes(x=StartPodding), y=1, colour="brown", size=2) +
  #geom_point(data = df, aes(x=Maturity, colour="Maturity"), y=1, size=2) +
  labs(x="", y = "SDratio") +
  facet_wrap(~paste(Site, Year), scales = "free_x") +
  scale_y_continuous(limits=c(0,7.5)) +
  theme_minimal()

ggplot() + 
  geom_line(data = predicted %>% mutate(
    SDR = as.numeric(Chickpea.RootUptakesArbitrator.WaterSupply.MM) / as.numeric(Chickpea.RootUptakesArbitrator.WaterDemand.MM),
    SDR_b = pmin(7.5, SDR)), 
    aes(x = Clock.Today, y=SDR_b, group=SimulationName, colour=WaterTrt)) + 
  geom_hline(yintercept=1, colour="blue") +
  #geom_point(data = df, aes(x=StartFlowering, colour="Flowering"), y=1, size=2) +
  #geom_point(data = df, aes(x=StartPodding), y=1, colour="brown", size=2) +
  #geom_point(data = df, aes(x=Maturity, colour="Maturity"), y=1, size=2) +
  labs(x="", y = "SDratio") +
  facet_wrap(~paste(Site, Year), scales = "free_x") +
  scale_y_continuous(limits=c(0,7.5)) +
  theme_minimal()



# Environment peri reproductive
#df.e <- allApsim$DailyReport %>% 
#  separate(Experiment, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
#  mutate(Clock.Today = as.Date(Clock.Today)) %>%
#  select(SimulationName, id, Clock.Today, 
#         Chickpea.Phenology.ThermalTime, 
#         Weather.MinT, Weather.Radn)
