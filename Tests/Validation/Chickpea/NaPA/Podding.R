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

setwd("~/work/Projects/GRDC NaPA 2022/opt-chickpea/")
DBDir <- "../TeamsFolder-20261216/"

load("./allApsim.RData")

allApsim <- read_apsimx("./NaPA-all.db", simplify=FALSE)

predicted <- allApsim$DailyReport %>% 
  separate(Experiment, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  mutate(Clock.Today = as.Date(Clock.Today),
         SiteYear = paste(Site, Year, sep="-"),
         Chickpea.RootUptakesArbitrator.WaterSupply.MM = as.numeric(Chickpea.RootUptakesArbitrator.WaterSupply.MM),
         Chickpea.RootUptakesArbitrator.WaterDemand.MM = as.numeric(Chickpea.RootUptakesArbitrator.WaterDemand.MM)) #%>%
  #filter(TrialType == "Detailed", Year > 2021) 
         #!(Site == "Kalkee" & Year == 2024),
         #!(Site == "Gatton" & Year == 2024)) 

meta <- predicted %>%
  select(SimulationName, Year, State, Site) %>%
  unique()

# What's here:
ggplot(observedPhenology %>% merge(meta, by="SimulationName")) + 
  geom_histogram(aes(x=Chickpea.Phenology.StartPoddingDAS, fill=TOS)) + 
  facet_wrap(~Site) + theme_minimal() + labs(x="Observed Podding DAS")

# What's happening immediately before podding?
df <- observedPhenology %>%
  select(SimulationName, SiteKey, TOS, Chickpea.Phenology.StartPoddingDAS) %>%
  left_join(NaPA_Design %>% 
              filter(Crop == "Chickpea") %>%
              select(SiteKey, TrialType, Crop, TOS, TOSDate) %>% unique(), 
            by=c("SiteKey", "TOS")) %>%
  filter(TrialType == "Detailed", Crop == "Chickpea", is.finite(Chickpea.Phenology.StartPoddingDAS)) %>%
  mutate(Clock.Today = TOSDate + Chickpea.Phenology.StartPoddingDAS)

# preceding 45 days
df.45 <- df %>%
  reframe(SimulationName, Clock.Today = seq(Clock.Today - 45, Clock.Today),
          .by=SimulationName) %>%
  left_join( predicted %>%
     select(SimulationName,  Year, State, Site, TOS, Variety, WaterTrt,
            Clock.Today, Weather.MinT, Weather.MeanT, Weather.Radn,
            Chickpea.Leaf.Canopy.Fw, 
            Chickpea.Phenology.RunningMeanMinTemp, 
            Chickpea.RootUptakesArbitrator.WaterDemand.MM,
            Chickpea.RootUptakesArbitrator.WaterSupply.MM),
     by=c("SimulationName", "Clock.Today")) %>%
  mutate(SiteYear = paste(Site, Year)) %>%
  filter(complete.cases(.))

df.60 <- df %>%
  reframe(SimulationName, Clock.Today = seq(Clock.Today - 60, Clock.Today),
          .by=SimulationName) %>%
  left_join( predicted %>%
               select(SimulationName,  Year, State, Site, TOS, Variety, WaterTrt,
                      Clock.Today, Weather.MinT, Weather.MeanT, Weather.Radn,
                      Chickpea.Leaf.Canopy.Fw, 
                      Chickpea.Phenology.RunningMeanMinTemp, 
                      Chickpea.RootUptakesArbitrator.WaterDemand.MM,
                      Chickpea.RootUptakesArbitrator.WaterSupply.MM,
                      Chickpea.Root.Network.Depth),
             by=c("SimulationName", "Clock.Today")) %>%
  mutate(SiteYear = paste(Site, Year),
         SDR = Chickpea.RootUptakesArbitrator.WaterSupply.MM / Chickpea.RootUptakesArbitrator.WaterDemand.MM) %>%
  filter(complete.cases(.))


#ggplot(df %>% merge(predicted %>%
#                      select(SimulationName, Year, State, Site, TOS, Variety, WaterTrt, Chickpea.Phenology.RunningMeanMinTemp) %>%
#                      unique())) + 
#  geom_histogram(aes(x=Chickpea.Phenology.RunningMeanMinTemp, fill=TOS)) + 
#  facet_wrap(~Site)

df.pred <- allApsim$HarvestReport %>%
  left_join(NaPA_Design %>% select(id, TrialType, Year, SiteName, TOSDate) %>% unique(), by="id") %>%
  filter(!is.na(TOSDate)) %>%
  select(SimulationName, SiteName, Year, TOS, TOSDate, Variety, WaterTrt, Chickpea.Phenology.StartPoddingDAS) %>%
  mutate(StartPoddingDate = TOSDate + Chickpea.Phenology.StartPoddingDAS,
         Site = SiteName,
         SiteYear = paste(Site, Year))

df.obs <- observedPhenology %>%
  left_join(NaPA_Design %>% 
              filter(Crop == "Chickpea") %>%
              select(SiteKey, SiteName, Year, TrialType, Crop, TOS, TOSDate) %>% unique(), by=c("SiteKey", "TOS")) %>%
  select(SimulationName, SiteName, Year, TOS, TOSDate, Variety, WaterTrt, Chickpea.Phenology.StartPoddingDAS) %>%
  mutate(StartPoddingDate = TOSDate + Chickpea.Phenology.StartPoddingDAS,
         SiteYear = paste(SiteName, Year))  %>%
  filter(!is.na(StartPoddingDate)) 

#pdf("Podding.pdf",width=8, height=5)  
#Mint  
ggplot(df.45) + 
  geom_line(aes(x = Clock.Today, y=Weather.MinT, group=SimulationName), colour="grey") + 
  geom_segment(data=df.pred, aes(x=StartPoddingDate, colour = paste0("Pred/",TOS)), y = 0, yend = 3, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  geom_segment(data=df.obs, aes(x=StartPoddingDate, colour = paste0("Obs/",TOS)), y = 19, yend = 16, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  labs(x="", colour="", title="45 days pre podding") +
  facet_wrap(~SiteYear, scales = "free_x") +
  theme_minimal()

# Chickpea.Phenology.RunningMeanMinTemp
ggplot(df.45) + 
  geom_line(aes(x = Clock.Today, y=Chickpea.Phenology.RunningMeanMinTemp, group=SimulationName), colour="grey") + 
  geom_segment(data=df.pred, aes(x=StartPoddingDate, colour = paste0("Pred/",TOS)), y = 0, yend = 3, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  geom_segment(data=df.obs, aes(x=StartPoddingDate, colour = paste0("Obs/",TOS)), y = 19, yend = 16, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  labs(x="", colour="", y="14 day running mean mint, pre podding") +
  facet_wrap(~SiteYear, scales = "free_x") +
  theme_minimal()

#Radiation
ggplot(df.45) + 
  geom_line(aes(x = Clock.Today, y=Weather.Radn, group=SimulationName), colour="grey") + 
  geom_segment(data=df.pred, aes(x=StartPoddingDate, colour = paste0("Pred/",TOS)), y = 5, yend = 9, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  geom_segment(data=df.obs, aes(x=StartPoddingDate, colour = paste0("Obs/",TOS)), y = 30, yend = 27, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  labs(x="", colour="", y="Radiation") +
  facet_wrap(~SiteYear, scales = "free_x") +
  theme_minimal()

#Fw
ggplot(df.45) + 
  geom_line(aes(x = Clock.Today, y=Chickpea.Leaf.Canopy.Fw, group=SimulationName), colour="grey") + 
  geom_segment(data=df.pred, aes(x=StartPoddingDate, colour = paste0("Pred/",TOS)), y = 0.8, yend = 0.9, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  geom_segment(data=df.obs, aes(x=StartPoddingDate, colour = paste0("Obs/",TOS)), y = 1.2, yend = 1.1, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  labs(x="", colour="", y="Fw") +
  scale_y_continuous(limits=c(0.8, 1.2)) +
  facet_wrap(~SiteYear, scales = "free_x") +
  theme_minimal()

ggplot(df.60 %>% mutate(SDR = pmin(SDR, 10),
                        SDRR = zoo::rollmean(SDR, k = 3,fill = NA))) + 
  geom_line(aes(x = Clock.Today, y=SDRR, group=SimulationName,colour=paste0("Pred/",TOS))) + #colour="grey") + 
  geom_segment(data=df.pred, aes(x=StartPoddingDate, colour = paste0("Pred/",TOS)), y = 0, yend = 1, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  geom_segment(data=df.obs, aes(x=StartPoddingDate, colour = paste0("Obs/",TOS)), y = 10, yend = 9, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  geom_hline(yintercept=1, colour="blue") +
  labs(x="", colour="", y="S:D Ratio", titler="Podding date & SDR") +
  scale_y_continuous(limits=c(0.0, 10)) +
  facet_wrap(~SiteYear, scales = "free_x") +
  theme_minimal()

ggplot(df.60) + 
  geom_line(aes(x = Clock.Today, y=Chickpea.RootUptakesArbitrator.WaterSupply.MM, group=SimulationName,colour=paste0("Pred/",TOS))) + #colour="grey") + 
  geom_segment(data=df.pred, aes(x=StartPoddingDate, colour = paste0("Pred/",TOS)), y = 0, yend = 1, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  geom_segment(data=df.obs, aes(x=StartPoddingDate, colour = paste0("Obs/",TOS)), y = 10, yend = 9, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  labs(x="", colour="", y="Supply (mm)") +
  #scale_y_continuous() +
  facet_wrap(~SiteYear, scales = "free_x") +
  theme_minimal()

ggplot(df.60 ) + 
  geom_line(aes(x = Clock.Today, y=Chickpea.RootUptakesArbitrator.WaterDemand.MM, group=SimulationName,colour=paste0("Pred/",TOS))) + #colour="grey") + 
  geom_segment(data=df.pred, aes(x=StartPoddingDate, colour = paste0("Pred/",TOS)), y = 0, yend = 1, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  geom_segment(data=df.obs, aes(x=StartPoddingDate, colour = paste0("Obs/",TOS)), y = 5, yend = 4, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  labs(x="", colour="", y="Demand (mm)") +
  scale_y_continuous() +
  facet_wrap(~SiteYear, scales = "free_x") +
  theme_minimal()

#dev.off()
#
#ggplot(df%>% merge(predicted %>%
#                     select(SimulationName, Year, State, Site, TOS, Variety, WaterTrt, Chickpea.Phenology.RunningMeanMinTemp) %>%
#                     unique())) + 
#  geom_line(data=df.45, aes(x = Clock.Today, y=Weather.Radn, group=SimulationName), colour="grey") + 
#  geom_vline(aes(xintercept=Clock.Today, colour=TOS)) +
#  labs(x="") +
#  facet_wrap(~Site + Year, scales = "free_x") +
#  theme_minimal()

ggplot(df%>% merge(predicted %>%
                     select(SimulationName, Year, State, Site, TOS, Variety, WaterTrt, Chickpea.Phenology.RunningMeanMinTemp) %>%
                     unique())) + 
  geom_line(data=df.45, aes(x = Clock.Today, y=Chickpea.Phenology.RunningMeanMinTemp, group=SimulationName, colour=TOS)) + 
  geom_vline(aes(xintercept=Clock.Today, colour=TOS)) +
  labs(x="", y = "15 day running mean temperature") +
  facet_wrap(~Site + Year, scales = "free_x") +
  theme_minimal()

ggplot(df%>% merge(predicted %>%
                     select(SimulationName, Year, State, Site, TOS, Variety, WaterTrt, Chickpea.Phenology.RunningMeanMinTemp) %>%
                     unique())) + 
  geom_line(data=df.60, aes(x = Clock.Today, y=Chickpea.Leaf.Canopy.Fw, group=SimulationName, colour=TOS)) + 
  geom_vline(aes(xintercept=Clock.Today, colour=TOS)) +
  labs(x="") +
  facet_wrap(~Site + Year, scales = "free_x") +
  theme_minimal()

# Water status preceding
df <- observedPhenology %>%
  select(SimulationName, SiteKey, TOS,
         Chickpea.Phenology.EmergenceDAS,
         Chickpea.Phenology.StartFloweringDAS,
         Chickpea.Phenology.StartPoddingDAS,
         Chickpea.Phenology.MaturityDAS) %>%
  left_join(NaPA_Design %>% select(SiteKey, TOS, SiteName, Year, TOSDate) %>% unique(), by=c("SiteKey", "TOS")) %>%
  rename(Site = SiteName) %>%
  mutate(Year = as.numeric(Year)) %>%
  filter((Site == "Bolgart" & Year == 2024) | 
         (Site == "Dooen" & Year == 2023) |
         (Site == "Gatton" & Year == 2022) |
         (Site == "Gatton" & Year == 2023) |
         (Site == "Kalkee" & Year == 2022) |
         (Site == "Northam" & Year == 2023) |
         (Site == "WaggaWagga" & Year == 2022)) %>%
  mutate(StartFlowering = TOSDate + Chickpea.Phenology.StartFloweringDAS,
         StartPodding = TOSDate + Chickpea.Phenology.StartPoddingDAS,
         Maturity = TOSDate + Chickpea.Phenology.MaturityDAS)

df.pred <- predicted %>%
        select(SimulationName, Year, State, Site, TOS, Variety, WaterTrt, 
               Clock.Today, Chickpea.Leaf.Canopy.Fw) %>%
        filter(SimulationName %in% df$SimulationName)
  
ggplot() + 
  geom_line(data = predicted, aes(x = Clock.Today, y=Chickpea.RootUptakesArbitrator.WaterDemand.MM, group=SimulationName, colour=TOS)) + 
  #geom_vline(aes(xintercept=StartPodding, colour="red")) +
  labs(x="", y = "SW Demand (mm)") +
  facet_wrap(~paste(Site , Year), scales = "free_x") +
  theme_minimal()

ggplot() + 
  geom_line(data = predicted, aes(x = Clock.Today, y=as.numeric(Chickpea.RootUptakesArbitrator.WaterSupply.MM), group=SimulationName, colour=TOS)) + 
  #geom_vline(aes(xintercept=StartPodding, colour="red")) +
  labs(x="", y = "SW Supply (mm)") +
  facet_wrap(~paste(Site , Year), scales = "free_x") +
  theme_minimal()

ggplot() + 
  geom_line(data = predicted , aes(x = Clock.Today, 
                                   y=as.numeric(Chickpea.RootUptakesArbitrator.WaterSupply.MM), group=SimulationName, colour=TOS)) + 
  #geom_vline(aes(xintercept=StartPodding, colour="red")) +
  labs(x="", y = "SW Supply (mm)") +
  facet_wrap(~paste(Site , Year), scales = "free_x") +
  theme_minimal()


ggplot() + 
  geom_line(data = predicted %>% mutate(
    SDR = Chickpea.RootUptakesArbitrator.WaterSupply.MM /
             Chickpea.RootUptakesArbitrator.WaterDemand.MM,
    SDR_b = pmin(7.5, SDR)),
    #wetSurface = `Manager.Script.surfaceSWFrac` > 0.98), 
    aes(x = Clock.Today, y=SDR_b, group=SimulationName)) + #,colour=wetSurface)) + 
  geom_hline(yintercept=1, colour="blue") +
  geom_point(data = df, aes(x=StartFlowering), y=1, colour="yellow", size=2) +
  #geom_point(data = df, aes(x=StartPodding), y=1, colour="brown", size=2) +
  geom_point(data = df, aes(x=Maturity), y=1, colour="green", size=2) +
  labs(x="", y = "SDratio") +
  facet_wrap(~Site + Year, scales = "free_x") +
  scale_y_continuous(limits=c(0,7.5)) +
  theme_minimal()

stop()

# Scrap code
x <- predicted %>% 
  mutate(wetSurface = `Manager.Script.surfaceSWFrac` > 0.98,
         SDR = as.numeric(Chickpea.RootUptakesArbitrator.WaterSupply.MM) / as.numeric(Chickpea.RootUptakesArbitrator.WaterDemand.MM),
         SiteYear = paste(Site, Year)) %>%
  select(id, SiteYear, Clock.Today, Chickpea.Phenology.CurrentPhaseName, wetSurface,  SDR) 


x%>% group_by(SiteYear) %>% 
       filter(Chickpea.Phenology.CurrentPhaseName %in% c("FirstFlowersDeveloping", "FirstPodsDeveloping")) %>%
       summarise(wetfrac = sum(wetSurface) / length(wetSurface))

# When is the surface wet?
ggplot(x) + 
  geom_line(aes(x=Clock.Today, y= supply,
                group=id, colour= wetSurface)) +
  labs(x="", y = "Supply") +
  facet_wrap(~paste(Site, Year), scales = "free_x") +
  theme_minimal()

# Chart of optimised podding parameters
df.ttTot = data.frame(name = c("CBA_Captain","PBA_Drummond",  "PBA_HatTrick", "PBA_Striker"),
                      tt = c(171, 139,152, 165))
# delaywhenWet - 0= no delay, 1 = full effect.

df <- bind_rows(
   cbind(name="CBA_Captain", 
            data.frame(x=c(0, 0.9878, 1.3178, 2),
                       y=c(0.0359, 0.0359, 1.0, 1.0))),
      cbind(name="PBA_Drummond",  
            data.frame(x=c(0, ... ,2),
                 y=c(..., 1.0, 1.0))),
      cbind(name="PBA_HatTrick",  
            data.frame(x=c(0, ... , 2),
                 y=c(..., 1.0, 1.0))),
      cbind(name="PBA_Striker",  
            data.frame(x=c(0, ..., 2),
                 y=c(..., 1.0, 1.0))))

ggplot(df) +
  geom_line(aes(x,y, colour=name)) +
  labs(y="0-1", x="swSurface", colour="") +
  scale_y_continuous(limits=c(0,1)) +
  theme_minimal()
