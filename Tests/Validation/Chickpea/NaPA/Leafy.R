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

setwd("~/work/Projects/GRDC NaPA 2022/opt-chickpea/")

#DBDir <- "../Dropbox-20260709/"
DBDir <- "../TeamsFolder-20261123/"

load("./allApsim.RData")
observedPartitioning <- observedPartitioning %>%
  mutate(Clock.Today = as.Date(Clock.Today))

allApsim <- read_apsimx("./NaPA.db", simplify=FALSE)

predicted <- allApsim$DailyReport %>% 
  separate(Experiment, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  mutate(Clock.Today = as.Date(Clock.Today)) #>%
  #filter(TrialType == "Detailed", Year > 2021, 
  #      !(Site == "Kalkee" & Year == 2024),
  #      !(Site == "Gatton" & Year == 2024)) 



# Node & branch numbers
meta <- predicted %>%
  select(SimulationName, Year, State, Site) %>%
  unique()
g <- ggplot(predicted, #%>% filter(Site == "Gatton"), 
            aes(x=Clock.Today)) +
  geom_line(aes(y=Chickpea.Leaf.NodeNumber, group=SimulationID, colour=TOS)) + #, colour=SimulationName)) +
  geom_point(data=observedPartitioning%>% merge(meta, by="SimulationName"), # %>% filter(Site == "Gatton"), 
             aes(y=Chickpea.Leaf.NodeNumber, colour=TOS)) + #, colour=SimulationName))  + 
  theme(legend.position = "none") + #labs(title="Gatton") 
  facet_wrap(~paste(Site, Year), scales = "free_x") +
  theme_minimal()
g
#ggplotly(g, tooltip=c("Variety", "TOS"))
df <- observedPhenology %>%
  filter(grepl("WaggaWagga", SimulationName)) %>%
  select(SimulationName, id, TOS,
         Chickpea.Phenology.EmergenceDAS,
         Chickpea.Phenology.StartBuddingDAS,
         Chickpea.Phenology.StartFloweringDAS,
         Chickpea.Phenology.StartPoddingDAS,
         Chickpea.Phenology.MaturityDAS) %>%
  left_join(NaPA_Design %>% select(id, SiteName, TrialType, Crop, TOSDate) %>% unique(), by="id") %>%
  mutate(StartBuddingDate = TOSDate + Chickpea.Phenology.StartBuddingDAS,
         StartFloweringDate = TOSDate + Chickpea.Phenology.StartFloweringDAS,
         StartPoddingDate = TOSDate + Chickpea.Phenology.StartPoddingDAS,
         MaturityDate = TOSDate + Chickpea.Phenology.MaturityDAS)

g <- ggplot(predicted %>% filter(Site == "WaggaWagga"), 
            aes(x=Clock.Today)) +
  geom_line(aes(y=Chickpea.Leaf.NodeNumber, group=SimulationID, colour=TOS)) + #, colour=SimulationName)) +
  geom_point(data=observedPartitioning %>% filter(grepl("WaggaWagga", SimulationName)) %>% merge(meta, by="SimulationName"), 
             aes(y=Chickpea.Leaf.NodeNumber, colour=TOS)) + #, colour=SimulationName))  + 
  geom_segment(data=df, aes(x=StartPoddingDate, colour = TOS), y = 0, yend = 3, 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  theme(legend.position = "none") + #labs(title="Gatton") 
  facet_wrap(~Site + Year, scales = "free_x") +
  theme_minimal()
g

g <- ggplot(predicted, #%>% filter(Site == "Gatton"), 
            aes(x=Clock.Today)) +
  geom_line(aes(y=Chickpea.Leaf.BranchNumber, group=SimulationID, colour=TOS)) + #, colour=Variety)) +
  geom_point(data=observedPartitioning%>% merge(meta, by="SimulationName"), # %>% filter(Site == "Gatton"), 
             aes(y=Chickpea.Leaf.BranchNumber, colour=TOS)) + #, colour=Variety))  + 
  theme(legend.position = "none") + #labs(title="Gatton") 
  facet_wrap(~Site + Year, scales = "free_x") + theme_minimal()
g
#ggplotly(g, tooltip=c("Variety", "TOS"))

# LAI
meta <- predicted %>%
  select(SimulationName, Year, State, Site, TOS, Variety, WaterTrt) %>%
  unique()

g <- ggplot(predicted, #%>% filter(Site %in% c("Gatton", "Kalkee"), Clock.Today < as.Date("2024-01-01")), 
            aes(x=Clock.Today)) +
  geom_line(aes(y=Chickpea.Leaf.Canopy.LAI, group=SimulationID, colour=TOS)) +
  geom_point(data=observedHarvests%>% merge(meta, by="SimulationName"), # %>% filter(Site %in% c("Gatton", "Kalkee")), 
             aes(y=Chickpea.Leaf.Canopy.LAI, colour=TOS))  + 
  theme(legend.position = "none") + #labs(title="Gatton") 
  facet_wrap(~paste(Site , Year), scales = "free_x") +
  theme_minimal()
g
#ggplotly(g, tooltip=c("Variety", "TOS"))


df <- merge(predicted %>% select(Site, Year, SimulationName, Clock.Today,Chickpea.Leaf.Canopy.LAI),
      observedHarvests %>% select(SimulationName, Clock.Today,Chickpea.Leaf.Canopy.LAI),
      by=c("SimulationName", "Clock.Today"), suffixes = c(".pred", ".obs")) %>%
  filter(complete.cases(.)) 
r2 <- rsq(df, Chickpea.Leaf.Canopy.LAI.obs, 
               Chickpea.Leaf.Canopy.LAI.pred)$.estimate
ggplot(df, aes(x=Chickpea.Leaf.Canopy.LAI.obs, y=Chickpea.Leaf.Canopy.LAI.pred, colour=Site)) +
  geom_abline(slope=1) +
  geom_point() +
    annotate("text", 
             x =0.5, y = 3.5, 
             label = paste("r²=", round(r2,3)),
             size = 3) +
  theme_minimal()

g <- ggplot(predicted, #%>% filter(Site %in% c("Gatton", "Kalkee"), Clock.Today < as.Date("2024-01-01")), 
            aes(x=Chickpea.Leaf.NodeNumber, y=Chickpea.Leaf.Canopy.LAI)) +
  geom_line(aes(group=SimulationID, colour=TOS)) +
  
  theme(legend.position = "none") + #labs(title="Gatton") 
  facet_wrap(~paste(Site , Year)) +
  theme_minimal()
g


g <- ggplot(predicted %>% filter(Site == "Gatton"), 
            aes(x=as.Date(Clock.Today), y = Chickpea.Leaf.NodeNumber)) +
  geom_line(aes(group=SimulationName, colour=WaterTrt))  +
  geom_point(data= observedPartitioning, 
             aes(group=SimulationName, colour=WaterTrt))  
print(g)

ggplotly(g, tooltip=c("Site", "WaterTrt"))

if (FALSE) {
  # Branching
  df <- data.frame(x=c(0, 10, 37, 50), 
                   y=c(0, 4, 6, 25),
                   dy=c(0, (4-0)/10, (6-4)/27, (25-6)/13))
  ggplot(observedPartitioning %>% filter(!is.na(Chickpea.Leaf.NodeNumber), !is.na(Chickpea.Leaf.BranchNumber))) + 
    geom_point(aes(x=Chickpea.Leaf.NodeNumber, y= Chickpea.Leaf.BranchNumber, colour=Site)) +
    geom_line(data=df, aes(x,y), colour="red") + theme_minimal()
  
  
  observedPartitioning%>% 
   select(SimulationName, contains("Chickpea.Leaf")) %>%
   merge(meta, by="SimulationName") %>% 
   filter(Site == "WaggaWagga") %>%
   ggplot(aes(x=Chickpea.Leaf.NodeNumber, y = Chickpea.Leaf.BranchNumber)) +
   geom_point() + geom_smooth(method="lm") + 
   stat_poly_eq(formula = y ~ x,
               aes(label = paste(after_stat(eq.label), 
                                 after_stat(rr.label), 
                                 sep = "~~~")),
               parse = TRUE) + theme_minimal()
}

# Area per mainstem node
library(quantreg)
z<-observedHarvests%>% 
  select(SimulationName, Clock.Today, Chickpea.Leaf.Canopy.LAI) %>%
  merge(predicted %>% select(SimulationName, Variety, Year, Site) %>% unique()) %>%
  merge(observedPartitioning %>%  #  filter(Site == "Gatton"), 
          ungroup() %>%
          select(SimulationName, Clock.Today, Chickpea.Leaf.NodeNumber),
        all = T) %>%
  filter (!is.na(Clock.Today)) %>%
  group_by(SimulationName)  %>%
  filter(Chickpea.Leaf.Canopy.LAI < 6)
 
ggplot(z,# %>% filter(Site %in% c("xGatton", "Bolgart")), 
       aes(y=Chickpea.Leaf.Canopy.LAI, x=Chickpea.Leaf.NodeNumber)) + 
  geom_point(aes(colour=Variety)) + 
  #geom_line(aes(group=SimulationName, colour=paste(Site, Year))) +
  #geom_line(data=data.frame(x=c(5, 37.5), y=c(0, 5)), aes(x,y)) +
  #geom_line(data=data.frame(x=c(25, 37.5), y=c(1, 5)), aes(x,y)) +
  
  #geom_line(data=data.frame(x=c(0, 10, 40), y=c(0.0, 0.25, 5.25)), aes(x,y)) +
  geom_line(data=data.frame(x=c(0, 8, 15, 35), y=c(0.0, 0.2, 1.362, 6.042)), aes(x,y)) +
  geom_quantile(aes(colour = Variety), quantiles=0.9, method = "rqss", lambda = 5) +
  theme_minimal()

#data.frame(x=c(0,   8,     15,    30), 
#           y=c(0.0, 0.025, 0.166, 0.4))


#data.frame(x=c(0, 10, 40), y=c(0.25, 0.25, 5.25))
           
#m = 5/(37.5-5)
#0.1538

# Water only
df <- bind_rows(
  data.frame(Variety = c("Captain","Captain"), 
             x = c(0.9695846277645588, 1.0), 
             y=c( 0.29444889206958574, 0.7975851506496736)),
  data.frame(Variety = c("Drummond","Drummond"), 
             x = c(0.13972544717598395, 1.0), 
             y=c(0.23253563681528933, 0.6220997422360348)),
  data.frame(Variety = c("HatTrick","HatTrick"), 
             x = c(0.6414674101146363, 1.0), 
             y=c( 0.10468638366835183, 0.5040916463994174)),
  data.frame(Variety = c("Striker","Striker"), 
             x = c(0.8749737753548732, 1.0), 
             y=c( 0.48630324701233585, 0.914269756412875)))
ggplot(df) + geom_line(aes(x, y, colour=Variety)) + coord_equal() + labs(x="Fw")

# Water + Temp, all sites
df <- bind_rows(
  data.frame(Variety = c("Captain","Captain"), 
             xw= c(0.25, 0.9695240044937024), 
             yw=c( 0.25, 0.3673528306907315),
             xt = c(0.5, 0.502080601615594),
             yt = c(0.5, 0.655014034178595)),
  data.frame(Variety = c("Drummond","Drummond"), 
             xw = c(0.25,0.9357535321754248 ), 
             yw = c(0.25,0.847445216556302 ),
             xt = c(0.5,0.9993091964892666 ), 
             yt = c(0.5,0.6357848837008059)),
  data.frame(Variety = c("HatTrick","HatTrick"), 
             xw = c(0.25,0.27081517704472896 ), 
             yw = c(0.25,0.473805927803834 ),
             xt = c(0.5,0.8942173987266622 ), 
             yt = c(0.5,0.5023038764336732)),
  data.frame(Variety = c("Striker","Striker"), 
             xw = c(0.25,0.9846522353472937 ), 
             yw = c(0.25,0.28635991871117217 ),
             xt = c(0.5,0.9000688108350977 ), 
             yt = c(0.5,0.7547683718266225)))

ggplot(df) + geom_line(aes(xw, yw, colour=Variety)) + coord_equal() + labs(x="Fw")
ggplot(df) + geom_line(aes(xt, yt, colour=Variety)) + coord_equal() + labs(x="Ft")


predicted %>%
  group_by(Site, Year) %>%
    filter(SimulationName == SimulationName[1]) %>%
    summarise(meant = mean(Weather.MeanT),
              water = sum(Weather.Rain) + sum(Irrigation.IrrigationApplied)) %>%
  arrange(water)
  
