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
#library(officer)

#DBDir <- "../Dropbox-20260709/"
DBDir <- "../TeamsFolder-20260909/"

load("../NaPA-R/allApsim.RData")
observedPartitioning <- observedPartitioning %>%
  mutate(Clock.Today = as.Date(Clock.Today))

allApsim <- read_apsimx("./NaPA.db", value="all", simplify=FALSE)

predicted <- allApsim$HarvestReport %>% 
  separate(Experiment, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  mutate(Clock.Today = as.Date(Clock.Today)) %>%
  #filter(TrialType == "Detailed", Year > 2021, 
  #       !(Site == "Kalkee" & Year == 2024),
  #       !(Site == "Gatton" & Year == 2024))%>%
  select(id, Year, Site, Variety, Chickpea.Phenology.EmergenceDAS,
         Chickpea.Phenology.StartBuddingDAS,
         Chickpea.Phenology.StartFloweringDAS,
         Chickpea.Phenology.StartPoddingDAS,
         Chickpea.Phenology.MaturityDAS)
observed <- observedPhenology %>%
  select(id, Chickpea.Phenology.EmergenceDAS,
         Chickpea.Phenology.StartBuddingDAS,
         Chickpea.Phenology.StartFloweringDAS,
         Chickpea.Phenology.StartPoddingDAS,
         Chickpea.Phenology.MaturityDAS)
df <- merge(predicted, observed, by="id", suffixes = c(".pred", ".obs"))

#r2 <- function (x, y) {
#  mask <- !(is.na(x) | is.na(y))
#  x <- x[mask]; y <- y[mask]
#  1 - sum((x - y) * (x - y)) / sum((y - mean(x)) * (y - mean(x)))
#}

r2 <- rsq_trad(df, Chickpea.Phenology.EmergenceDAS.obs, 
               Chickpea.Phenology.EmergenceDAS.pred)$.estimate
g1 <- ggplot(df, aes(x = Chickpea.Phenology.EmergenceDAS.obs, 
                     y = Chickpea.Phenology.EmergenceDAS.pred,
                     colour=Site)) + 
  geom_abline(slope = 1, colour="grey") +
  geom_point() +
  coord_equal() + theme_minimal()  + 
  annotate("text", 
           x = 10, y = 25, 
           label = paste("r²=", round(r2,3)),
           size = 3) +
  labs(x="Observed Emergence DAS", y="Predicted") 

g2 <- ggplot(df, aes(x = Chickpea.Phenology.EmergenceDAS.obs, 
                     y = Chickpea.Phenology.EmergenceDAS.pred, 
                     colour = Variety)) + 
  geom_abline(slope = 1, colour="grey") +
  geom_point() + coord_equal() + theme_minimal()  +
  labs(x="Observed Emergence DAS", y="Predicted")
gEme <- gridExtra::grid.arrange(g1, g2, nrow=1)


r2 <- rsq_trad(df, Chickpea.Phenology.StartBuddingDAS.obs, 
               Chickpea.Phenology.StartBuddingDAS.pred)$.estimate
g1 <- ggplot(df) + 
  geom_abline(slope = 1, colour="grey") +
  geom_point(aes(x = Chickpea.Phenology.StartBuddingDAS.obs, 
                 y = Chickpea.Phenology.StartBuddingDAS.pred,
                 colour=Site)) +
  annotate("text", 
           x = 60, y = 100, 
           label = paste("r²=", round(r2,3)),
           size = 3) +
  coord_equal() + theme_minimal()  +
  labs(x="Observed Budding DAS", y="Predicted")

g2 <- ggplot(df) + 
  geom_abline(slope = 1, colour="grey") +
  geom_point(aes(x = Chickpea.Phenology.StartBuddingDAS.obs, 
                 y = Chickpea.Phenology.StartBuddingDAS.pred,
                 colour=Variety)) +
  coord_equal() + theme_minimal()  +
  labs(x="Observed Budding DAS", y="Predicted")
gBud <- gridExtra::grid.arrange(g1, g2, nrow=1)

r2 <- rsq_trad(df, Chickpea.Phenology.StartFloweringDAS.obs, 
               Chickpea.Phenology.StartFloweringDAS.pred)$.estimate
g1 <- ggplot(df) + 
  geom_abline(slope = 1, colour="grey") +
  geom_point(aes(x = Chickpea.Phenology.StartFloweringDAS.obs, 
                 y = Chickpea.Phenology.StartFloweringDAS.pred,
                 colour=Site)) +
  annotate("text", 
           x = 75, y = 130, 
           label = paste("r²=", round(r2,3)),
           size = 3) +
  coord_equal() + theme_minimal()  +
  labs(x="Observed Flowering DAS", y="Predicted")

g2 <- ggplot(df) + 
  geom_abline(slope = 1, colour="grey") +
  geom_point(aes(x = Chickpea.Phenology.StartFloweringDAS.obs, 
                 y = Chickpea.Phenology.StartFloweringDAS.pred,
                 colour=Variety)) +
  coord_equal() + theme_minimal()  +
  labs(x="Observed Flowering DAS", y="Predicted")
gFlw <- gridExtra::grid.arrange(g1, g2, nrow=1)

r2 <- rsq_trad(df, Chickpea.Phenology.StartPoddingDAS.obs, 
               Chickpea.Phenology.StartPoddingDAS.pred)$.estimate
g1 <- ggplot(df) + 
  geom_abline(slope = 1, colour="grey") +
  geom_point(aes(x = Chickpea.Phenology.StartPoddingDAS.obs, 
                 y = Chickpea.Phenology.StartPoddingDAS.pred,
                 colour=Site)) +
  annotate("text", 
           x = 90, y = 150, 
           label = paste("r²=", round(r2,3)),
           size = 3) +
  coord_equal() + theme_minimal()  +
  labs(x="Observed Podding DAS", y="Predicted")
g2 <- ggplot(df) + 
  geom_abline(slope = 1, colour="grey") +
  geom_point(aes(x = Chickpea.Phenology.StartPoddingDAS.obs, 
                 y = Chickpea.Phenology.StartPoddingDAS.pred,
                 colour=Variety)) +
  coord_equal() + theme_minimal()  +
  labs(x="Observed Podding DAS", y="Predicted")
gPod <-gridExtra::grid.arrange(g1, g2, nrow=1)


r2 <- rsq_trad(df, Chickpea.Phenology.MaturityDAS.obs, 
               Chickpea.Phenology.MaturityDAS.pred)$.estimate
g1 <- ggplot(df) + 
  geom_abline(slope = 1, colour="grey") +
  geom_point(aes(x = Chickpea.Phenology.MaturityDAS.obs, 
                 y = Chickpea.Phenology.MaturityDAS.pred,
                 colour=Site)) +
  annotate("text", 
           x = 115, y = 190, 
           label = paste("r²=", round(r2,3)),
           size = 3) +
  coord_equal() + theme_minimal()  +
  labs(x="Observed Maturity DAS", y="Predicted")

g2 <- ggplot(df) + 
  geom_abline(slope = 1, colour="grey") +
  geom_point(aes(x = Chickpea.Phenology.MaturityDAS.obs, 
                 y = Chickpea.Phenology.MaturityDAS.pred,
                 colour=Variety)) +
  coord_equal() + theme_minimal()  +
  labs(x="Observed Maturity DAS", y="Predicted")
gMat <- gridExtra::grid.arrange(g1, g2, nrow=1)

# Environment peri reproductive
df.e <- allApsim$DailyReport %>% 
  separate(Experiment, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  mutate(Clock.Today = as.Date(Clock.Today)) %>%
  select(SimulationName, id, Clock.Today, 
         Chickpea.Phenology.ThermalTime, 
         Weather.MinT, Weather.Radn)

df2 <- df.e %>%
  reframe(SimulationName, Clock.Today = seq(TOSDate, Clock.Today),
          EmergenceDAS = Chickpea.Phenology.EmergenceDAS, 
          .by=c(SimulationName)) %>%
  left_join( predicted, by=c("SimulationName", "Clock.Today")) %>%
  filter(complete.cases(.))


if (false) {
pdf("Phenology_raw.pdf", width = 8, height = 4)
print(gEme)
print(gBud)
print(gFlw)
print(gPod)
print(gMat)
dev.off()
#ppt <- read_pptx()
#ppt  <- add_slide(ppt, layout = "Blank", master = "Office Theme")
#ppt <- ph_with(ppt, value = gEme, location = ph_location_fullsize())
#print(ppt, target = "Phenology_raw.pptx") 
}
