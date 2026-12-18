rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

DBDir <- "~/Dropbox/NAPA_Clone/"

library(tidyr)
library(dplyr)
library(purrr)
library(stringr)
library(readxl)
library(ggiraph)

load("allApsim.RData")

NaPA_SoilCharacterisation <- read_xlsx(paste0(DBDir, 'Database/NaPA_SoilCharacterisation.xlsx'))

NaPA_SoilWater<-read_xlsx(paste0(DBDir, 'Database/NaPA_SoilWater.xlsx'), guess_max = 50000) %>%
  mutate(WaterTrt = case_match(`Design::WaterTrt`, 
                                         c(NA, "#N/A") ~ "None",
                                         c("Dry", "Dryland", "Semi_Dry") ~ "Dryland",
                                         c("RainFed", "Rainfed") ~ "Rainfed",
                                         c("Fully_Irrigated","Irrigated") ~ "Irrigated"),
         Variety = case_match(`Design::Variety`,
                                        c("Genesis_90", "Genesis_90_W") ~ "Genesis_090",
                                        c("PBA_HatTrick_W") ~ "PBA_HatTrick",
                                        "PBA_Jumbo_2" ~ "PBA_Jumbo2",
                                        .default = `Design::Variety`),
         id = ifelse( is.na(`Design::AgronomyTrt`), 
                      tolower(paste(`Experiments::SiteKey`, paste0("TOS", `Design::TOS`), 
                                    Variety, WaterTrt, sep = "_")),
                      tolower(paste(`Experiments::SiteKey`, paste0("TOS", `Design::TOS`), 
                                    Variety, WaterTrt, `Design::AgronomyTrt`, sep = "_"))))

# Determine ISW
SoilWater<- NaPA_SoilWater %>%
  mutate(ExpNo = as.integer(ExpNo),
         TOS = paste0("TOS", `Design::TOS`)) %>%
  select(ExpNo, PlotNo, id, EventName, SampleDate, LayerNo, CoreNo, WetWt_g, DryWt_g)  %>%
  arrange(ExpNo, PlotNo, LayerNo) %>%
  merge(NaPA_SoilCharacterisation %>%
          select(ExpNo, LayerNo, BD_g.cc, Thickness_cm)) %>%
  mutate(sw =  BD_g.cc * (WetWt_g - DryWt_g)/DryWt_g,
         sw.mm = sw * Thickness_cm * 10,
         Date = as.Date(SampleDate)) %>%
  rename(layer = LayerNo) %>%
  select(-c(CoreNo, WetWt_g, DryWt_g, BD_g.cc))
  
  stderror <- function(x) sd(x)/sqrt(length(x))
  
# Calculate treatment mean
obs.m <- SoilWater %>% 
    filter(!is.na(Date)) %>%
    group_by(id, Date, layer) %>%
    summarise(sw.obs = mean(sw.mm, na.rm = T), 
              sw.obs.se = sd(sw.mm)/sqrt(n()), 
              n = n(), .groups="drop_last")
  
# Find the experiments from design (all plots)
design <- read_xlsx(paste0(DBDir, 'Database/NaPA_Design.xlsx'), guess_max = 5000)%>%
    mutate(SiteKey = `Experiments::SiteKey`) %>%
    separate(SiteKey, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove =F) %>%
    mutate(Agronomy = AgronomyTrt,
           TOS=paste0("TOS", TOS),
           WaterTrt = case_match(WaterTrt, 
                                 c(NA, "#N/A") ~ "None",
                                 c("Dry", "Dryland", "Semi_Dry") ~ "Dryland",
                                 c("RainFed", "Rainfed") ~ "Rainfed",
                                 c("Fully_Irrigated","Irrigated") ~ "Irrigated"),
           Variety = case_match(Variety,
                                c("Genesis_90", "Genesis_90_W") ~ "Genesis_090",
                                c("PBA_HatTrick_W") ~ "PBA_HatTrick",
                                "PBA_Jumbo_2" ~ "PBA_Jumbo2",
                                .default = Variety),
           id = tolower(paste(SiteKey, TOS, Variety, WaterTrt, sep = "_")),
           id = ifelse(is.na(Agronomy), id, paste0(id, "_", tolower(Agronomy)))) %>%
    select(-c(PlotType, PlotNo, PairPlotNo, BlockNo, NBlockNo, 
              CropBlockNo, MainPlotNo, SubPlotNo, SubSubPlotNo, 
              IrrigationBlockNo, PlotPosition, DuplicateNo, FieldColNo, FieldRowNo, ExpColNo, ExpRowNo, 
              WalkingOrderNo,BarcodeCalc) ) %>%
    unique()
  
predicted <- apsim.soil %>% 
  merge(apsim.soilStatic[,c("id", "layer","Thickness")], by=c("id", "layer")) %>%
  mutate(sw.pred= sw * Thickness)

# Match the nearest dates
df <- list(); i<- 1
for (x in split(obs.m, paste(obs.m$id, obs.m$Date ))) {
  x2 <- predicted[predicted$id == unique(x$id),]
  dd <- as.numeric(abs(x2$Date - unique(x$Date)))
  if (length(dd) > 0) {
    x3 <- x2[which(dd == min(dd)),]
    df[[i]] <- merge(x, x3)
    i <- i + 1
  }
}

df <- rbindlist(df) %>%
   separate(id, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove =F) 
  
g<-ggplot(df %>% filter(event == "Sowing"), aes(x=sw.obs, y=sw.pred, colour=SiteName)) +
  geom_abline(slope=1, colour="grey") +
  #geom_point() +
  geom_point_interactive(aes(tooltip = SiteName, data_id = SiteName), 
                             size = 2, hover_nearest = TRUE) +
  facet_wrap(~layer) + 
  theme_minimal()
#print(g)
girafe(ggobj = g)


