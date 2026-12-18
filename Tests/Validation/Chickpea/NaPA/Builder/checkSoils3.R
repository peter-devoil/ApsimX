rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

# Apsoil vs observed bucket sizes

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

ld2dl <- function(x) {
  return(as.numeric(map(strsplit(x, "-", fixed=T), 2)))
}
unique(NaPA_SoilCharacterisation$LayerDepth_cm[NaPA_SoilCharacterisation$`Experiments::SiteKey`=="2019_NSW_Greenethorpe_Mixed_Detailed"])
NaPA_SoilCharacterisation <- NaPA_SoilCharacterisation %>% 
  group_by(`Experiments::SiteKey`) %>%
  arrange(LayerNo) %>%
  mutate(dLayer.mm = ld2dl(LayerDepth_cm) * 10)

#sampleId <- first(apsim.soilStatic$id[apsim.soilStatic$SiteKey == sampleKey])
#sampleId <- sample(unique(apsim.soilStatic$id), 1)
#sampleKey <- unique(apsim.soilStatic$SiteKey[apsim.soilStatic$id == sampleId])

pdf("checkSoils3.pdf", width=6, height = 5)
for (sampleKey in unique(apsim.soilStatic$SiteKey)) {
  obs <- NaPA_SoilCharacterisation %>% filter(`Experiments::SiteKey` == sampleKey)
  if (nrow(obs) == 0) {
    cat("Missing \"", sampleKey, "\"\n")
  } else {
    df <- rbind(data.frame(what="AD", 
                setNames(
                   apsim.soilStatic %>% 
                     filter(SiteKey == sampleKey) %>% 
                     select(depth, AirDry), c("depth", "value"))),
           data.frame(what="AD",
                setNames(map_df(obs %>% ungroup() %>% 
                          select(dLayer.mm, AirDry_mm.mm), rev), 
                       c("depth", "value"))),
           data.frame(what="LL15", 
                setNames(
                         apsim.soilStatic %>% 
                           filter(SiteKey == sampleKey) %>% 
                           select(depth, LL15), c("depth", "value"))),
           data.frame(what="LL15",
                setNames(map_df(obs %>% ungroup() %>% 
                           select(dLayer.mm, LL15_mm.mm), rev), 
                         c("depth", "value"))),
           data.frame(what="DUL", 
                      setNames(
                        apsim.soilStatic %>% 
                          filter(SiteKey == sampleKey) %>% 
                          select(depth, DUL), c("depth", "value"))),
           data.frame(what="DUL",
                      setNames(map_df(obs %>% ungroup() %>% 
                                        select(dLayer.mm, DUL_mm.mm), rev), 
                               c("depth", "value"))),
           data.frame(what="SAT", 
                      setNames(
                        apsim.soilStatic %>% 
                          filter(SiteKey == sampleKey) %>% 
                          select(depth, SAT), c("depth", "value"))),
           data.frame(what="SAT",
                      setNames(map_df(obs %>% ungroup() %>% 
                                        select(dLayer.mm, Sat_mm.mm), rev), 
                               c("depth", "value"))))
  df <- df %>%
    mutate(depth= -1 * depth) %>%
    filter(complete.cases(.))

  #ggplot(df) +
  #  geom_polygon(aes(x=depth, y=value, fill=what, colour=what)) +
  #  coord_flip() + labs(title=sampleKey) +
  #  theme_minimal()


  df.obs <- NaPA_SoilWater  %>%
    filter(`Experiments::SiteKey` == sampleKey) %>%
    merge(obs %>% ungroup() %>% select(LayerNo, Thickness_cm, BD_g.cc)) %>%
    group_by(PlotNo, SampleDate) %>% arrange(LayerNo) %>%
    mutate(sw =  BD_g.cc * (WetWt_g - DryWt_g)/DryWt_g,
           dLayer.mm = -1 * ld2dl(LayerDepth_cm) * 10) %>%
    filter(!is.na(sw))
   

  g <- ggplot(df) +
    geom_point(data=df.obs, aes(x=dLayer.mm, y=sw), colour="darkgrey") +
    geom_polygon(aes(x=depth, y=value, fill=what, colour=what), alpha=0.5) +
    coord_flip() + labs(title=sampleKey, x="Depth", y="sw (mm/mm)", fill= "", colour="") +
    theme_minimal()
  print(g)
  }
}
dev.off()

#ggplot(df %>% filter(event == "Sowing"), aes(x=sw.obs, y=sw.pred, colour=SiteName)) +
#  geom_abline(slope=1, colour="grey") +
#  #geom_point() +
#  geom_point_interactive(aes(tooltip = SiteName, data_id = SiteName), 
#                             size = 2, hover_nearest = TRUE) +
#  facet_wrap(~layer) + 
#  theme_minimal()
#print(g)
#girafe(ggobj = g)


