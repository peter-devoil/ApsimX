setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

# observed bucket sizes

DBDir <- "~/Dropbox/NAPA_Clone/"

library(tidyr)
library(dplyr)
library(purrr)
library(stringr)
library(readxl)
library(ggplot2)

load("allApsim.RData")

# Find the experiments from design (all plots)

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
         TOS = paste0("TOS", `Design::TOS`),
         id = #ifelse( #is.na(`Design::AgronomyTrt`), 
                      tolower(paste(`Experiments::SiteKey`, paste0("TOS", `Design::TOS`), 
                                    Variety, WaterTrt, sep = "_"))) %>%
                      #tolower(paste(`Experiments::SiteKey`, paste0("TOS", `Design::TOS`), 
                      #              Variety, WaterTrt, `Design::AgronomyTrt`, sep = "_")))) 
  merge(NaPA_Design %>% select(`Experiments::SiteKey`, TOS, TOSDate) %>% unique(), 
        by=c("Experiments::SiteKey","TOS")) 
  

ld2dl <- function(x) {
  return(as.numeric(map(strsplit(x, "-", fixed=T), 2)))
}


NaPA_SoilCharacterisation <- NaPA_SoilCharacterisation %>% 
  group_by(`Experiments::SiteKey`) %>%
  arrange(LayerNo) %>%
  mutate(dLayer.mm = ld2dl(LayerDepth_cm) * 10)

#pdf("checkSoils4.pdf", width=6, height = 5)
for (sampleKey in unique(NaPA_SoilCharacterisation$`Experiments::SiteKey`)) {
  obs <- NaPA_SoilCharacterisation %>% filter(`Experiments::SiteKey` == sampleKey)
  if (nrow(obs) == 0) {
    cat("Missing \"", sampleKey, "\"\n")
  } else {
    df <- rbind(
           data.frame(what="AD",
                setNames(obs %>% ungroup() %>% 
                          select(dLayer.mm, AirDry_mm.mm), 
                       c("depth", "value"))),
           data.frame(what="LL15",
                setNames(obs %>% ungroup() %>% 
                           select(dLayer.mm, LL15_mm.mm), 
                       c("depth", "value"))),
           data.frame(what="DUL",
                      setNames(obs %>% ungroup() %>% 
                           select(dLayer.mm, DUL_mm.mm), 
                      c("depth", "value"))),
           data.frame(what="SAT",
                      setNames(obs %>% ungroup() %>% 
                           select(dLayer.mm, Sat_mm.mm), 
                      c("depth", "value"))))
  df <- df %>%
    mutate(depth= -1 * depth) %>%
    filter(complete.cases(.))

  df.obs <- NaPA_SoilWater  %>%
    filter(`Experiments::SiteKey` == sampleKey) %>%
    merge(obs %>% ungroup() %>% select(LayerNo, Thickness_cm, BD_g.cc)) %>%
    group_by(PlotNo, SampleDate) %>% arrange(LayerNo) %>%
    mutate(sw =  BD_g.cc * (WetWt_g - DryWt_g)/DryWt_g,
           dLayer.mm = -1 * ld2dl(LayerDepth_cm) * 10) %>%
    filter(!is.na(sw))

  df.tmean <- df.obs %>%
    mutate(daysFromSowing = abs(as.Date(SampleDate) - as.Date(TOSDate, format="%d/%m/%Y"))) %>%
    filter(daysFromSowing == suppressWarnings(min(daysFromSowing, na.rm = T))) %>%
    group_by(id, LayerNo) %>%
    summarise(sw = mean(sw, na.rm = T),
              dLayer.mm = unique(dLayer.mm))

  df.tosmean <- df.obs %>%
    mutate(daysFromSowing = abs(as.Date(SampleDate) - as.Date(TOSDate, format="%d/%m/%Y"))) %>%
    filter(daysFromSowing == suppressWarnings(min(daysFromSowing, na.rm = T))) %>%
    group_by(TOS, LayerNo) %>%
    summarise(sw = mean(sw, na.rm = T),
              dLayer.mm = unique(dLayer.mm))
  
  g <- ggplot(df) +
    geom_point(data=df.obs, aes(x=dLayer.mm, y=sw), colour="darkgrey") +
    geom_point(data=df.tmean, aes(x=dLayer.mm, y=sw), colour="green") +
    geom_point(data=df.tosmean, aes(x=dLayer.mm, y=sw), colour="red") +
    geom_line(aes(x=depth, y=value, colour=what), alpha=0.5) +
    coord_flip() + labs(title=sampleKey, x="Depth", y="sw (mm/mm)", fill= "", colour="") +
    theme_minimal()
  print(g)
  }
}
#dev.off()

#ggplot(df %>% filter(event == "Sowing"), aes(x=sw.obs, y=sw.pred, colour=SiteName)) +
#  geom_abline(slope=1, colour="grey") +
#  #geom_point() +
#  geom_point_interactive(aes(tooltip = SiteName, data_id = SiteName), 
#                             size = 2, hover_nearest = TRUE) +
#  facet_wrap(~layer) + 
#  theme_minimal()
#print(g)
#girafe(ggobj = g)


