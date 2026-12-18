rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

library(tidyr)
library(dplyr)
library(purrr)
library(stringr)
library(readxl)
library(ggplot2)
source("jsonV8.R")
library("officer")
library("rvg")
library("flextable")

ppt<-read_pptx()

ppt %>% add_slide(layout = "Title and Content", master = "Office Theme") %>%
  ph_with(paste("Soil profiles .apsim &  DB.\n",
                "All sites"),
          ph_location_type(type = "title")) -> ppt

# rclone sync CloudStor:Shared/NaPA/DataBase ./DataBase
DBDir <- "../NAPA_Clone/Data/"

NaPA_SoilCharacterisation <- read_xlsx(paste0(DBDir, 'Database/NaPA_SoilCharacterisation.xlsx'))

# Find the experiments from design
experiments <- read_xlsx(paste0(DBDir, 'Database/NaPA_Design.xlsx'), guess_max = 5000) %>%
  rowwise() %>%
  mutate(TOSDate = as.Date(TOSDate, format="%d/%m/%Y"),
         TOSDate = case_when(is.na(TOSDate) ~ as.Date(TOSDateJw), T ~ TOSDate), ## FIXME
         TOS = paste0("TOS", TOS),
         AgronomyTrt = case_when(is.na(AgronomyTrt) ~ "None", T ~ AgronomyTrt)) %>%
  separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove =F) %>%
  mutate(WaterTrt = ifelse(is.na(WaterTrt), "None", WaterTrt),
         Variety = ifelse(is.na(Variety), "None", Variety),
         id = ifelse(AgronomyTrt == "None", 
                     tolower(paste(`Experiments::SiteKey`, TOS, Variety, WaterTrt, sep = "_")),
                     tolower(paste(`Experiments::SiteKey`, TOS, Variety, WaterTrt, AgronomyTrt, sep = "_"))),
         SiteKey = `Experiments::SiteKey`) 

layerDepth2dlayer <- function(x) {
  return(as.numeric(map(strsplit(x, "-", fixed=T), 2)))
}

layerDepth2midpoint <- function(x) {
  a <- as.numeric(map(strsplit(x, "-", fixed=T), 1))
  b <- as.numeric(map(strsplit(x, "-", fixed=T), 2))
  return(a + (b - a) / 2)
}

sw <- read_xlsx(paste0(DBDir, 'Database/NaPA_SoilWater.xlsx'), guess_max = 50000)  %>%
  filter(!is.na(SampleDate), !is.na(Vol_mm.mm), Vol_mm.mm != "?") %>% # fixme - there are a lot of SampleDate NAs removed here
  mutate(Vol_mm.mm = as.numeric(Vol_mm.mm),
         id = tolower(paste(`Experiments::SiteKey`, paste0("TOS", `Design::TOS`), `Design::Variety`, `Design::WaterTrt`, sep = "_")),
         SimulationName = paste0(`Experiments::SiteKey`, paste0("TOS", `Design::TOS`), `Design::Variety`, `Design::WaterTrt`, sep = ""),
         #SimulationName = ifelse(is.na(Agronomy), SimulationName, paste0(SimulationName, "Agronomy", Agronomy)),
         dlayer = layerDepth2dlayer(LayerDepth_cm) * 10,
         midpoint = layerDepth2midpoint(LayerDepth_cm) * 10,
         Experiment = `Experiments::SiteKey`,
         SampleDate = format.Date(SampleDate, format="%Y-%m-%d")) %>%
  select(id, SimulationName, Experiment, ExpNo, SampleDate, EventName, PlotNo, CoreNo, LayerNo, LayerDepth_cm, midpoint, dlayer, Vol_mm.mm) %>% 
  group_by(id, SampleDate, PlotNo, CoreNo) %>%
  distinct()  # fixme - duplicates are present in DB

reset.jsonManip(v8ctx)
NaPA_Soils <- jsonManip("NAPA_soils.apsimx")

# experiment <- experiments%>%filter(ExpNo == 2023022); key <- list(ExpNo = 2023022)
doit <- function (experiment, key)  {
  
  # Try a) by site, or b) expno + site
  newSoilName <- unique(experiment$SiteName)
  if (newSoilName == "WaggaWagga" && unique(experiment$Year) == "2022") {
    newSoilName <- "WaggaWagga22"
  } 
  if (newSoilName == "Ouyen" && (unique(experiment$Year) == "2022" || unique(experiment$Year) == "2023")) {
    newSoilName <- "Ouyen231"
  }
  if (newSoilName == "Dooen" && unique(experiment$Year) == "2023") { # chickpea & lentil
    newSoilName <- "2023026_Dooen"
  }
  
  newSoil <- getValue(NaPA_Soils, 
                      paste0("$..[?(@.$type=='Models.Soils.Soil, Models' && @.Name=='", newSoilName, "')]"), result="js")
  if (getValue(newSoil, "$.Name") == "[]") {
    newSoilName <- paste0(unique(key$ExpNo), "_", unique(experiment$SiteName))
    if (newSoilName == "2019002_Greenethorpe" || newSoilName == "2024041_Greenethorpe") {
      newSoilName <- "2022010_Greenethorpe"
    }
    
    newSoil <- getValue(NaPA_Soils, 
                        paste0("$..[?(@.$type=='Models.Soils.Soil, Models' && @.Name=='", newSoilName, "')]"), result="js")
  }
  stopifnot(getValue(newSoil, "$.Name") == paste0("\"", newSoilName, "\"")) # Make sure something is there

  # Physical 
  apsim <-list()
  for (v in c("Thickness", "BD", "AirDry", "LL15", "DUL", "SAT")) {
    apsim[[v]]<- unlist(getValue(newSoil, paste0("$..[?(@.Name=='Physical')].", v), result="object"))
    apsim[[paste0(v, ".m")]]<- unlist(getValue(newSoil, paste0("$..[?(@.Name=='Physical')].", v, "Metadata"), result="object"))
  }
  apsim$dlayer <- cumsum(apsim$Thickness)
  apsim$LayerNo = as.factor(1:length(apsim$Thickness))
  apsim <- as.data.frame(apsim)
  
  nsc <- NaPA_SoilCharacterisation %>% 
    filter(ExpNo == key$ExpNo) %>%
    mutate(Thickness = 10 *  # Convert cm->mm
      unlist(lapply(strsplit(LayerDepth_cm, "-"), 
                    function(x) {return(as.numeric(x[2]) - as.numeric(x[1]))}))) %>%
      mutate(dlayer = unlist(lapply(strsplit(LayerDepth_cm, "-"), 
                              function(x) {return(10 * as.numeric(x[2]))})),
             LayerNo = as.factor(LayerNo)) %>%
    select(LayerNo, Thickness, dlayer) %>%
    unique() %>%
    arrange(LayerNo)

  nObs <- sw %>%
    filter(ExpNo == key$ExpNo,
           Vol_mm.mm > 0)

  if (!isTRUE(all.equal(nsc$Thickness, apsim$Thickness))) { 
    cat(paste(key$ExpNo, "Soil Characterisation DB layers (",paste(nsc$Thickness, collapse=", ") ,
              ") are not the same as soil.apsim (",paste(apsim$Thickness, collapse=", "),") layers - remapping\n"))
  }
  
  df <- bind_rows(apsim %>% select(LayerNo, dlayer, Thickness) %>% mutate(src=".apsim"), 
              nsc %>% select(LayerNo, dlayer, Thickness)%>% mutate(src="napa db")) %>%
    group_by(src) %>%
    mutate(d0 = c(0, dlayer[-length(dlayer)]),
           d1 = dlayer)
  
  g <- ggplot(df) + geom_rect(aes(x=src, width=1, ymin= d0, ymax=d1, fill=LayerNo), stat="identity") +
    scale_y_reverse() + labs (x="", y="depth(mm)", title=paste(newSoilName, key$ExpNo)) 
  
  p <- as.data.frame(table(nObs$SampleDate, useNA = "ifany"))
  if (ncol(p) > 1) {
     names(p) <- c("Sample Date", "n samples")
     pt <- flextable(p)
     pt <- autofit(pt)
  } else {
    pt <- ""
  }
  
  ppt %>% add_slide(layout = "Two Content", master = "Office Theme") %>%
    ph_with(value=g, location = ph_location_left() ) %>%
    ph_with(value=pt, location = ph_location_right()) -> ppt
}



g <- experiments %>%
  group_by(ExpNo) %>%
#  filter(ExpNo==2022006) %>%
  group_map(doit) 

print(ppt, "check - soilprofiles.pptx")
  
# fixme: include ISW. per plot vs site ranges as boxplots?
