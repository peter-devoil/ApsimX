rm(list=ls())

library(tidyr)
library(dplyr)
library(data.table)
library(purrr)
library(stringr)
library(readxl)
library(writexl)
library(apsimx)
library(zoo)
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

DBDir <- "../TeamsFolder-20261208/"


#library(jsonStrings)
#options("jsonStrings.prettyPrint" = TRUE)
source("jsonV8.R")
reset.jsonManip(v8ctx)
NaPA <- jsonManip("NaPA.apsimx")

layerDepth2dlayer <- function(x) {
  return(as.numeric(map(strsplit(x, "-", fixed=T), 2)))
}

layerDepth2midpoint <- function(x) {
  a <- as.numeric(map(strsplit(x, "-", fixed=T), 1))
  b <- as.numeric(map(strsplit(x, "-", fixed=T), 2))
  return(a + (b - a) / 2)
}

# Find the experiments from design (all plots)
NaPA_Design <- read_xlsx(paste0(DBDir, 'Database/NaPA_Design.xlsx'), guess_max = 5000) %>%
  rowwise() %>%
  mutate(TOSDate = as.Date(TOSDate, format="%d/%m/%Y"),
         TOSDate = case_when(is.na(TOSDate) ~ as.Date(TOSDateJw), T ~ TOSDate), ## FIXME
         TOS = paste0("TOS", TOS)) %>%
  separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove =F) %>%
  mutate(Crop = ifelse(Crop=="Mixed", MixedCropType, Crop),
         Crop = ifelse(Crop %in% c("Desi", "Kabuli"), "Chickpea", Crop)) %>%
  mutate(AgronomyTrt = case_when(is.na(AgronomyTrt) ~ "None", T ~ AgronomyTrt),
         WaterTrt = ifelse(is.na(WaterTrt), "None", WaterTrt),
         Variety = ifelse(is.na(Variety), "None", Variety),
         id = ifelse(AgronomyTrt == "None", 
                     tolower(paste(`Experiments::SiteKey`, TOS, Variety, WaterTrt, sep = "_")),
                     tolower(paste(`Experiments::SiteKey`, TOS, Variety, WaterTrt, AgronomyTrt, sep = "_"))),
         SiteKey = `Experiments::SiteKey`)  %>%
  select(-c(PlotType, PairPlotNo, BlockNo, NBlockNo, 
            CropBlockNo, MainPlotNo, SubPlotNo, SubSubPlotNo, 
            IrrigationBlockNo, PlotPosition, DuplicateNo, FieldColNo, FieldRowNo, ExpColNo, ExpRowNo, 
            WalkingOrderNo,BarcodeCalc) ) %>%
  unique()

NaPA_Experiment<-read_xlsx(path=paste0(DBDir, 'Database/NaPA_Experiment.xlsx'))

# Write Observed for apsim
observedPhenology <- read_xlsx(path=paste0(DBDir, 'Database/PhenologySummaryStage.xlsx')) %>%
  merge(NaPA_Design %>% select(ExpNo, SiteKey) %>% unique(), by="ExpNo") %>%
  #separate(SiteKey, sep="_", into=c("Year", "State", "SiteName", "ExpType_junk", "TrialType"), remove =F) %>%
  mutate(TOS=paste0("TOS", TOS),
         AgronomyTrt = ifelse(AgronomyTrt == "blank", "", AgronomyTrt),
         SimulationName = paste0(SiteKey, "TOS", TOS, "Variety", 
                                 Variety, "WaterTrt", WaterTrt, AgronomyTrt, sep = ""),
         id = tolower(paste(SiteKey, TOS, Variety, WaterTrt, sep = "_")),
         id = ifelse(AgronomyTrt == "", id, tolower(paste(id, "_", AgronomyTrt))))  %>%
  merge(NaPA_Design %>% 
          select(id, TOSDate) %>% 
          unique() %>%
          mutate(SowingDate = TOSDate) %>%
          filter(complete.cases( . )), 
        by="id", all.x=T) %>%
  mutate(EmergenceDAS = as.numeric(as.Date(SampleDate_Emergence) - SowingDate),
         StartBuddingDAS = as.numeric(as.Date(SampleDate_Budding) - SowingDate),
         StartPoddingDAS = as.numeric(as.Date(SampleDate_Podding) - SowingDate),
         StartFloweringDAS = as.numeric(as.Date(SampleDate_Flowering) - SowingDate),
         MaturityDAS = as.numeric(as.Date(SampleDate_Maturity) - SowingDate)) %>%
  select(SimulationName, SiteKey, Crop, TOS, Variety, WaterTrt, EmergenceDAS, StartBuddingDAS, StartPoddingDAS, StartFloweringDAS, MaturityDAS)  %>%
  pivot_wider(names_from = Crop, values_from = c(EmergenceDAS, StartBuddingDAS, StartPoddingDAS, StartFloweringDAS, MaturityDAS),
              names_glue = "{Crop}.Phenology.{.value}") %>%
  select(SimulationName, everything())

observedGS <-  read_xlsx(paste0(DBDir, 'Database/NaPA_Mod_Phenology.xlsx'), guess_max = 5000) %>%
  separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "SiteName", "CropType", "TrialType"), remove = F) %>%
  mutate(SimulationName = paste0(`Experiments::SiteKey`, "TOSTOS", `Design::TOS`, "Variety", 
                                 `Design::Variety`, "WaterTrt", `Design::WaterTrt`, 
                                 ifelse(is.na(`Design::AgronomyTrt`), "",`Design::AgronomyTrt`), sep = ""),
         Crop = `Design::CropType`,
         SampleDate = as.Date(SampleDate)) %>%
  select(SimulationName, Crop, SampleDate, GrowthScore1, GrowthScore2, NodeCount) %>%
  group_by(SimulationName, Crop, SampleDate) %>%
  summarise(NodeCount_se = sd(NodeCount, na.rm=T) / sqrt(n()),
            NodeCount = mean(NodeCount, na.rm=T),
            GrowthScore1_se = sd(GrowthScore1, na.rm=T) / sqrt(n()),
            GrowthScore1 = mean(GrowthScore1, na.rm=T),
            GrowthScore2_se = sd(GrowthScore2, na.rm=T) / sqrt(n()),
            GrowthScore2 = mean(GrowthScore2, na.rm=T),
            n = n())

# Merge nodeno into harvest dataframe
observedNodes <- observedGS %>% 
  select(SimulationName, Crop, SampleDate, NodeCount) %>%
  filter (!is.na(NodeCount)) %>%
  rename(`Clock.Today` = SampleDate,
         `NodeNumber` = NodeCount) %>%
  pivot_wider(names_from = Crop, values_from = NodeNumber,
              names_glue = "{Crop}.Leaf.{.value}") 
  
#observedGS %>%
#  filter (SampleDate == as.Date("2022-08-22"), grepl("2022_Qld_Gatton", SimulationName))

observedHarvests <- read_xlsx(paste0(DBDir, 'Database/NaPA_Biomass_SampleDate_PredictedMeans.xlsx'), guess_max = 5000) %>%
  separate(SiteKey, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove = F) %>%
  mutate(TOSDate = as.Date(TOSDate, format="%d/%m/%Y"),
         TOS = paste0("TOS", TOS)) %>%
  mutate(SimulationName = paste0(SiteKey, "TOS", TOS, "Variety", Variety, "WaterTrt", WaterTrt, sep = ""),
         SimulationName = ifelse(is.na(AgronomyTrt), SimulationName, paste0(SimulationName, "Agronomy", AgronomyTrt)),
         id = tolower(paste(SiteKey, TOS, Variety, WaterTrt, sep = "_")),
         id = ifelse(is.na(AgronomyTrt), id, paste0(id, "_", tolower(AgronomyTrt))),
         Clock.Today = as.Date(SampleDate, format="%d/%m/%Y")) %>%
  rename(AboveGround.Wt = PredBiomass,
         AboveGround.Wt_se = PredBiomass_se,
         Grain.Wt =  PredYield,
         Grain.Wt_se =  PredYield_se,
         Grain.HarvestIndex = PredHarvestIndex,
         Grain.HarvestIndex_se = PredHarvestIndex_se,
         Pod.Number_m2 = PredPodCount, 
         Pod.Number_m2_se = PredPodCount_se,
         Leaf.Canopy.LAI = PredLeafArea,
         Leaf.Canopy.LAI_se = PredLeafArea_se) %>%
    group_by(SimulationName) %>%
    mutate(MaxLAI = ifelse(all(is.na(Leaf.Canopy.LAI)), NA, max(Leaf.Canopy.LAI, na.rm = T))) %>%
    ungroup() %>%
    pivot_wider(names_from = Crop, 
                values_from = c(AboveGround.Wt, AboveGround.Wt_se, 
                                Grain.Wt, Grain.Wt_se, 
                                Grain.HarvestIndex, Grain.HarvestIndex_se, 
                                Pod.Number_m2, Pod.Number_m2_se, 
                                Leaf.Canopy.LAI, Leaf.Canopy.LAI_se,
                                MaxLAI),
              names_glue = "{Crop}.{.value}") %>%
  select(SimulationName, SiteKey, HarvestStage, HarvestNo, contains(".")) %>%
  merge(observedNodes, by=c("SimulationName",  "Clock.Today"), all=T) %>%
  arrange(SimulationName, Clock.Today)

# Project Vol_mm onto the apsim layer structure
observedSoil.Layered  <- NULL

sw <- read_xlsx(paste0(DBDir, 'Database/NaPA_Mod_SoilWater.xlsx'), guess_max = 50000)  %>%
  filter(!is.na(SampleDate), !is.na(Vol_mm.mm), Vol_mm.mm != "?") %>% # fixme - there are a lot of SampleDate NAs removed here
  mutate(Vol_mm.mm = as.numeric(Vol_mm.mm),
         #id = tolower(paste(`Experiments::SiteKey`, paste0("TOS", `Design::TOS`), `Design::Variety`, `Design::WaterTrt`, sep = "_")),
         SimulationName = paste0(`Experiments::SiteKey`, paste0("TOS", `Design::TOS`), `Design::Variety`, `Design::WaterTrt`, sep = ""),
         SimulationName = ifelse(is.na(`Design::AgronomyTrt`), SimulationName, paste0(SimulationName, "Agronomy", `Design::AgronomyTrt`)),
         dlayer = layerDepth2dlayer(LayerDepth_cm) * 10,
         midpoint = MidPoint_cm * 10,
         Experiment = `Experiments::SiteKey`,
         SampleDate = format.Date(SampleDate, format="%Y-%m-%d")) %>%
  select(SimulationName, Experiment, SampleDate, PlotNo, CoreNo, LayerNo, LayerDepth_cm, midpoint, dlayer, Vol_mm.mm) %>% 
  group_by(SimulationName, SampleDate, PlotNo, CoreNo) %>%
  distinct()  # fixme - duplicates are present in DB

experimentKeys <- unlist(getValue(NaPA, paste0("$..[?(@.$type=='Models.Factorial.Experiment, Models')].Name"), result="object"))
for(e in experimentKeys) {
  expNode <- getValue(NaPA, paste0("$..[?(@.$type=='Models.Factorial.Experiment, Models' && @.Name=='", e, "')]"), result="js")
  apsimSoil <- list()
  for (v in c("Thickness", "BD", "AirDry", "LL15", "DUL", "SAT")) {
    apsimSoil[[v]]<- unlist(getValue(expNode, paste0("$..[?(@.Name=='Physical')].", v), result="object"))
  }
  apsimSoil <- as.data.frame(apsimSoil)
  
  soilCrops <-unlist(lapply(getValue(expNode, paste0("$..[?(@.Name=='Physical')].Children"), result="object"), 
                            function(x) { x[["Name"]] }))
  for (soilCrop in c("Chickpea", "Lentil", "Fababean", "Lupin")) {
      apsimSoil[[paste0(soilCrop, "_LL")]] <-NA
  }

  for (cropSown in gsub("Soil", "", soilCrops)) {
    apsimSoil[[paste0(cropSown, "_LL")]] <- 
      unlist(getValue(expNode, paste0("$..[?(@.Name=='", cropSown, "Soil')].LL"), result="object"))
  }

  apsimSoil$dlayer <- cumsum(apsimSoil$Thickness)
  apsimSoil$midpoint <- zoo::rollmean(c(0,apsimSoil$dlayer),2) 
  apsimSoil$LayerNo <- 1:length(apsimSoil$dlayer)
  
  # later used to determine mapping used or not
  #apsimSoil$isMapped <-getValue(expNode, paste0("$..[?(@.Name=='OutputLayers')].Enabled"), result="object")
  
  if (nrow(apsimSoil) == 0) {warning(paste("No soil found in", e)); next}
  
  ctype <- NaPA_Design %>% filter(e == `Experiments::SiteKey`) %>% 
    mutate(CropSown = ifelse(Crop=="Mixed", MixedCropType, Crop),
           CropSown = ifelse(CropSown %in% c("Desi", "Kabuli"), "Chickpea", CropSown)) %>%
    select(PlotNo, CropSown) %>%
    unique()
  
  dbObs <- sw %>%
    filter(Experiment == e,
           Vol_mm.mm > 0)

  if (nrow(dbObs) > 0) {
    observedSoil.Layered <- bind_rows(observedSoil.Layered, 
        dbObs %>% merge( ctype ) %>%
          group_by(SimulationName, SampleDate, PlotNo, CoreNo, CropSown) %>%
          dplyr::filter_out(n() <= 2) %>%  
          arrange(LayerNo) %>%
          mutate(midpoint = layerDepth2midpoint(LayerDepth_cm)) %>%
          reframe(Experiment = unique(Experiment),
                  SimulationName = unique(SimulationName), 
                  `Soil.Water.Volumetric` = approx(midpoint, Vol_mm.mm, apsimSoil$midpoint, rule = 2, na.rm = T)$y,
                  LayerNo = apsimSoil$LayerNo, 
                  Thickness = apsimSoil$Thickness) %>% 
          merge(apsimSoil %>% select(LayerNo, ends_with("_LL"))) %>%
          mutate(LL = case_when(CropSown == "Lentil" ~ Lentil_LL,
                                CropSown == "Chickpea" ~ Chickpea_LL,
                                CropSown == "Lupin"~ Lupin_LL,
                                CropSown == "Fababean"~ Fababean_LL,
                                TRUE ~ NA)) %>%
          select(-ends_with("_LL")) %>%
          rename(Clock.Today = SampleDate)
    )
  }
}

observedSoil.Layered.wide <- observedSoil.Layered %>%
  group_by(SimulationName,  Clock.Today, LayerNo) %>% # across all plots 
  summarise(LL = unique(LL),
            Thickness = unique(Thickness),
            `Soil.Water.Volumetric` = sum(pmax(`Soil.Water.Volumetric` - LL, 0) * Thickness, na.rm=T),
            #`Soil.Water.Volumetric_se` = sd(pmax(`Soil.Water.Volumetric` - LL, 0) * Thickness, na.rm=T) / sqrt(n()),
            .groups = "drop_last") %>%
  pivot_wider(id_cols= -c(LL, Thickness), names_from=LayerNo, 
              names_glue = "Soil.Water.Volumetric({LayerNo})", 
              values_from = `Soil.Water.Volumetric`)

observedSoil.Total <- observedSoil.Layered %>% 
  group_by(SimulationName, Clock.Today, LayerNo) %>%
  summarise(n = n(),
            #`Soil.Water.MM` = sum(`Soil.Water.Volumetric` * Thickness, na.rm=T), 
            `Soil.Water.PAWmm` = sum(pmax(`Soil.Water.Volumetric` - LL, 0) * Thickness, na.rm=T),
            `Soil.Water.PAWmm_se` = sd(pmax(`Soil.Water.Volumetric` - LL, 0) * Thickness, na.rm=T) / sqrt(n),
            .groups = "drop_last") %>%
  filter (`Soil.Water.PAWmm` >= 0) %>%
  ungroup() %>%
  select(SimulationName, Clock.Today, `Soil.Water.PAWmm`, `Soil.Water.PAWmm_se`)
commonVars <- c() #
allData <- 
  merge(
    merge(
      merge(observedPhenology, observedHarvests, by=c("SimulationName", "SiteKey"), all=T), 
      observedSoil.Total, by=c("SimulationName", "Clock.Today"), all=T), 
    observedSoil.Layered.wide, by=c("SimulationName", "Clock.Today"), all=T)

# Fixme observed soil N here?


allSims <-system2("/home/uqpdevo1/src/ApsimXNaPA/bin/Debug/net10.0/Models", 
        c("--list-simulations", "NaPA.apsimx"), stdout=TRUE, stderr=NULL)

# Filter by simulations present
write_xlsx(list(`allData` = as.data.frame(allData %>% filter(SimulationName %in% allSims)), 
                `observedPhenology` = as.data.frame( observedPhenology %>% filter(SimulationName %in% allSims)),
                `observedGS` = as.data.frame(observedGS %>% filter(SimulationName %in% allSims)),
                `observedHarvests` = as.data.frame(observedHarvests %>% filter(SimulationName %in% allSims)),
                `observedSoil_Total` = as.data.frame(observedSoil.Total %>% filter(SimulationName %in% allSims)),
                `observedSoil_Layered` = as.data.frame(observedSoil.Layered.wide%>% filter(SimulationName %in% allSims))),
           path = "Observed.xlsx")

# open and read the .db file 
doit <- function(SiteKey) {
  dbf <- paste0(SiteKey, ".db")
  if (file.exists(dbf)) { file.remove(dbf) }
  system2("/home/uqpdevo1/src/ApsimXNaPA/bin/Debug/net10.0/Models", 
          paste0(SiteKey, ".apsimx"), stdout="", stderr="")
  res <- tryCatch({ apsimx::read_apsimx(dbf, simplify = F) }, error=function(e){cat("dbf=",dbf, ", error =", e$message, "\n")})
  return(res)
}

apsimAll <- doit("NaPA") 

for (n in names(apsimAll)) {
  if(exists( "Clock.Today", apsimAll[[n]])) {
    apsimAll[[n]]$Clock.Today <- as.Date(apsimAll[[n]]$Clock.Today)
  }
  assign(n, apsimAll[[n]])
}

if (file.exists("allApsim.RData")) { file.remove("allApsim.RData") }
save(list=c(#names(apsimAll),
            "NaPA_Design", "NaPA_Experiment", 
            "observedPhenology", 
            "observedHarvests", 
            "observedGS", 
            "observedSoil.Layered",
            "observedSoil.Total"), 
     file="allApsim.RData")

if (F) {
  library(ggplot2)
  ggplot(apsimAll$ObsPred )+ #%>% filter(Predicted.hasFinishedNormally> 0)) + 
    geom_point(aes(x=Observed.Chickpea.Phenology.MaturityDAS, 
                 y= Predicted.Chickpea.Phenology.MaturityDAS,
                 colour=Predicted.Variety)) + 
    geom_abline(slope=1)

  ggplot(DailyReport %>% filter(Experiment=="2022_Qld_Gatton_Chickpea_Detailed")) + 
    geom_line(aes(x=Date, y=Chickpea.AboveGround.Wt, group = SimulationName)) +
    geom_point(data=observedHarvests %>% filter(grepl("2022_Qld_Gatton_Chickpea_Detailed", SimulationName)) %>%
               mutate(Date=as.Date(Clock.Today)),
               aes(x=Date, y= Chickpea.AboveGround.Wt))
}
