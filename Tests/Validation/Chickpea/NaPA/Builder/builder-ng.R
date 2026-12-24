rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

#DBDir <- "../Dropbox-20260709/"

DBDir <- "../TeamsFolder-20261216/"

#library(jsonStrings)
#options("jsonStrings.prettyPrint" = TRUE)
source("jsonV8.R")

library(tidyr)
library(dplyr)
library(lubridate)
library(data.table)
library(purrr)
library(stringr)
library(readxl)

doit <- function(experiment, keys) {
  nSims <- 0
  thisKey <- keys$SiteKey
  cat ("key = ", thisKey, ",", paste0(unique(experiment$ExpNo), "_", unique(experiment$SiteName)), "\n")
  notes <- list()
  
  # Get a new template to modify
  cropSimln <- jsonClone(getValue(NaPA_baseSimulation, "$..[?(@.$type=='Models.Factorial.Experiment, Models' && @.Name=='base sitename')]", result="js"))  
  
  thisCrop <- unique(experiment$Crop)

  setValue(cropSimln, "$.Name", thisKey)
  setValue(cropSimln, "$..[?(@.$type=='Models.Core.Simulation, Models')].Name",thisKey) 
  
  # most soils are named expno + site (with these exceptions)
  no_name<- paste0(unique(experiment$ExpNo), "_", unique(experiment$SiteName))
  newSoilName <- case_when(#no_name == "2022003_WaggaWagga" ~ "WaggaWagga22",
                           #no_name == "2023025_Dooen" ~ "2023026_Dooen",
                           #no_name == "2024040_Bolgart" ~ "Bolgart",
                           no_name == "2022013_Warra" ~ "Warra",
                           #no_name == "2022011_Ouyen" ~ "Ouyen231",
                           no_name == "2023030_Emerald" ~ "2022009_Emerald",
                           no_name == "2023031_Warra" ~ "Warra",
                           no_name == "2019002_Greenethorpe" ~ "2022010_Greenethorpe",
                           no_name == "2024041_Greenethorpe" ~ "2022010_Greenethorpe",
                           #no_name == "2023034_Ouyen" ~ "Ouyen231",
                           #Lentils
                           #no_name == "2022015_Methul" ~ "Methul",
                           #no_name == "2022007_WaggaWagga" ~ "WaggaWagga22",
                           #no_name == "2024045_Walpeup" ~ "Walpeup",
                           #Fababean
                           no_name == "2024044_Douglas" ~ "Douglas",
                           .default = as.character(no_name))

  
  newSoil <- getValue(NaPA_Soils, 
                      paste0("$..[?(@.$type=='Models.Soils.Soil, Models' && @.Name=='", newSoilName, "')]"), result="js")
  
  stopifnot(getValue(newSoil, "$.Name") == paste0("\"", newSoilName, "\"")) # Make sure something is there

  # Adjust for this expt
  notes <- c(notes, fixupSoil(experiment, cropSimln, newSoil, thisKey))
  
  # Set the levels of the experiment's factorial nodes
  TOSInfo <- experiment %>% 
    select(TOS, TOSDate) %>% 
    unique() # %>% filter(!is.finite(TOSDate))

  for (TOS in setdiff(paste0("TOS", 1:4), TOSInfo$TOS)) {
       delete.jsonManip(cropSimln, paste0("$..[?(@.Name=='", TOS, "')]")) 
  }
  
  management <- NaPA_Management %>% filter(SiteKey == keys$SiteKey)
  
  lapply(1:nrow(TOSInfo), function(i) {
    TOSlvl <- as.list(TOSInfo[i,])
    stopifnot (!is.na(TOSlvl$TOSDate)) 
    setValue(cropSimln, paste0("$..[?(@.Name=='", TOSlvl$TOS, "')].Specifications[1]"), 
             paste0("[Clock].StartDate = ", format.Date( TOSlvl$TOSDate - 1, format="%Y-%m-%dT00:00:00")))

    endDate <- min(TOSlvl$TOSDate + 250, Sys.Date() - 1)
    setValue(cropSimln, paste0("$..[?(@.Name=='", TOSlvl$TOS, "')].Specifications[2]"), 
                        paste0("[Clock].EndDate = ", format.Date(endDate, format="%Y-%m-%dT00:00:00")))
    setValue(cropSimln, paste0("$..[?(@.Name=='", TOSlvl$TOS, "')].Specifications[3]"), 
                        paste0("[Manager].Script.SowDate = ", format.Date(TOSlvl$TOSDate, format="%d-%b-%Y")))

    # Quite a few trials change sowing depth by TOS
    SowingDepth_mm  <- management %>% filter(TOS == TOSlvl$TOS) %>% 
      pull(SowingDepth_mm) %>% 
      unique() 
    SowingDepth_mm <- ifelse(SowingDepth_mm > 100, SowingDepth_mm / 10, SowingDepth_mm) # fixme
    if (length(SowingDepth_mm) > 0 && !is.na(SowingDepth_mm)) {
         stopifnot(length(SowingDepth_mm) == 1)
         SowingDepth_mm  <- max(20, min(100, SowingDepth_mm))
         setValue(cropSimln, paste0("$..[?(@.Name=='", TOSlvl$TOS, "')].Specifications[4]"), 
                  paste0("[Manager].Script.SowingDepth_mm = ", SowingDepth_mm))
    }
})
  
  Varieties <- unique(experiment$Variety)
  s <- getValue(cropSimln, "$..[?(@.Name=='Variety')].Specification", result="object")
  s <- gsub("ReplacementString", paste(Varieties, collapse=","), s, fixed = T)
  setValue(cropSimln, "$..[?(@.Name=='Variety')].Specification", s)
  
  Waters <- experiment$WaterTrt
  Waters[is.na(Waters)] <- "RainFed"
  Waters <- unique(Waters)
  hasWaters <- FALSE  # record whether we see at least one irrigation record
  
  for (Water in Waters) {
    schedule <- Irr.Schedule %>%
      filter(SiteKey == thisKey, WaterTrt == Water, !is.na(Amount)) 
    if(nrow(schedule) > 0) {
      hasWaters <- TRUE
      js <- jsonManip(paste0(
  '{
    "$type": "Models.Factorial.CompositeFactor, Models",
    "Specifications": [
      "[Manager].Script.WaterTrt = ',Water,'",
      "[IrrigationOperations]"
    ],
    "CustomDescriptors": [],
    "Name": "',Water,'",
    "ResourceName": null,
    "Children": [{
      "$type": "Models.Operations, Models",
      "OperationsList": [],
      "Name": "IrrigationOperations",
      "ResourceName": null,
      "Children": [],
      "Enabled": true,
      "ReadOnly": false
    }],
    "Enabled": true,
    "ReadOnly": false
  }'))
      apply(schedule, 1, function(x) {
        date <- format.Date(x[3], format="%Y-%m-%d")
        oper <- paste0('[Irrigation].Apply(', x[4], ')')
        opjs <- paste0('{
            "$type": "Models.Operation, Models",
            "Date": "', date ,'",
            "Action": "', oper, '",
            "Line": "', date, " ", oper, '",
            "Enabled": true
          }')
        appendChild(js, "$..OperationsList", jsonManip(opjs))
      })
    } else {
      # No schedule
      js <- jsonManip(paste0(
        '{
    "$type": "Models.Factorial.CompositeFactor, Models",
    "Specifications": [
      "[Manager].Script.WaterTrt = ',Water,'"
    ],
    "CustomDescriptors": [],
    "Name": "',Water,'",
    "ResourceName": null,
    "Children": [],
    "Enabled": true,
    "ReadOnly": false
  }'))
    }
    appendChild(cropSimln, "$..[?(@.Name=='WaterTrt')].Children", js)
  }
  
  # make a memo from Irr.Comments
  noteText <- character()
  if(exists("Irr.Comments")) {
    noteText <- Irr.Comments %>%
      filter(SiteKey == thisKey, WaterTrt == Water) %>%
      pull(Comments)
  }
  
  if (!is_empty(noteText)) {
    notes <- c(notes, paste(noteText, collapse = "\r\n\r\n"))
  #  noteJS <- list(
  #    `$type` = "Models.Memo, Models",
  #    `Text` = paste(noteText, collapse = "\r\n\r\n"),
  #    `Name` = "Irrigation Notes",
  #    `ResourceName` = NA,
  #    `Children` = list(),
  #    `Enabled` = TRUE,
  #   `ReadOnly` = FALSE
  #  )
  #  appendChild(cropSimln,  "$..[?(@.Name=='WaterTrt')].Children", noteJS)
  #  cat(paste("NB.", noteText, collapse = "\n"), "\n")
  } 
  if (! hasWaters) {
    notes <- c(notes, "NB. No irrigation records at all ??\r\n")
  }
  
  # Don't do replicates now..
  #Reps <- unique(experiment$RepNo)
  # s <- getValue(cropSimln, "$..[?(@.Name=='RepNo')].Specification", result="object")
  # s <- gsub("ReplacementString", paste(Reps, collapse=","), s, fixed = T)
  # setValue(cropSimln, "$..[?(@.Name=='RepNo')].Specification", s)
  delete.jsonManip(cropSimln, paste0("$..[?(@.Name=='RepNo')]"))

  Agron <- unique(experiment$AgronomyTrt)
  if (any(Agron != "None")) {
      s <- getValue(cropSimln, "$..[?(@.Name=='Agronomy')].Specification", result="object")
      s <- gsub("ReplacementString", paste(Agron, collapse=","), s, fixed = T)
      setValue(cropSimln, "$..[?(@.Name=='Agronomy')].Specification", s)
  } else {
      delete.jsonManip(cropSimln, paste0("$..[?(@.Name=='Agronomy')]")) 
  }

  emergence <- experiment %>% 
    select(id, TOSDate, CropSown, EmergenceDate) %>%
    filter(complete.cases(.)) %>%
    mutate(csvLine = paste(id,format.Date(TOSDate + 1, "%Y-%m-%d"),
                           paste0("[", CropSown, "].Phenology.Emerging.DateToProgress=", 
                                  format.Date(EmergenceDate, "%Y-%m-%d")),
                           sep=",")) %>%
    pull(csvLine)
  
  if (length(emergence) > 0) {
    setValue(cropSimln, paste0("$..[?(@.Key=='TreatmentOperations')].Value"), 
             paste0("id,date,command\\n", paste0(emergence, collapse="\\n")))
  }
  
  setValue(cropSimln, "$..[?(@.Key=='SiteKey')].Value",  thisKey)
  setValue(cropSimln, "$..[?(@.Key=='ExpNo')].Value",  unique(experiment$ExpNo))
  setValue(cropSimln, "$..[?(@.Key=='TrialType')].Value",  unique(experiment$TrialType))
  setValue(cropSimln, "$..[?(@.Key=='EYear')].Value", unique(experiment$Year))
  setValue(cropSimln, "$..[?(@.Key=='State')].Value", unique(experiment$State))
  setValue(cropSimln, "$..[?(@.Key=='Site')].Value",  unique(experiment$SiteName))
  setValue(cropSimln, "$..[?(@.Key=='Crop')].Value", unique(experiment$Crop))
  
  # Remove other crops from simulation
    for (otherCrop in c("Chickpea", "Fababean", "Lentil", "Lupin")) {
       if (! otherCrop %in% thisCrop) {
          delete.jsonManip(cropSimln, paste0("$..[?(@.Name=='", otherCrop, "')]")) 
       }
    }

    # fix up report variables
    s <- getValue(cropSimln, "$..[?(@.Name=='HarvestReport')].VariableNames", result="object")
    cropVars <- list(
      "[Chickpea].SowingDate",
      "[Chickpea].SowingData.Population",
      "[Chickpea].SowingData.RowSpacing",
      "[Chickpea].Phenology.EmergenceDAS",
      "[Chickpea].Phenology.StartBuddingDAS",
      "[Chickpea].Phenology.StartFloweringDAS",
      "[Chickpea].Phenology.StartPoddingDAS",
      "[Chickpea].Phenology.MaturityDAS",
      "[Chickpea].Phenology.EarlyWaterStress",
      "[Chickpea].Phenology.FloweringWaterStress",
      "[Chickpea].Phenology.GrainFillingWaterStress",
      "[Chickpea].Grain.Wt",
      "[Chickpea].Grain.Size",
      "[Chickpea].AboveGround.Wt",
      "[Chickpea].Grain.HarvestIndex",
      "[Chickpea].Phenology.CurrentStageName",
      "[Chickpea].Phenology.EmergenceTt",
      "[Chickpea].Phenology.StartBuddingTt",
      "[Chickpea].Phenology.StartFloweringTt",
      "[Chickpea].Phenology.StartPoddingTt",
      "[Chickpea].Phenology.MaturityTt",
      "max of [Chickpea].Leaf.Canopy.LAI from [Chickpea].Sowing to [Chickpea].Harvesting as Chickpea.MaxLAI",
      "max of [Chickpea].Leaf.NodeNumber from [Chickpea].Sowing to [Chickpea].Harvesting as Chickpea.MaxNodeNumber",
      "max of [Chickpea].Leaf.BranchNumber from [Chickpea].Sowing to [Chickpea].Harvesting as Chickpea.MaxBranchNumber",
      "mean of [Chickpea].Leaf.Canopy.Fw from [Chickpea].Sowing to [Chickpea].Harvesting as Chickpea_AvWaterStress",
      "sum of [Irrigation].IrrigationApplied from [Chickpea].Sowing to [Chickpea].Harvesting as Chickpea_Irrigation",
      "sum of [Weather].Rain from [Chickpea].Sowing to [Chickpea].Harvesting as Chickpea_Rain",
      "first of [Manager].Script.PAW_800mm from [Chickpea].Sowing to [Clock].Today as Chickpea_WaterAtSowing",
      "last of [Manager].Script.PAW_800mm from [Chickpea].Sowing to [Clock].Today as Chickpea_WaterAtHarvest",
      "first of sum([Nutrient].NO3.kgha) from [Chickpea].Sowing to [Clock].Today as Chickpea_NO3AtSowing",
      "last of sum([Nutrient].NO3.kgha) from [Chickpea].Sowing to [Clock].Today as Chickpea_NO3AtHarvest",
      '[Manager].Script.Avg_Fw_Sow_to_Flw as Chickpea_Avg_Fw_Sow_to_Flw',
      '[Manager].Script.Avg_Fw_Flw_to_GF as Chickpea_Avg_Fw_Flw_to_GF',
      '[Manager].Script.Avg_Fw_GF_to_Mat as Chickpea_Avg_Fw_GF_to_Mat',
      '[Manager].Script.Avg_mint_Sow_to_Flw as Chickpea_Avg_mint_Sow_to_Flw',
      '[Manager].Script.Avg_mint_Flw_to_GF as Chickpea_Avg_mint_Flw_to_GF',
      '[Manager].Script.Avg_mint_GF_to_Mat as Chickpea_Avg_mint_GF_to_Mat',
      '[Manager].Script.Avg_maxt_Sow_to_Flw as Chickpea_Avg_maxt_Sow_to_Flw',
      '[Manager].Script.Avg_maxt_Flw_to_GF as Chickpea_Avg_maxt_Flw_to_GF',
      '[Manager].Script.Avg_maxt_GF_to_Mat as Chickpea_Avg_maxt_GF_to_Mat',
      '[Manager].Script.Tot_radn_Sow_to_Flw as Chickpea_Tot_radn_Sow_to_Flw',
      '[Manager].Script.Tot_radn_Flw_to_GF as Chickpea_Tot_radn_Flw_to_GF',
      '[Manager].Script.Tot_radn_GF_to_Mat as Chickpea_Tot_radn_GF_to_Mat',
      '[Manager].Script.Avg_vpd_Sow_to_Flw as Chickpea_Avg_vpd_Sow_to_Flw',
      '[Manager].Script.Avg_vpd_Flw_to_GF as Chickpea_Avg_vpd_Flw_to_GF',
      '[Manager].Script.Avg_vpd_GF_to_Mat as Chickpea_Avg_vpd_GF_to_Mat',
      '[Manager].Script.PTQ_Sow_to_Flw as Chickpea_PTQ_Sow_to_Flw',
      '[Manager].Script.PTQ_Flw_to_GF as Chickpea_PTQ_Flw_to_GF',
      '[Manager].Script.PTQ_GF_to_Mat as Chickpea_PTQ_GF_to_Mat'
      )
        
    s <- c(s, gsub("Chickpea",  thisCrop, cropVars, fixed = T))
    setValue(cropSimln, "$..[?(@.Name=='HarvestReport')]..VariableNames", s)

    # Canopy things
    s <- getValue(cropSimln, "$..[?(@.Name=='DailyReport')].VariableNames", result="object")
    cropVars <- list("[Chickpea].Phenology.CurrentPhaseName",
                     "[Chickpea].Phenology.ThermalTime",
                     "[Chickpea].Phenology.AccumulatedVernalisation.DailyVernalisation",
                     "[Chickpea].Phenology.AccumulatedTT",
                     "[Chickpea].Phenology.Photoperiod",
                     "[Chickpea].Phenology.AccumulatedVernalisation",
                     "[Chickpea].Phenology.VernalisationSaturation",
                     "[Chickpea].Phenology.EarlyWaterStress",
                     "[Chickpea].Phenology.FloweringWaterStress",
                     "[Chickpea].AboveGround.Wt",
                     "[Chickpea].AboveGroundDead.Wt",
                     "[Chickpea].RootUptakesArbitrator.WaterDemand.MM",
                     "[Chickpea].RootUptakesArbitrator.WaterSupply.MM",
                     "[Chickpea].Root.Network.Depth",
                     "[Chickpea].Phenology.RunningMeanMinTemp",
                     "[Chickpea].Phenology.PhotoperiodDelta",
                     "[Chickpea].Leaf.NodeNumber",
                     "[Chickpea].Leaf.BranchNumber",
                     "[Chickpea].Leaf.Canopy.SpecificArea",
                     "[Chickpea].Leaf.Canopy.LAI",
                     "[Chickpea].Leaf.Canopy.CoverGreen",
                     "[Chickpea].Leaf.Live.Wt",
                     "[Chickpea].Leaf.Dead.Wt",
                     "[Chickpea].Leaf.Wt",
                     "[Chickpea].Leaf.Canopy.Fw",
                     "[Chickpea].Leaf.NodeNumber",
                     "[Chickpea].Leaf.SpecificAreaTotal",
                     "[Chickpea].Root.Network.Depth",
                     "[Chickpea].Stem.Dead.Wt",
                     "[Chickpea].Stem.Wt",
                     "[Chickpea].Fruit.Wt",
                     "[Chickpea].Grain.Dead.Wt",
                     "[Chickpea].Grain.Wt",
                     "[Chickpea].Pod.Dead.Wt",
                     "[Chickpea].Pod.Wt",
                     "[Chickpea].Pod.Number",
                     "[Chickpea].Root.Wt",
                     "[Chickpea].Nodule.Dead.Wt",
                     "[Chickpea].Nodule.Wt")
    s <- c(s, gsub("Chickpea",  thisCrop, cropVars, fixed = T))
    setValue(cropSimln, "$..[?(@.Name=='DailyReport')]..VariableNames", s)

    # Save crop LLs in static table
    s <- getValue(cropSimln, "$..[?(@.Name=='Static')].VariableNames", result="object")
    cropVars <- list("[ChickpeaSoil].LL as Chickpea_CLL")
    s <- c(s, gsub("Chickpea",  thisCrop, cropVars, fixed = T))
    setValue(cropSimln, "$..[?(@.Name=='Static')].VariableNames", s)


    # See if we need remapped soil outputs
    if (getValue(cropSimln, "$..[?(@.Name=='OutputLayers')].Thickness") != "[]") {
       reportVars <- getValue(cropSimln, "$..[?(@.Name=='SoilReport')].VariableNames", result="object")
       reportVars <- gsub("[Soil].Water", "[Soil].OutputLayers" , reportVars, fixed = T)
       setValue(cropSimln, "$..[?(@.Name=='SoilReport')].VariableNames", reportVars)
       
       reportVars <- getValue(cropSimln, "$..[?(@.Name=='Static')].VariableNames", result="object")
       reportVars <- gsub("[Soil].Physical", "[Soil].OutputLayers" , reportVars, fixed = T)
       setValue(cropSimln, "$..[?(@.Name=='Static')].VariableNames", reportVars)
    }
    
    # met data from loggers / patch input files
    
    setValue(cropSimln, "$..[?(@.Name=='Weather')].FileName", paste0(unique(experiment$ExpNo), "_", unique(experiment$SiteName), ".met"))
    
    # Initial NO3, NH4 & Urea
    for (solute in c("NO3", "NH4", "Urea")) {
        cat(solute, "=", is.null(getValue(cropSimln, paste0("$..[?(@.Name=='", solute, "')].InitialValues"))), "\n")
        if (is.null(getValue(cropSimln, paste0("$..[?(@.Name=='", solute, "')].InitialValues")))) {
          thk <- getValue(cropSimln, paste0("$..[?(@.Name=='", solute, "')].Thickness"))
          setValue(cropSimln, paste0("$..[?(@.Name=='", solute, "')].InitialValues"), rep(0, length(thk)))
          notes <- c(notes, paste("No initial", solute, "specified, using 0"))
        } 
    }

    #management <- NaPA_Management %>% filter(SiteKey %in% as.character(unique(experiment$SiteKey)))
    SowingFert <- management %>% pull(NApplied_kgha)  %>% unique() 
      
    if (length(SowingFert) > 0 && !is.na(SowingFert)) {
       stopifnot(length(SowingFert) == 1)
       setValue(cropSimln, "$..[?(@.Key=='SowingFert')].Value", SowingFert)
    } else {
      notes <- c(notes, "No fertiliser/NApplied_kgha specified")
    }
    
    RowSpacing_cm <- management %>% pull(RowSpacing_cm)  %>% unique() 
    if (length(RowSpacing_cm) > 0 && !is.na(RowSpacing_cm)) {
      stopifnot(length(RowSpacing_cm) == 1)
      setValue(cropSimln, "$..[?(@.Key=='RowSpacing_mm')].Value", 10 * RowSpacing_cm)
    } else {
      notes <- c(notes, "No rowspacing specified")
    }

    Population <- management %>% pull(Population)  %>% unique() 
    if(length(Population) > 0 && is.finite(Population)) {
       stopifnot(length(Population) == 1)
       setValue(cropSimln, "$..[?(@.Key=='Population')].Value", Population)
       notes <- c(notes, paste0("Population is specified - ", Population, " ()"))
    } else {
      setValue(cropSimln, "$..[?(@.Key=='Population')].Value", 
               case_when(thisCrop == "Chickpea" ~ 25,
                         thisCrop == "Lentil" ~ 200,
                         thisCrop == "Fababean" ~ 20,
                         thisCrop == "Lupin" ~ 20,
                         thisCrop == "Canola" ~ 45))
      notes <- c(notes, "No population specified, using default table")
    }

    notes <- c(notes, "FIXME",
      "Emerged plant density ?",
      "Initial N")

    noteJS <- list(
        `$type` = "Models.Memo, Models",
        `Text` = paste(notes, collapse = "\r\n\r\n"),
        `Name` = "Translation Notes",
        `ResourceName` = NA,
        `Children` = list(),
        `Enabled` = TRUE,
        `ReadOnly` = FALSE
      )
    appendChild(cropSimln,  "$.Children", noteJS)

    appendChild(NaPA_baseSimulation, "$.Children", cropSimln)
    nSims <- nSims + length(Waters) * length(Varieties) *  nrow(TOSInfo)

  return(nSims)
}


# Soils
# newSoil (a json object) is a virgin apsoil soil, and modified in place.
fixupSoil <- function (experiment, cropSimln, newSoil, thisKey) {
  thisExpNo <- unique(experiment$ExpNo)
  stopifnot(length(thisExpNo)==1)
  notes <- list()
  thisCrop <- unique(experiment$Crop)  

  setValue(newSoil, "$.Name", "Soil")
  
  # Physical 
  old <-list()
  for (v in c("Thickness", "BD", "AirDry", "LL15", "DUL", "SAT")) {
    old[[v]]<- unlist(getValue(newSoil, paste0("$..[?(@.Name=='Physical')].", v), result="object"))
    old[[paste0(v, ".m")]]<- unlist(getValue(newSoil, paste0("$..[?(@.Name=='Physical')].", v, "Metadata"), result="object"))
  }
  old$dlayer <- cumsum(old$Thickness)
  old$midPoint_cm <- 0.1 * (old$dlayer - old$Thickness * 0.5)
  old <- as.data.frame(old)
  
  sc <- NaPA_SoilCharacterisation %>% filter(ExpNo == thisExpNo)
  DB <- sc %>% 
    mutate(Thickness = 10 * Thickness_cm) %>%  arrange(LayerNo)  # Convert cm->mm
  DB$dlayer <- cumsum(DB$Thickness)
  DB <- DB %>% filter(dlayer <= 2000)
  
  doRemapOutput <- FALSE  
  if (!isTRUE(all.equal(DB$Thickness, old$Thickness))) { 
    doRemapOutput <- TRUE
    notes <- c(notes, 
      paste("Soil Characterisation DB layers (",paste(DB$Thickness, collapse=", ") ,
            ") are not the same as soil.apsim (",paste(old$Thickness, collapse=", "),") layers"))
    #appendChild(newSoil,  "$.Children", 
    #            jsonManip(paste0('{
    #  "$type": "Models.Soils.OutputLayers, Models",
    #  "Thickness": [', paste(DB$Thickness, collapse=", "), '],
    #  "Name": "OutputLayers",
    #  "ResourceName": null,
    #  "Children": [],
    #  "Enabled": true,
    #  "ReadOnly": false}')))
    #cat(paste(thisExpNo, " - Soil Characterisation DB layers (",paste(DB$Thickness, collapse=", ") ,
    #      ") are not the same as soil.apsim (",paste(old$Thickness, collapse=", "),") layers\n"))

  }
    
  DB$BD <- sc$BD_g.cc[1:nrow(DB)]
  sc$SAT_mm.mm <- sc$Sat_mm.mm
  for (v in c("AirDry", "LL15", "DUL", "SAT")) {
    stopifnot (!is.null(sc[[paste0(v,"_mm.mm")]])) 
    DB[[v]] <- sc[[paste0(v,"_mm.mm")]] [1:nrow(DB)]
    DB[[paste0(v, ".m")]] <- rep("Field measured (NaPA)", nrow(DB))
    missing <- which(is.na(DB[[v]]))
    if (length(missing) > 0) {
      fn <- approxfun(old$dlayer, old[[v]], rule=2)
      DB[[v]][missing] <- fn(DB$dlayer[missing])
      DB[[paste0(v, ".m")]][missing] <- "Interpolated from defaults"
    }
  }
  
  for (i in 1:length(old$Thickness)) {
    if (old[["SAT"]][i] <  old[["DUL"]][i]) {
      notes <- c(notes, paste("SAT < DUL in layer ", i))
    }
    if (old[["DUL"]][i] <  old[["LL15"]][i]) {
      notes <- c(notes, paste("DUL < LL15 in layer ", i))
    }
    if (old[["AirDry"]][i] >  old[["LL15"]][i]) {
      notes <- c(notes, paste("LL15 < AD in layer ", i))
    }
  }
  
  # soil/Crop 
  cll <- unlist(getValue(newSoil, paste0("$..[?(@.Name=='", thisCrop, "Soil')].LL"), result="object"))
    
  # Ugh. test if we can use another soilcrop      
  if (is.null(cll)) {
    for (subsCrop in c("Chickpea", "Wheat")) {
        #notes <- c(notes, paste("No",tolower(thisCrop),"soilcrop data, trying", subsCrop))
        cp <- getValue(newSoil, paste0("$..[?(@.Name=='", subsCrop, "Soil')]"), result="js")
        cll <- unlist(getValue(cp, paste0("$.LL"), result="object"))
        if (!is.null(cll)) {
          notes <- c(notes, paste("fudging ", thisCrop, "soil from ", subsCrop))        
          #cat("fudging ", crop, "soil from ", subsCrop, "\n")     
          setValue(cp, "Name", paste0(thisCrop, "Soil"))
          appendChild(newSoil,  "$..[?(@.Name=='Physical')].Children", cp)
          break
        }
     } 
  }
  cll <- unlist(getValue(newSoil, paste0("$..[?(@.Name=='", thisCrop, "Soil')].LL"), result="object"))
  for (i in 1:length(old$Thickness)) {
    if (cll[i] <  old[["AirDry"]][i]) {
       notes <- c(notes, paste("CLL < AD in layer ", i))
    }
    if (cll[i] >  old[["DUL"]][i]) {
      notes <- c(notes, paste("CLL > DUL in layer ", i))
    }
  }
  
  # From https://www.apsim.info/wp-content/uploads/2019/10/Parameters-for-soil-water-Ver24.pdf, page 18
  df.kl <- bind_rows(
    data.frame(crop= "Chickpea",
               midpoint = c(75, 225, 450, 750, 1050, 1350, 1650),
               kl = c(0.06, 0.06, 0.06, 0.04, 0.04, 0.0, 0.0)),
    data.frame(crop= "Lentil",
               midpoint = c(75, 225, 450, 750, 1050, 1350, 1650),
               kl = c(0.06, 0.06, 0.06, 0.04, 0.04, 0.0, 0.0)),
    data.frame(crop= "Lupin",
               midpoint = c(75, 225, 450, 750, 1050, 1350, 1650),
               kl = c(0.06, 0.06, 0.06, 0.04, 0.04, 0.02, 0.01)),
    data.frame(crop= "Fababean",
               midpoint = c(75, 225, 450, 750, 1050, 1350, 1650),
               kl = c(0.08, 0.08, 0.08, 0.08, 0.06, 0.04, 0.03)))
  old$midPoint <- (old$dlayer - old$Thickness * 0.5)
  newkl <- approx(df.kl %>% filter(crop == thisCrop) %>% pull(midpoint), 
                  df.kl %>% filter(crop == thisCrop) %>% pull(kl),
                  old$midPoint,rule = 2)$y
  setValue(newSoil, paste0("$..[?(@.Name=='", thisCrop, "Soil')].KL"), newkl)
  
  # remove unused crops
  soilCrops <-unlist(lapply(getValue(newSoil, paste0("$..[?(@.Name=='Physical')].Children"), result="object"), 
                            function(x) { x[["Name"]] }))
  
  for (crop in setdiff(gsub("Soil", "", soilCrops, fixed=T) , thisCrop)) {
    if (length(getValue(newSoil, paste0("$..[?(@.Name=='", crop, "Soil')]"), result="object")) > 0) {
      delete.jsonManip(newSoil, paste0("$..[?(@.Name=='", crop, "Soil')]"))
    }
  }
  
  # Determine ISW
  SoilWater<- NaPA_SoilWater %>%
    filter(ExpNo %in% as.character(unique(experiment$ExpNo)),
           EventName == "PreSowing") %>%
    mutate(TOS = paste0("TOS", `Design::TOS`),
           Vol_mm.mm = suppressWarnings(as.numeric(Vol_mm.mm))) %>%
    select(PlotNo, TOS, SampleDate, LayerNo, CoreNo, midPoint_cm, Vol_mm.mm) %>%
    merge(experiment %>% select(TOS, TOSDate) %>% unique(), by="TOS") %>%
    mutate(daysFromSowing = as.numeric(as.Date(SampleDate) - TOSDate)) %>%
    group_by(TOS) %>%
    filter(daysFromSowing == suppressWarnings(min(daysFromSowing, na.rm = T))) %>%
    ungroup()
    notes <- c(notes,  
       SoilWater %>% select(TOS, daysFromSowing) %>% unique() %>% 
       mutate(note = paste("Initial Soil water for", TOS, "is", daysFromSowing, "days after sowing ")) %>%
       pull(note))

  # Assume DUL if missing (default)
  setValue(newSoil, "$..[?(@.Name=='Water')].Thickness", 
           unlist(getValue(newSoil, "$..[?(@.Name=='Physical')].Thickness", result="object"))) 

  setValue(newSoil, "$..[?(@.Name=='Water')].InitialValues", 
           unlist(getValue(newSoil, "$..[?(@.Name=='Physical')].DUL", result="object")))  
  
  if (nrow(SoilWater) > 0 & nrow(DB) > 0) {
    ISW <- SoilWater %>%
      merge(as.data.frame(DB) %>% select(LayerNo, Thickness, SAT, DUL, LL15, AirDry), by="LayerNo") %>%  # add in BD
      arrange(PlotNo, CoreNo, LayerNo) %>%
      mutate(sw.raw = Vol_mm.mm) %>%
      select(PlotNo, CoreNo, TOS, SampleDate, LayerNo, Thickness, midPoint_cm, SAT, DUL, LL15, AirDry, sw.raw) %>%
      unique() %>%
      group_by(PlotNo, CoreNo) %>%
      arrange(LayerNo) %>%
      ungroup()
    
    stopifnot(!any(is.na(ISW$midPoint_cm)))
    
    if (any(is.na(ISW$sw.raw))) {
      notes <- c(notes, paste0("** ISW is NA in ", sum(is.na(ISW$sw.raw)), " samples\n")) #fixme
    }
    
    # Fix up cores with missing layers (wont work at ends)
    for (bad in which(is.na(ISW$sw.raw))) {
      adj <- which(ISW$SampleDate == ISW$SampleDate[bad] & ISW$PlotNo == ISW$PlotNo[bad] & ISW$LayerNo == ISW$LayerNo[bad] - 1,
                   ISW$SampleDate == ISW$SampleDate[bad] & ISW$PlotNo == ISW$PlotNo[bad] & ISW$LayerNo == ISW$LayerNo[bad] + 1)
      ISW$sw.raw[bad] <- mean(ISW$sw.raw[adj], na.rm=T)
    }

    ISW$sw <- ISW$sw.raw

    # Add ISW to TOS factor
    if (length(unique(ISW$SampleDate)) >= 1) {
      for(TOSlvl in unique(ISW$TOS)) {
        ISW.mean <- ISW %>% 
          filter(TOS == TOSlvl) %>%
          group_by(LayerNo) %>%
          summarise(sw = mean(sw, na.rm = T),
                    midPoint_cm = unique(midPoint_cm),
                    SampleDate = unique(SampleDate),
                    .groups="drop_last")
        if(nrow(ISW.mean) > 1) {
          ISW.apsim <-ISW.mean %>%
             reframe(
               sw = approx(midPoint_cm, sw,  old$midPoint_cm, rule = 2)$y,
               midpoint_cm = old$midPoint_cm, 
               LayerNo = seq(1,length(old$midPoint_cm)))
          
          # Limit to ad/sat
          ISW.apsim$sw <- pmin(old$SAT, pmax(old$AirDry, ISW.apsim$sw))
          #ISW$sw <- ISW$sw.raw
          
          setValue(cropSimln, paste0("$..[?(@.Name=='", TOSlvl, "')].Specifications[5]"), 
                   paste0("// ISW is mean of all samples taken on ", unique(ISW.mean$SampleDate)))
          setValue(cropSimln, paste0("$..[?(@.Name=='", TOSlvl, "')].Specifications[6]"), 
                   paste0("[Soil].Water.InitialValues = ", paste(ISW.apsim$sw, collapse=","), " "))
        } else {
          notes <- c(notes, paste0("Missing initial soil water @", TOSlvl, ", using DUL"))
          setValue(cropSimln, paste0("$..[?(@.Name=='", TOSlvl, "')].Specifications[5]"), 
                   paste0("// Missing initial soil water, using DUL"))
          setValue(cropSimln, paste0("$..[?(@.Name=='", TOSlvl, "')].Specifications[6]"), 
                   paste0("[Soil].Water.InitialValues = ", paste(old$DUL, collapse=","), " "))
          
        }
        
      }
    }
  }  else {
    notes <- c(notes, "Missing initial soil water, using DUL")
  }
  
  setValue(cropSimln, "$..[?(@.Name=='Soil')]", newSoil)
  return(notes)
}


# Copy from remote
getmet <- function( experiment, keys ){
  fileName <- paste0(unique(keys$ExpNo), "_", unique(experiment$SiteName),'.met')
  if (fileName== "2022019_Gatton.met") {fileName <- "2022001_Gatton.met"} #fixme
  if (fileName== "2023036_Gatton.met") {fileName <- "2023022_Gatton.met"}
  if (fileName== "2024041_Greenethorpe.met") {fileName <- "2024044_Douglas.met"}
  if (T) {#!file.exists(fileName)) {
    src <- paste0(DBDir, '/LocalWeather/', fileName)
    # Read met file, save header    
    inHeader <- T
    lines<- readLines(src, 50, warn=F)
    lc = 1
    while (inHeader) {
      line <- sub('^\\[.*', '', lines[lc])         ;# zap comments
      line <- sub('^!.*', '', line)         ;# zap comments
      line <- sub('[[:space:]]+$', '', line)     ;# and trailing spaces again
      if (line != "") {
        nv <- unlist(strsplit(line, "=", fixed=T))
        if (length(nv) == 2) {
          #name<- sub('[[:space:]]+$', '', nv[1])
          #value<- nv[2]  ;# should zap units sometime
          #attrs[[name]] <- value
        } else {
          # must be the name line
          mynames<-unlist(strsplit(lines[lc], " +"))
          myunits<-unlist(strsplit(lines[lc+1], " +"))
          inHeader<-F
        }
      }
      lc<-lc+1
    }

    cat(fileName, "\n")
    outFileName <- paste0(unique(keys$ExpNo), "_", unique(experiment$SiteName),'.met')
    cat(paste(lines[1:lc], collapse = "\n"), file = outFileName)
    cat("\n", file = outFileName, append=T)
    df.met <- read.table(src, header=F, skip=lc, col.names=mynames) %>%
      mutate(Date = as.Date(paste(year, day), format = "%Y %j")) %>%
      filter(Date > min(experiment$TOS1) - duration(3, unit="days"),
             Date < min(experiment$TOS1) + duration(10, unit="months")) %>%
      select(-Date)
    write.table(df.met, file = outFileName, append = T, col.names = F, row.names = F, quote = F)
  }
}

layerDepth2midpoint <- function(x) {
  a <- as.numeric(map(strsplit(x, "-", fixed=T), 1))
  b <- as.numeric(map(strsplit(x, "-", fixed=T), 2))
  return(a + (b - a) / 2)
}

read_xlsx(paste0(DBDir, 'Database/NaPA_Experiment.xlsx')) %>% 
  group_by(ExpNo) %>%
  group_map(getmet) 

NaPA_SoilCharacterisation <- read_xlsx(paste0(DBDir, 'Database/NaPA_SoilCharacterisation.xlsx'))  %>%
  mutate(midPoint_cm = layerDepth2midpoint(LayerDepth_cm)) 

# fixme Use one of these
if (TRUE) {
  Irr.Raw <- read_xlsx(paste0(DBDir, 'Database/NaPA_Irrigation.xlsx'),
                       col_types=c("text", "text", "text", "numeric", "numeric", "text",
                                   "text","text","text", 
                                  "numeric", "date", "text")) %>%
    filter(!is.na(Irrig1_yyyy_mm_dd)) %>%
    separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove =F) %>%
    mutate(ExpNo = as.numeric(ExpNo),
           PlotNo = as.numeric(PlotNo),
           TOS = paste0("TOS", `Design::TOS`),
           WaterTrt = ifelse(is.na(`Design::WaterTrt`), "None", `Design::WaterTrt`),
           Variety = ifelse(is.na(`Design::Variety`), "None", `Design::Variety`),
           #Date = as.Date(as.numeric(Irrig1_yyyy_mm_dd), origin = "1899-12-30"),
           Date = as.Date(Irrig1_yyyy_mm_dd, format = "%Y-%m-%d"), 
           Amount = as.numeric(Irrig1Amount_mm),
           CropSown = ifelse(Crop=="Mixed", MixedCropType, Crop),
           CropSown = ifelse(CropSown %in% c("Desi", "Kabuli"), "Chickpea", CropSown),
           SiteKey = paste(Year, State, SiteName, CropSown, TrialType, sep = "_"),
           Crop = CropSown,
           id = tolower(paste(SiteKey, TOS, Variety, WaterTrt, sep = "_")),)
  
  Irr.Schedule <- Irr.Raw %>% 
    group_by(SiteKey, WaterTrt ) %>%
    select(SiteKey, WaterTrt, Date, Amount) %>%
    filter(!is.na(Date), !is.na(Amount)) %>%
    unique()

}

if (FALSE) {
  Irr.Raw <- read_xlsx(paste0(".", '/NaPA_Irrigations_AllSites.xlsx'),
                      col_types=c("numeric", "text","numeric", "text", "text", "text",
                                  rep(c("text", "text"), 12),
                                  "numeric", "text")) %>%
  mutate(TOS = paste0("TOS", TOS)) %>%
  separate(`SiteKey`, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove =F) %>%
  mutate(WaterTrt = ifelse(is.na(WaterTrt), "None", WaterTrt),
         Variety = ifelse(is.na(Variety), "None", Variety),
         CropSown = ifelse(Crop=="Mixed", MixedCropType, Crop),
         CropSown = ifelse(CropSown %in% c("Desi", "Kabuli"), "Chickpea", CropSown),
         SiteKey = paste(Year, State, SiteName, CropSown, TrialType, sep = "_"),
         Crop = CropSown,
         id = tolower(paste(SiteKey, TOS, Variety, WaterTrt, sep = "_"))) 

  Irr.Comments <- Irr.Raw %>% 
    group_by(SiteKey, WaterTrt) %>%
    summarise(Comments = paste(na.omit(unique(Comments)), collapse='\n'), .groups = "drop_last") %>%
    filter(Comments != "")

   Irr.Schedule <- data.frame()
   for(e in 1:12) {
     x <- Irr.Raw %>% 
      group_by(SiteKey, WaterTrt) %>%
      select(SiteKey, WaterTrt, paste0("Irrigation_", e, "_Date"), paste0("Irrigation_", e, "_Amount_mm")) %>%
      unique()
    
      names(x) <- c("SiteKey", "WaterTrt", "Date", "Amount")
      
    x<- x %>% 
      mutate(Date = ifelse(grepl("/", Date, fixed=T),
                          as.Date(Date, format="%d/%m/%Y"),
                          as.Date(as.numeric(Date), origin="1899-12-30")),
             Amount = as.numeric(gsub("mm","", Amount))) %>%
      filter(!is.na(Date), !is.na(Amount))
    class(x$Date) <- "Date"
    Irr.Schedule <- bind_rows(Irr.Schedule, x) 
  }
}

Irr.Schedule <- bind_rows(Irr.Schedule, 
                          read.csv("Rainout.csv") %>%
                            mutate(Date = as.Date(Date, format="%d/%m/%Y")))

# Convert/import the classic soils
if (file.exists("NAPA_soils.apsim")) {file.remove("NAPA_soils.apsim")}
if (file.exists("NAPA_soils.apsimx")) {file.remove("NAPA_soils.apsimx")}
file.copy(paste0(DBDir, "soils/NAPA_soils.apsim"), "NAPA_soils.apsim")
system2("/home/uqpdevo1/src/ApsimXNaPA/bin/Debug/net10.0/apsim", 
        c("import", "NAPA_soils.apsim"), stdout="", stderr=NULL)


# Find the experiments from design
experiments <- read_xlsx(paste0(DBDir, 'Database/NaPA_Design.xlsx'), guess_max = 5000) %>%
  rowwise() %>%
  mutate(TOSDate = as.Date(TOSDate, format="%d/%m/%Y"),
         TOSDate = case_when(is.na(TOSDate) ~ as.Date(TOSDateJw), T ~ TOSDate), ## FIXME
         TOS = paste0("TOS", TOS),
         AgronomyTrt = case_when(is.na(AgronomyTrt) ~ "None", T ~ AgronomyTrt)) %>%
  separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove = T) %>%
  mutate(WaterTrt = ifelse(is.na(WaterTrt), "None", WaterTrt),
         Variety = ifelse(is.na(Variety), "None", Variety),
         CropSown = ifelse(Crop=="Mixed", MixedCropType, Crop),
         CropSown = ifelse(CropSown %in% c("Desi", "Kabuli"), "Chickpea", CropSown),
         SiteKey = paste(Year, State, SiteName, CropSown, TrialType, sep = "_"),
         Crop = CropSown,
         id = ifelse(AgronomyTrt == "None", 
                     tolower(paste(Year, State, SiteName, Crop, TrialType, TOS, Variety, WaterTrt, sep = "_")),
                     tolower(paste(Year, State, SiteName, Crop, TrialType, TOS, Variety, WaterTrt, AgronomyTrt, sep = "_"))))  %>%
  merge(read_xlsx(path=paste0(DBDir, 'Database/PhenologySummaryStage.xlsx')) %>%
          mutate(TOS=paste0("TOS", TOS),
                 AgronomyTrt = ifelse(AgronomyTrt == "blank", "", AgronomyTrt),
                 SiteKey = paste(Year, State, Location, Crop, Exp, sep = "_"),
                 id = tolower(paste(SiteKey, TOS, Variety, WaterTrt, sep = "_")),
                 id = ifelse(AgronomyTrt == "", id, tolower(paste(id, "_", AgronomyTrt))),
                 EmergenceDate = as.Date(SampleDate_Emergence)) %>%
          select(id, EmergenceDate),
          by="id")
        
  
experiments$`Experiments::SiteKey` <- NULL
experiments$RowSpacing_cm <- NULL

NaPA_SoilWater<-read_xlsx(paste0(DBDir, 'Database/NaPA_Mod_SoilWater.xlsx'), guess_max = 50000) %>%
  merge(experiments %>% select(ExpNo, PlotNo, id) %>% unique())  %>%
  mutate(midPoint_cm = layerDepth2midpoint(LayerDepth_cm)) 

#NaPA_SoilN<-read_xlsx(paste0(DBDir, 'Database/NaPA_SoilNitrogen.xlsx'), guess_max = 50000) %>%
#  merge(experiments %>% select(ExpNo, PlotNo, id) %>% unique())

#NaPA_Partitioning<-read_xlsx(paste0(DBDir, 'Database/NaPA_Partitioning.xlsx'), guess_max = 50000) %>%
#  merge(experiments %>% select(ExpNo, PlotNo, id) %>% unique())

NaPA_Management <-read_xlsx(paste0(DBDir, 'Database/NaPA_Mod_Management.xlsx'), guess_max = 50000) %>%
  separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove = T) %>%
  mutate(WaterTrt = `Design::WaterTrt`,
         Variety = `Design::Variety`,
         #TOSDate = as.Date(`Design::TOSDate`, format="%d/%m/%Y"),
         #TOSDate = case_when(is.na(TOSDate) ~ as.Date(TOSDateJw), T ~ TOSDate), ## FIXME
         TOS = paste0("TOS", `Design::TOS`),
         RowSpacing_cm = `Design::RowSpacing_cm`,
         CropSown = `Design::CropType`,
         #CropSown = ifelse(`Design::CropType`=="Mixed", MixedCropType, `Design::CropType`),
         #CropSown = ifelse(CropSown %in% c("Desi", "Kabuli"), "Chickpea", CropSown),
         SiteKey = paste(Year, State, SiteName, CropSown, TrialType, sep = "_"),
         Crop = CropSown,
#         id = ifelse(AgronomyTrt == "None", 
#                     tolower(paste(Year, State, SiteName, Crop, TrialType, TOS, Variety, WaterTrt, sep = "_")),
#                     tolower(paste(Year, State, SiteName, Crop, TrialType, TOS, Variety, WaterTrt, AgronomyTrt, sep = "_")))
         id = ifelse(is.na(`Design::AgronomyTrt`), 
                     tolower(paste(SiteKey, paste0("TOS", `Design::TOS`), `Design::Variety`, `Design::WaterTrt`, sep = "_")),
                     tolower(paste(SiteKey, paste0("TOS", `Design::TOS`), `Design::Variety`, `Design::WaterTrt`, `Design::AgronomyTrt`, sep = "_"))),
         Population = NA) %>%
  select(ExpNo, SiteKey, id, WaterTrt, Crop, Variety, TOS, Population, RowSpacing_cm, SowingDepth_mm, NApplied_kgha, Comments) %>%
  unique() 

reset.jsonManip(v8ctx)
NaPA_Soils <- jsonManip("NAPA_soils.apsimx")
NaPA_baseSimulation <- jsonManip("base.apsimx")


#keys <- list(SiteKey = "2022_Qld_Gatton_Chickpea_Detailed")
#experiments <- experiments %>% filter(SiteKey %in% keys$SiteKey)
#experiments <- experiments %>% filter(Crop == "Lentil" | MixedCropType == "Lentil"
                                      #ExpNo != 2023035 # Missing CLL
#                                      ) 
#experiments <- experiments %>% filter(ExpNo == 2023027)
experiments <- experiments %>% filter(Crop == "Chickpea"  & 
                                       TrialType == "Detailed" & 
                                        !(SiteName %in% c("Emerald", "Warra")) &
                                        (Variety == "CBA_Captain" | Variety == "PBA_Drummond" |
                                        Variety == "PBA_HatTrick" | Variety ==   "PBA_Striker"))
# experiments <- experiments %>% filter(Crop == "Fababean")

#experiments <- experiments %>%
#  filter(Crop != "Canola",
#         Crop == "Chickpea"
#         TrialType == "Detailed"
#  )

numSimulations <- experiments %>% 
  group_by(SiteKey) %>%
  group_map(doit) 

s <- getValue(NaPA_baseSimulation, "$..[?(@.Name=='Graphs')]", result="object")
for (crop in c("Lentil", "Fababean", "Lupin")) { # "Chickpea"
  if (crop %in% experiments$Crop) {
    # fixme
    # clone
    # Change [X,Y]FieldName
  }
}

delete.jsonManip(NaPA_baseSimulation, "$..[?(@.Name=='base sitename')]") 
writeLines(getValue(NaPA_baseSimulation, "", result="string"), "NaPA.apsimx")

cat (sum(unlist(numSimulations)), "simulations\n")


# Tests

#keys <- list(SiteKey = "2022_NSW_WaggaWagga_Chickpea_Detailed")
#keys <- list(SiteKey = "2022_NSW_Methul_Lentil_Satellite")
#keys <- list(SiteKey = "2024_NSW_Greenethorpe_Mixed_Detailed")
#keys <- list(SiteKey = "2022_Qld_Emerald_Chickpea_Satellite")
#keys <- list(SiteKey = "2022_Qld_Gatton_Chickpea_Detailed")
#keys <- list(SiteKey = "2022_NSW_RankinsSprings_Lentil_Satellite")
#keys <- list(SiteKey = "2022_Vic_Kalkee_Chickpea_Detailed")
#keys <- list(SiteKey = "2022_NSW_WaggaWagga_Lentil_Detailed")

#experiment <- experiments %>% filter(SiteKey==keys$SiteKey) 
#doit(experiment, keys)

#writeLines(getValue(NaPA_baseSimulation, ""), "junk.apsimx")

#key<- list(SiteName = unique(experiment$SiteName), TrialType = unique(experiment$TrialType))
#key<- list(SiteName = "Deepdale", TrialType = "Satellite")
#key<- list(SiteName = "Warnertown", TrialType = "Satellite")
#experiment <- experiments %>% filter(ExpNo==2022014) 
#keys<- list(SiteKey = "2024_NSW_Greenethorpe_Mixed_NFix")
#experiment <- experiments %>% filter(SiteKey == keys$SiteKey)
