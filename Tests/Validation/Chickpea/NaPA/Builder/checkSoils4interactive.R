rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")


library(tidyr)
library(dplyr)
library(purrr)
library(stringr)
library(readxl)
library(ggplot2)
library(ggiraph)
library(shiny)
library(shinydashboard)

DBDir <- "~/Dropbox/NAPA_Clone/"


library(jsonStrings)
options("jsonStrings.prettyPrint" = TRUE)
source("jsonV8.R")

if (file.exists("checkSoils4interactive.RData")) {
    load("checkSoils4interactive.RData")  
} else {
  # Find the experiments from design (all plots)
  NaPA_Design <- read_xlsx(paste0(DBDir, 'Database/NaPA_Design.xlsx'), guess_max = 5000) %>%
    rowwise() %>%
    mutate(TOSDate = as.Date(TOSDate, format="%d/%m/%Y"),
           TOS = paste0("TOS", TOS)) %>%
    separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove =F) %>%
    mutate(WaterTrt = ifelse(is.na(WaterTrt), "None", WaterTrt),
           Variety = ifelse(is.na(Variety), "None", Variety),
           id = ifelse(is.na(AgronomyTrt), 
                       tolower(paste(`Experiments::SiteKey`, TOS, Variety, WaterTrt, sep = "_")),
                       tolower(paste(`Experiments::SiteKey`, TOS, Variety, WaterTrt, AgronomyTrt, sep = "_"))),
           SiteKey = `Experiments::SiteKey`)  %>%
    select(-c(PlotType, PairPlotNo, BlockNo, NBlockNo, 
              CropBlockNo, MainPlotNo, SubPlotNo, SubSubPlotNo, 
              IrrigationBlockNo, PlotPosition, DuplicateNo, FieldColNo, FieldRowNo, ExpColNo, ExpRowNo, 
              WalkingOrderNo,BarcodeCalc) ) %>%
    unique()
  
  NaPA_SoilWater<-read_xlsx(paste0(DBDir, 'Database/NaPA_SoilWater.xlsx'), guess_max = 50000)  %>%
    merge(NaPA_Design %>% select(ExpNo, PlotNo, id) %>% unique()) %>%
    mutate(TOS = paste0("TOS", `Design::TOS`)) %>%
    merge(NaPA_Design %>% select(ExpNo, TOS, TOSDate) %>% unique())
  
  NaPA_SoilCharacterisation <- read_xlsx(paste0(DBDir, 'Database/NaPA_SoilCharacterisation.xlsx'))  %>% 
    group_by(`Experiments::SiteKey`) %>%
    arrange(LayerNo) %>%
    separate(LayerDepth_cm, c("junk", "dlayer.cm"), "-",remove = F) %>%
    mutate(dLayer.mm = -1 * as.numeric(dlayer.cm) * 10)
  
  NaPA_SoilCharacterisation <- NaPA_SoilCharacterisation %>% 
    filter(!(`Experiments::SiteKey` == "2022_NSW_RankinsSprings_Lentil_Satellite" &
               LayerNo > 6))
  save(list=ls(), file = "checkSoils4interactive.RData")  
} 

doit<- function(sampleKey, correction)  {
  #sampleKey <- sample(unique(NaPA_SoilCharacterisation$`Experiments::SiteKey`),1)
  soilChr <- NaPA_SoilCharacterisation %>% filter(`Experiments::SiteKey` == sampleKey)
  
  res <- list()
  res [["key"]] <- sampleKey
  res [["msg"]] <- ""
  
  if (nrow(soilChr) == 0) {
    cat("Missing \"", sampleKey, "\"\n")
  } else {
    res[["characterisation"]] <- rbind(
           data.frame(what="AD",
                setNames(soilChr %>% ungroup() %>% 
                          select(dLayer.mm, AirDry_mm.mm), 
                       c("depth", "value"))) %>% unique(),
           data.frame(what="LL15",
                setNames(soilChr %>% ungroup() %>% 
                           select(dLayer.mm, LL15_mm.mm), 
                       c("depth", "value"))) %>% unique(),
           data.frame(what="DUL",
                      setNames(soilChr %>% ungroup() %>% 
                           select(dLayer.mm, DUL_mm.mm), 
                      c("depth", "value"))) %>% unique(),
           data.frame(what="SAT",
                      setNames(soilChr %>% ungroup() %>% 
                           select(dLayer.mm, Sat_mm.mm), 
                      c("depth", "value"))) %>% unique(),
           data.frame(what="BD",
                      setNames(soilChr %>% ungroup() %>% 
                                 select(dLayer.mm, BD_g.cc), 
                               c("depth", "value"))) %>% unique()) %>%
    mutate(dLayer.mm= -1 * depth) %>%
    filter(complete.cases(.))
    
  if (nrow(soilChr) > 0 && correction != "Raw") {
      res <- correctChr(res, correction)
  }
    
  res[["obs"]] <- NaPA_SoilWater  %>%
    filter(`Experiments::SiteKey` == sampleKey) %>%
    merge(soilChr %>% ungroup() %>% select(LayerNo, Thickness_cm, BD_g.cc)) %>%
    group_by(PlotNo, SampleDate) %>% arrange(LayerNo) %>%
    separate(LayerDepth_cm, c("junk", "dlayer.cm"), "-",remove = F) %>%
    mutate(sw =  BD_g.cc * (WetWt_g - DryWt_g)/DryWt_g,
           dLayer.mm = -1 * as.numeric(dlayer.cm) * 10) %>%
    filter(!is.na(sw))

  if (nrow(res[["obs"]]) == 0) {
    bigList[["msg"]] <- paste0(bigList [["msg"]], "No NaPA soil observations<br/>")
  } else if (nrow(res[["obs"]]) > 0 && correction != "Raw") {
    res <- correctObsns(res, correction)
  }
  
  res[["tmean"]] <- res[["obs"]] %>%
    mutate(daysFromSowing = abs(as.Date(SampleDate) - as.Date(TOSDate, format="%d/%m/%Y"))) %>%
    filter(daysFromSowing == suppressWarnings(min(daysFromSowing, na.rm = T))) %>%
    group_by(id, LayerNo) %>%
    reframe(sw = mean(sw, na.rm = T),
            dLayer.mm = unique(dLayer.mm))

  res[["tosmean"]] <- res[["obs"]] %>%
    mutate(daysFromSowing = abs(as.Date(SampleDate) - as.Date(TOSDate, format="%d/%m/%Y"))) %>%
    filter(daysFromSowing == suppressWarnings(min(daysFromSowing, na.rm = T))) %>%
    group_by(TOS, LayerNo) %>%
    reframe(sw = mean(sw, na.rm = T),
            dLayer.mm = unique(dLayer.mm))
  }
  
  return(res)
}

correctChr <- function (bigList, type="Corrected") {
    SiteName <- NaPA_Design %>% filter(SiteKey == bigList[["key"]]) %>% pull(SiteName) %>% unique()
    reset.jsonManip(v8ctx)
    simln <- jsonManip("NAPA_soils.apsimx")
    apsoilJS <- getValue(simln, paste0("$..[?(@.$type=='Models.Soils.Soil, Models' && @.Name=='", SiteName, "')]"), result="js")

    # Physical from apsoil
    apsoil <-list()
    for (v in c("Thickness", "BD", "AirDry", "LL15", "DUL", "SAT")) {
      apsoil[[v]]<- unlist(getValue(apsoilJS, paste0("$..[?(@.Name=='Physical')].", v), result="object"))
      apsoil[[paste0(v, ".m")]]<- unlist(getValue(apsoilJS, paste0("$..[?(@.Name=='Physical')].", v, "Metadata"), result="object"))
    }
    apsoil$dlayer <- cumsum(apsoil$Thickness)
    
    NaPA <- bigList[["characterisation"]] %>% 
      pivot_wider(names_from = what,values_from = value) %>%
      mutate(dlayer = -1 * depth,
             Thickness = -1 * c(depth[1], depth[-1] - depth[-1*length(depth)]))
    
    if (nrow(NaPA) == 0) {
      new <- as.data.frame(apsoil) %>% 
        mutate(depth = -1 * dlayer) %>%
        rename(AD = AirDry)
      bigList [["msg"]] <- paste0(bigList [["msg"]], "No NaPA data<br/>")
    } else {
      new <- NaPA %>% select(depth, dlayer, Thickness)
    } 
    
    # 1. interpolate missing values
    #    if only one layer, use the adjacent layer
    #    if >1 missing, use apsoil
    if (nrow(NaPA) > 0) {
      for (v in c("BD", "AD", "LL15", "DUL", "SAT")) {  # ignore SAT (for now? fixme)
        new[[v]] <- NaPA[[v]]
        if (is.null(new[[v]])) { new[[v]] <- rep(NA, nrow(new)) }
        missing <- which(is.na(new[[v]]))
        if (length(missing) == 1) {
          # Often the deepest layer, so this can be extrapolated
          l1 <- ifelse(missing <= 1, 2, missing - 1)
          l2 <- ifelse(missing >= length(new[[v]]), l1, missing + 1)
          new[[v]][missing] <- (new[[v]][l1] + new[[v]][l2]) / 2
          bigList [["msg"]] <- paste0(bigList [["msg"]], paste(SiteName,  v, "missing", missing,  ":", l1, "+", l2, "<br/>"))
        } else if (length(missing) > 1) {
          # interpolate from from apsoil
          fn <- approxfun(apsoil$dlayer, apsoil[[v]], rule=2)
          new[[v]][missing] <- fn(NaPA$dlayer[missing])
          bigList [["msg"]] <- paste0(bigList [["msg"]], paste(SiteName,  v, ifelse(length(missing) == nrow(new),"all", length(missing)), "missing<br/>"))
        }
      }
    } 
    
    #2. AD <= LL15 < DUL ##(< SAT?)
    for (i in seq_along(new[["DUL"]])) {
      if (new[["SAT"]][i] <  new[["DUL"]][i]) {
        bigList [["msg"]] <- paste0(bigList [["msg"]], paste(SiteName, "layer", i, "SAT &lt; DUL<br/>"))
      }
      if (new[["DUL"]][i] <  new[["LL15"]][i]) {
        bigList [["msg"]] <- paste0(bigList [["msg"]], paste(SiteName, "layer", i, "DUL &lt; LL15<br/>"))
      }
      if (new[["LL15"]][i] < new[["AD"]][i] ) {
        bigList [["msg"]] <- paste0(bigList [["msg"]], paste(SiteName, "layer", i, "LL15 &lt; AD<br/>"))
      }
      pts <- c( new[["SAT"]][i], new[["DUL"]][i], new[["LL15"]][i], new[["AD"]][i])
      
      new[["SAT"]][i] <- pts[which.max(pts)]
      pts <- pts[- which.max(pts)]
      
      tp <- 1 - new[["BD"]][i] / 2.65 
      if (new[["SAT"]][i] > 0.98 * tp) {
        bigList [["msg"]] <- paste0(bigList [["msg"]], paste(SiteName, "layer", i, "SAT &gt; TP<br/>"))
        new[["SAT"]][i]<- 0.98 * tp
      }
      
      new[["DUL"]][i] <- pts[which.max(pts)]; 
      pts <- pts[- which.max(pts)]
      if (new[["DUL"]][i] > new[["SAT"]][i]) {
        bigList [["msg"]] <- paste0(bigList [["msg"]], paste(SiteName, "layer", i, "DUL &gt; TP * 0.98<br/>"))
        new[["DUL"]][i] = new[["SAT"]][i] * 0.98
      }
      
      new[["LL15"]][i] <- pts[which.max(pts)]; 
      pts <- pts[- which.max(pts)]
      new[["AirDry"]][i] <- pts[which.max(pts)]; 
      pts <- pts[- which.max(pts)]
    }
    # 5. cropLL = LLL5

    bigList[["characterisation"]] <- new %>% 
      pivot_longer(cols=c("AD", "LL15", "DUL", "SAT"), 
                   names_to = "what", values_to = "value")

    return(bigList)  
}

correctObsns <- function (bigList, type="Corrected") {
  
  # 6. ISW Outliers
  stats <- bigList[["obs"]] %>% 
    group_by(LayerNo) %>%
    summarise(mean = mean(sw,na.rm=T),
              sd = sd(sw, na.rm=T))
  
  nsigma <- 3
  out <- bigList[["obs"]] %>% 
    merge(stats, by="LayerNo") %>%
    mutate(outlier = sw < mean - sd * nsigma | sw > mean + sd * nsigma)

  if (any(out$outlier)) {
    bigList[["msg"]] <- paste0(bigList [["msg"]], paste(sum(out$outlier), "SW outliers (&gt;", nsigma,"SD) removed<br/>"))
    bigList[["obs"]] <- out %>% filter( ! out$outlier)
  }

  # 7. ISW = min(DUL, max(LL15, Treatment mean ))
  
  return(bigList)  
}

header <- dashboardHeader(title = "NaPA Soil Water")

side =  dashboardSidebar(
    selectInput("Experiment", "Experiment", sort(unique(NaPA_SoilCharacterisation$`Experiments::SiteKey`))),
    radioButtons("Correction", "Correction", c("Raw", "Corrected"))
  )

body <- dashboardBody(
    girafeOutput("swPlot"),
    uiOutput("msg")
  )

ui <- dashboardPage(skin = "green",
                    header= header,
                    sidebar = side,
                    body = body)

server <- function(input, output, session) {
  experimentData = reactive({
     doit(input$Experiment, input$Correction)
  })  

  output$msg <- renderUI({ HTML(experimentData()[["msg"]]) })
  
  output$swPlot <- renderGirafe({
    eData <- experimentData()
    #cat("Site=" , unique(eData$`Experiments::SiteKey`), "\n")
    g <- ggplot( eData[["characterisation"]] %>% filter(what != "BD")) +
      geom_point_interactive(data=eData[["obs"]], 
                             aes(x=dLayer.mm, y=sw, 
                                 tooltip=paste(`Design::Variety`, "\n", TOS)),# , "\nRep", RepNo)), 
                             colour="darkgrey") +
      geom_point(data=eData[["tmean"]], 
                 aes(x=dLayer.mm, y=sw), colour="green") +
      geom_point(data=eData[["tosmean"]], 
                 aes(x=dLayer.mm, y=sw), colour="red") +
      geom_line(aes(x=depth, y=value, colour=what), alpha=0.5) +
      #fixme geom_line_interactive(aes(x=depth, y=value, colour=what), tooltip="Modified", alpha=0.5) +
      coord_flip() + 
      labs(title=eData[["key"]], x="Depth", y="sw (mm/mm)", fill= "", colour="") +
      theme_minimal()
    girafe(ggobj = g)
  })
}

# Run the application 
shinyApp(ui = ui, server = server)
