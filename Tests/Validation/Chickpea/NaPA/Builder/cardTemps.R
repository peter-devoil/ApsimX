rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

DBDir <- "~/Dropbox/NAPA_Clone/"

library(apsimx)
library(readxl)
library(dplyr)
library(ggplot2)
library(ggfortify)
library(plotly)
library(tidymodels)
library(meteor)
library(magick)
library(gganimate)

# Find the experiments from design (all plots)
NaPA_Design <- read_xlsx(paste0(DBDir, 'Database/NaPA_Design.xlsx'), guess_max = 5000) %>%
  rowwise() %>%
  mutate(TOSDate = as.Date(TOSDate, format="%d/%m/%Y"),
         TOSDate = case_when(is.na(TOSDate) ~ as.Date(TOSDateJw), T ~ TOSDate), ## FIXME
         TOS = paste0("TOS", TOS)) %>%
  separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove =F) %>%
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


# Observations
observed<-read_xlsx(path=paste0(DBDir, 'Phenology/Analysis/phenology.xlsx'))
observed <- observed %>%
  separate(SiteKey, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  mutate(TOS=paste0("TOS", TOS),
         AgronomyTrt = case_when(is.na(AgronomyTrt) ~ "None", T ~ AgronomyTrt),
         id = tolower(paste( Year, State, Site, Crop, TrialType, TOS, Variety, WaterTrt, sep = "_")),
         id = ifelse(AgronomyTrt =="None", id, paste0(id, "_", tolower(AgronomyTrt)))) 

observed <- observed %>%
  merge(NaPA_Design %>% 
          select(id, TOSDateJw) %>% 
          unique() %>%
          mutate(SowingDate = as.Date(TOSDateJw, format="%d/%m/%Y")) %>%  # FIXME - Jw is temporary
          filter(!is.na(SowingDate)), 
        by="id") %>%
  mutate(EmergenceDAS.obs = as.numeric(as.Date(Emergence) - SowingDate),
         BuddingDAS.obs = as.numeric(as.Date(Budding) - SowingDate),
         BuddingDAE.obs = as.numeric(as.Date(Budding) - as.Date(Emergence)),
         PoddingDAS.obs = as.numeric(as.Date(EarlyPodding) - SowingDate),
         FloweringDAS.obs = as.numeric(as.Date(Flowering) - SowingDate),
         MaturityDAS.obs = as.numeric(as.Date(Maturity) - SowingDate),
         Emergence = as.Date(Emergence))  %>%
  filter(TrialType == "Detailed")


#df <-read_xlsx(path=paste0(DBDir, '/Database/NaPA_Partitioning.xlsx')) %>%
#  separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
#  mutate(TOS=paste0("TOS", `Design::TOS`),
#         AgronomyTrt = case_when(is.na(`Design::AgronomyTrt`) ~ "None", T ~ `Design::AgronomyTrt`),
#         id = tolower(paste( Year, State, Site, Crop, TrialType, TOS, `Design::Variety`, `Design::WaterTrt`, sep = "_")),
#         id = ifelse(AgronomyTrt =="None", id, paste0(id, "_", tolower(AgronomyTrt)))) %>%
#  filter(!is.na(Node_count) | !is.na(Branch_count | !is.na(Leaf_count)) )

# read an apsim format met file
read.met <- function(conn) {
  inHeader <- T
  lines<- readLines(conn, 50, warn=F)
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
        #result[[name]] <- value
      } else {
        # must be the name line
        mynames<-unlist(strsplit(lines[lc], " +"))
        myunits<-unlist(strsplit(lines[lc+1], " +"))
        inHeader<-F
      }
    }
    lc<-lc+1
  }
  return(read.table(conn,header=F,skip=lc,col.names=mynames))
}


calcVernalTime <- function(maxt, mint, croptype = "Chickpea"){
  Xvt <- list(); Yvt <- list()
  Xvt[["Chickpea"]] <- c(0, 2, 8,  15)
  Yvt[["Chickpea"]] <- c(0, 1, 0.5, 0.0)
  calc3Hrly(maxt, mint, Xvt[[croptype]], Yvt[[croptype]])
}

#---------------------------------------------------------------------------------------------------------
#### function fot TT calculation
#    from Jeremy Whish (19/05/2022), modified for croptype
#---------------------------------------------------------------------------------------------------------
Xtt <- list(); Ytt <- list()
Xtt[["Fababean"]] <- c(0, 22.0, 32.0)
Ytt[["Fababean"]] <- c(0, 22.0,  0.0)
Xtt[["Lentil"]] <- c(0, 30.0, 40.0)
Ytt[["Lentil"]] <- c(0, 30.0,  0.0)
Xtt[["Chickpea"]] <- c(0, 5, 15, 30.0, 40.0)
Ytt[["Chickpea"]] <- c(0, 0, 15, 30.0, 30.0)
calcDegreeDays <- function(maxt, mint, croptype = "Chickpea"){
  calc3Hrly(maxt, mint, Xtt[[croptype]], Ytt[[croptype]])
}

calc3Hrly <- function (maxt, mint, X, Y) {
  # calculate the constants to be used only included to see how they are calculated only need t_range_fract
  # calculate 3 hourly segments 
  segments <- seq(1,8,1)
  
  #calculate 3 hourly temperature 
  t_range_fract<-vector()
  
  for(ss in segments){
    pt <- 0.92105 + (0.1140 * ss) - (0.0703 * ss^2) + ( 0.0053 * ss^3) 
    t_range_fract <- c(t_range_fract,pt)
  }
  
  # daily 3 hour interpolation ****************************
  ttp <- approxfun(X, Y, rule=2)  
  
  dd <- (maxt - mint)
  p1 <- ttp(mint + (dd * t_range_fract[1]))
  p2 <- ttp(mint + (dd * t_range_fract[2]))
  p3 <- ttp(mint + (dd * t_range_fract[3]))
  p4 <- ttp(mint + (dd * t_range_fract[4]))
  p5 <- ttp(mint + (dd * t_range_fract[5]))
  p6 <- ttp(mint + (dd * t_range_fract[6]))
  p7 <- ttp(mint + (dd * t_range_fract[7]))
  p8 <- ttp(mint + (dd * t_range_fract[8]))
  
  df <- data.frame(p1,p2,p3,p4,p5,p6,p7,p8)
  
  tt <- rowMeans(df[,1:8])
  
  return(tt)
}

# sum of thermal time from start + DAS
calcTT <- function(site, start, DAS) {
  if (is.na(DAS)) { return(NA) }
  tAll <- metData[[site]] %>% 
    filter(Date >= start) %>%
    filter(row_number() <= DAS) %>%
    pull(TT)
  return(sum(tAll))
}

observed$StateXSite <- paste0(observed$State, "_", observed$Site)
observed$latitude <- NA
metData <- list()
NaPA_Design$StateXSite <- paste0(NaPA_Design$State, "_", NaPA_Design$SiteName)
for (site in unique(NaPA_Design$StateXSite)) {
  observed$latitude[observed$StateXSite == site] <- thisLat <- 
    first(NaPA_Experiment$SiteLatitude[site == paste0(NaPA_Experiment$State, "_", NaPA_Experiment$SiteName)])
  metData[[ site ]] <- read.met(paste0(site, ".met")) %>%
    mutate(Date = as.Date(paste(year, day), format="%Y %j"),
           tmean = (maxt + mint ) / 2,
           PP = photoperiod(Date, thisLat),
           TT = calcDegreeDays (maxt, mint, croptype = "Chickpea")) %>%
    filter(Date > as.Date("2019-01-01")) %>%
    select(Date, tmean, maxt, mint, PP, TT)
  if (file.exists(paste0(site,'.logger.met'))) {
    metData[[ site ]] <-   metData[[ site ]] %>% 
      rows_update(read.met(paste0(site,'.logger.met')) %>%
                    mutate(Date = as.Date(paste(year, day), format="%Y %j"),
                           tmean = (maxt + mint ) / 2,
                           PP = photoperiod(Date, thisLat),
                           TT = calcDegreeDays (maxt, mint, croptype = "Chickpea")) %>%
                    filter(Date > as.Date("2019-01-01"),
                           ! duplicated(Date)) %>%  # Some duplicates appear in logger data
                    select(Date, tmean, maxt, mint, PP, TT),
                  by="Date")
  }
}
sites <- observed %>% select(Site, latitude) %>% unique() %>% arrange(desc(latitude)) %>% pull(Site)
observed$Site <- factor(observed$Site, levels = sites)
if (FALSE) {
  
  res <- list()
  Xtt[["Chickpea"]] <- c(0, 15, 30.0, 40.0)
  Ytt[["Chickpea"]] <- c(0, 15, 30.0, 30.0)
  
  for (j in seq(0,10,by=1)) {
    Xtt[["Chickpea"]] <- c(j, 15, 30.0, 40.0)
    
    for (site in names(metData)) {
      metData[[ site ]] <- metData[[ site ]] %>% 
        mutate(TT = calcDegreeDays (maxt, mint, croptype = "Chickpea"))
    }
    
    observed$BuddingTT.obs <- NA
    for (i in 1:nrow(observed)) {
      observed$BuddingTT.obs[i] <- calcTT(observed$StateXSite[i], 
                                          observed$Emergence[i], 
                                          observed$BuddingDAE.obs[i])
    }
    #  res[[as.character(j)]] <- ggplot(observed) + 
    #    geom_point(aes(BuddingDAE.obs, BuddingTT.obs, colour=Site)) +
    #    labs(title=paste("x0 =", j)) +
    #    scale_y_continuous(limits=c(200,1200))
    res[[as.character(j)]] <- observed %>%
      mutate(x0 = j,
             BuddingTT.err = BuddingTT.obs - 650) %>%
      select(x0, BuddingDAE.obs, BuddingTT.err, Site)
  }
  res<- do.call(rbind, res)
  
  g <- ggplot(res, aes(x=BuddingTT.err)) + 
    geom_histogram(bins=15) +
    facet_wrap(~Site) +
    theme_minimal() + 
    labs(title="x0 = {round(frame_time,1)}")+
    transition_time(x0) +
    ease_aes('linear')
  
  ga <-animate(g, renderer = av_renderer(), rewind=T, nframes=200, fps=5)
  
  anim_save("g.webm", animation = ga)
}

