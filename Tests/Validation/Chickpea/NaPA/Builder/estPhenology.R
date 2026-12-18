rm(list=ls())
#setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

DBDir <- "./" #~/Dropbox/NAPA_Clone/"

library(apsimx)
library(readxl)
library(dplyr)
library(ggplot2)
library(ggfortify)
library(plotly)
library(tidymodels)
library(meteor)
library(DEoptim)
library("spatstat.utils") #revcumsum

load("allApsim.RData")

# Simulations
predicted <- apsim.harvest %>%
  separate(Experiment, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove =F, fill="right") %>%
  #filter(Crop=="Chickpea" | Crop == "Mixed") %>%
  mutate(HarvestDate = as.Date(substring(SampleDate,2)),
         SowingDate = as.Date(Chickpea_SowingDate))

# Observations
observed<-
  bind_rows(
    data.frame(crop="Chickpea", read_xlsx(path=paste0(DBDir, 'Phenology/Analysis/Phenology_Chickpea.xlsx'))),
    data.frame(crop="Lentil", read_xlsx(path=paste0(DBDir, 'Phenology/Analysis/Phenology_Lentil.xlsx'))),
    data.frame(crop="Lupin", read_xlsx(path=paste0(DBDir, 'Phenology/Analysis/Phenology_Lupin.xlsx'))),
    data.frame(crop="Fababean", read_xlsx(path=paste0(DBDir, 'Phenology/Analysis/Phenology_Fababean.xlsx'))))
if (! "AgronomyTrt" %in% names(observed)) {observed$AgronomyTrt <- as.character(NA)}
observed <- observed %>%
  merge(NaPA_Design %>% select(ExpNo, SiteKey) %>% unique(), by="ExpNo") %>%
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
         MaturityDAS.obs = as.numeric(as.Date(Maturity) - SowingDate)) 

ggplot(merge(observed, predicted, by = "id")) +
  geom_point(aes(x=EmergenceDAS.obs, y = Chickpea_EmergenceDAS, colour=Site)) +
  geom_abline(slope=1)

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

# Wang/Engel as used in NG
WangEngelTempFunction2 <- function(maxt, mint) {
  MaximumTemperatureWeighting <- 0.5
  Tav <- MaximumTemperatureWeighting * maxt + (1 - MaximumTemperatureWeighting) * mint
  return(WangEngelTempFunction(Tav))
}


WangEngelFunction <- function(Temp, arg) {
  RelEff <- 0
  RelEffRefTemp <- 1
  p = log(2.0) / log((arg$MaxTemp - arg$MinTemp) / (arg$OptTemp - arg$MinTemp));
  
  
  if ((Temp > arg$MinTemp) && (Temp < arg$MaxTemp))  {
    RelEff <- (2 * (Temp - arg$MinTemp) ^ p * (arg$OptTemp - arg$MinTemp) ^ p - (Temp - arg$MinTemp) ^ (2 * p)) / (arg$OptTemp - arg$MinTemp) ^ (2 * p);
  }
  
  if ((arg$RefTemp > arg$MinTemp) && (arg$RefTemp < arg$MaxTemp))  {
    RelEffRefTemp = (2 * (arg$RefTemp - arg$MinTemp) ^ p * (arg$OptTemp - arg$MinTemp) ^ p - (arg$RefTemp - arg$MinTemp) ^ (2 * p)) / (arg$OptTemp - arg$MinTemp) ^ (2 * p);
  }
  
  return (RelEff / RelEffRefTemp);
}

day_length <- function(dyoyr, lat, sun_angle) {
  aeqnox <- 79.25 
  pi <- 3.14159265359 
  dg2rdn <-  (2.0*pi) /360.0 
  decsol <- 23.45116 * dg2rdn 
  dy2rdn <-  (2.0*pi) /365.25
  rdn2hr <- 24.0/(2.0*pi)
  sun_alt <- sun_angle * dg2rdn
  
  dec <- decsol*sin (dy2rdn* (dyoyr - aeqnox))
  
  
  if (abs(lat) == 90.0) {
    coshra <- sign (1.0, -dec) * sign (1.0, lat)
  } else {
    latrn <- lat*dg2rdn
    slsd <- sin(latrn)*sin(dec)
    clcd <- cos(latrn)*cos(dec)
    
    altmn <- asin(min(max(slsd - clcd, -1.0), 1.0))
    altmx <- asin(min(max(slsd + clcd, -1.0), 1.0))
    alt <- min(max(sun_alt, altmn), altmx)
    
    coshra <- (sin (alt) - slsd) /clcd
    coshra <- min(max(coshra, -1.0), 1.0)
  }
  hrangl <- acos (coshra)
  hrlt <- hrangl*rdn2hr*2.0
  return (hrlt)
}

HourlySinPpAdjusted <- function(maxt, mint, yesterday.maxt, tomorrow.mint, date, latitude)  {
    d = day_length(as.numeric(format.Date(date, "%j")), latitude, -6);
    Tmin = mint;
    Tmax = maxt;
    if(length(yesterday.maxt) == 0) { TmaxB = maxt } else { TmaxB = yesterday.maxt} 
    if(is.na(tomorrow.mint)) { TminA = mint } else { TminA = tomorrow.mint }
    Hsrise =  12 - d / 2;
    Hsset = 12 + d / 2;
    P <- 1.5;
    TC <- 4.0;
    
    sdts = vector();
    
    for ( Th in 0:23) {
      Ta <- 1.0;
      if (Th < Hsrise)
      {
        #  Hour between midnight and sunrise
        #  PERIOD A MaxTB is max. temperature, before day considered
        #this is the sunset temperature of based on the previous day
        n <- 24 - d;
        Tsset <- Tmin + (TmaxB - Tmin) * sin(pi * (d / (d + 2 * P)));
        
        Ta = (Tmin - Tsset * exp(-n / TC) +
                (Tsset - Tmin) * exp(-(Th + 24 - Hsset) / TC)) / (1 - exp(-n / TC));
      }
      else if (Th >= Hsrise && Th < 12 + P)
      {
        # PERIOD B Hour between sunrise and normal time of MaxT
        Ta = Tmin + (Tmax - Tmin) *
          sin(pi * (Th - Hsrise) / (d + 2 * P));
      }
      else if (Th >= 12 + P && Th < Hsset)
      {
        # PERIOD C Hour between normal time of MaxT and sunset
        #  MinTA is min. temperature, after day considered
        
        Ta = TminA + (Tmax - TminA) *
          sin(pi * (Th - Hsrise) / (d + 2 * P));
      }
      else
      {
        # PERIOD D Hour between sunset and midnight
        Tsset = TminA + (Tmax - TminA) * sin(pi * (d / (d + 2 * P)));
        n = 24 - d;
        Ta = (TminA - Tsset * exp(-n / TC) +
                (Tsset - TminA) * exp(-(Th - Hsset) / TC)) / (1 - exp(-n / TC));
      }
      sdts <- c(sdts, Ta);
    }
    return (sdts);
  }
  
  
calcTimeNG <- function(maxt, mint, date, latitude, arg){
  res <- rep(NA, length(maxt))
  for (i in 1:length(maxt)) {
    s <- vector()
    for (interpTemp in HourlySinPpAdjusted(maxt[i], mint[i], maxt[i-1], mint[i+1], date[i], latitude)) {
      stopifnot(!is.na(interpTemp)) 
      s <- c(s, WangEngelFunction(interpTemp, arg) * arg$OptTemp)
    }
    res[i] <- sum(s) / length(s) 
  }
  return(res)
}


mae<- function(a, b) {
  return(sum(abs(a - b)) / length(a))
}

rmsd <- function(a, b) {
  e2<-(a - b) * (a - b)
  rmsdv <- sqrt(sum(e2)/length(e2))
  return(rmsdv)
}


metData <- list()
NaPA_Design$StateXSite <- paste0(NaPA_Design$State, "_", NaPA_Design$SiteName)
for (site in unique(NaPA_Design$StateXSite)) {
  latitude <- first(NaPA_Experiment$SiteLatitude[site == paste0(NaPA_Experiment$State, "_", NaPA_Experiment$SiteName)])
  metData[[ site ]] <- read.met(paste0(site, ".met")) %>%
     mutate(Date = as.Date(paste(year, day), format="%Y %j"),
            meant = (maxt + mint ) / 2) %>%
     filter(Date > as.Date("2019-01-01")) %>%
     select(Date, maxt, mint, meant)
  if (file.exists(paste0(site,'.logger.met'))) {
    metData[[ site ]] <-   metData[[ site ]] %>% 
      rows_update(read.met(paste0(site,'.logger.met')) %>%
        mutate(Date = as.Date(paste(year, day), format="%Y %j"),
               meant = (maxt + mint ) / 2) %>%
        filter(Date > as.Date("2019-01-01"),
               ! duplicated(Date)) %>%  # Some duplicates appear in logger data
        select(Date, maxt, mint, meant),
        by="Date")
  }
}

#ggplot(rbindlist(metData, idcol="site")) + geom_point(aes(meant, TT)) + geom_abline(slope=1, colour="red") + facet_wrap(~site)
# obs <- observed[36,]; keys <- list()
calcIt <- function(obs, keys,   CVarg = list( SpeciesMaxVernResponse = 1000, 
                                              JuvBase = 380, VernSensitivity = 0.159, 
                                              VernalisationSaturation = approxfun(c(0,40), c(0,1), rule = 2),
                                              SpeciesMaxShortDayResponse = 1000,
                                              InductiveBase = 120, InductivePpSensitivity = 0.012,
                                              PpResponse = approxfun(c(15, 18), c(1,0), rule=2))) {
  latitude <- first(NaPA_Experiment$SiteLatitude[obs$SiteKey == NaPA_Experiment$SiteKey])
  met <- metData[[paste0(obs$State, "_", obs$Site)]] %>% 
    filter(Date >= obs$SowingDate) %>%
    filter(row_number() <= (obs$BuddingDAS.obs + 120))
  if (nrow(met) == 0) {
    return(NA)
  }

  sow2Germ <- 1 # day 
  sowingDepth <- 30
  germ2EmergTarget <- 120 + 0.7 * sowingDepth  #TT before target
  # lentil: germ2EmergTarget = 50 + 1.3 * sowingDepth
  TTarg <- list(MinTemp = 0, OptTemp = 30, MaxTemp = 40, RefTemp = 0) 
  VTarg <- list(MinTemp = 0, OptTemp = 2, MaxTemp = 15, RefTemp = 0) 

  TT <- calcTimeNG(met$maxt, met$mint, met$Date, latitude, TTarg)
  cTT <- cumsum(TT[-seq(1, sow2Germ)]) 
  
  emerg <- first(which(cTT > germ2EmergTarget))
  
  b4emerg <- -seq(sow2Germ, emerg)
  cTT <- cumsum(TT[b4emerg]) 
  cVT <- cumsum(calcTimeNG(met$maxt[b4emerg], met$mint[b4emerg], met$Date[b4emerg], latitude, VTarg))
  juvTTTarget <- CVarg$JuvBase + (CVarg$SpeciesMaxVernResponse * CVarg$VernSensitivity) - CVarg$VernalisationSaturation(cVT)
  endJuv <- first(which(cTT > juvTTTarget))  # days emerg:endjuv
  if (endJuv > length(TT)) { return(NA) }
  
  b4EJ <- -seq(emerg, endJuv)
  PP <- photoperiod(met$Date[b4EJ], latitude)
  
  cTT <- cumsum(TT[b4EJ]) 
  indTTTarget <- rep(NA_real_, length(cTT))
  for (i in length(cTT):1) {
    winPP <- PP[ seq(max(1, i - 100), i) ]
    indTTTarget[i] <- CVarg$InductiveBase + (CVarg$SpeciesMaxShortDayResponse * CVarg$InductivePpSensitivity * mean(CVarg$PpResponse(winPP))) 
  } 
  endJ2Ind <- first(which(cTT > indTTTarget))
  endInductive <- endJuv + ifelse(length(endJ2Ind) == 0, length(TT), endJ2Ind)
  
  return(obs %>% 
           rename(obs = BuddingDAS.obs) %>% 
           select (id, Variety, TOS, obs) %>% 
           mutate(pred = endInductive))
}



Var <- commandArgs(trailingOnly=T)[1]
#for (Var in c("CBA_Captain", "PBA_HatTrick", "PBA_Drummond", "PBA_Striker" )) {
  doit<- function( par ) {
    CVarg = list(SpeciesMaxVernResponse = 1000, 
                 JuvBase =  par[1], VernSensitivity =  par[2], 
                 VernalisationSaturation = approxfun(c(0,40), c(0,1), rule = 2),
                 SpeciesMaxShortDayResponse = 1000,
                 InductiveBase =  par[3], InductivePpSensitivity =  par[4],
                 PpResponse = approxfun(c(15, 18), c(1,0), rule=2))
    
    op <- do.call(rbind, observed %>% filter(Variety == Var) %>% 
                    rowwise() %>%
                    group_map(calcIt, CVarg)) %>%
      drop_na()
    
    errorStatistic <- rmsd(op$obs, op$pred)
    cat("n=", nrow(op), "jbase = ", par[1], ", vernSens = ", par[2], ", iBase = ", par[3], ", ppSens = ", par[4], "err=", errorStatistic, "\n")
    #ggplot(op) + geom_point(aes(obs, pred, colour=TOS)) + geom_abline(slope=1)
    return( errorStatistic )
  }
  cl <- makeForkCluster(getOption("mc.cores", 36))
  setDefaultCluster(cl)

  de <- DEoptim(doit, 
                lower=c(250, 0.0, 50, 0.0), 
                upper=c(550, 0.4, 150, 0.4), 
                control=list(NP=500, itermax=30, cluster = cl))
  
  de$member$popErr <- rep(NA, length=nrow(de$member$pop))
  for (i in 1:nrow(de$member$pop)) {
    de$member$popErr[i] <- doit(de$member$pop[i,])
  }
  
  save(de, file=paste0(Var,".RData"))
#}
  stopCluster(cl)

stop()
for (Var in c("CBA_Captain", "PBA_HatTrick", "PBA_Drummond", "PBA_Striker" )) {
  load(file=paste0(Var,".RData"))
  df.pop <- data.frame(JuvBase = de$member$pop[,1], 
                   VernSensitivity = de$member$pop[,2], 
                   InductiveBase = de$member$pop[,3],
                   InductivePpSensitivity= de$member$pop[,4])
  df.best <- data.frame(JuvBase = de$optim$bestmem[["par1"]],
                        VernSensitivity = de$optim$bestmem[["par2"]], 
                        InductiveBase = de$optim$bestmem[["par3"]],
                        InductivePpSensitivity= de$optim$bestmem[["par4"]])
  X<-de$member$popErr < quantile(de$member$popErr, probs = 0.025)
  df.top <- data.frame(JuvBase= de$member$pop[,1][X], 
                       VernSensitivity= de$member$pop[,2][X], 
                       InductiveBase= de$member$pop[,3][X], 
                       InductivePpSensitivity= de$member$pop[,4][X], 
                       e = de$member$popErr[X])
  g1 <- ggplot(df.pop)  + 
    geom_histogram( aes(x=JuvBase)) + 
    geom_vline(data=df.top,  aes(xintercept=JuvBase), colour="blue") + 
    geom_vline(data=df.best,  aes(xintercept=JuvBase), colour="red") + 
    labs(title=paste(Var, "JuvBase")) + theme_minimal()
  g2 <- ggplot(df.pop)  + 
    geom_histogram( aes(x=VernSensitivity)) + 
    geom_vline(data=df.top,  aes(xintercept=VernSensitivity), colour="blue") + 
    geom_vline(data=df.best,  aes(xintercept=VernSensitivity), colour="red") + 
    labs(title="VernSensitivity") + theme_minimal()
  g3 <- ggplot(df.pop)  + 
    geom_histogram( aes(x=InductiveBase)) + 
    geom_vline(data=df.top,  aes(xintercept=InductiveBase), colour="blue") + 
    geom_vline(data=df.best,  aes(xintercept=InductiveBase), colour="red") + 
    labs(title="InductiveBase") + theme_minimal()
  g4 <- ggplot(df.pop)  + 
    geom_histogram( aes(x=InductivePpSensitivity)) + 
    geom_vline(data=df.top,  aes(xintercept=InductivePpSensitivity), colour="blue") + 
    geom_vline(data=df.best,  aes(xintercept=InductivePpSensitivity), colour="red") + 
    labs(title="InductivePpSensitivity") + theme_minimal()
  gridExtra::grid.arrange(g1, g2, g3, g4)
  cat(Var, "- ", de$optim$bestmem)
}
