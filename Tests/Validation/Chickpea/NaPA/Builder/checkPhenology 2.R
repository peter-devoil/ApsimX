rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

DBDir <- "../NAPA_Clone/Data/"

library(apsimx)
library(readxl)
library(dplyr)
library(ggplot2)
library(tidymodels)

#v_pars <- list(MinTemp = 0, OptTemp = 2, MaxTemp = 15, RefTemp = 0) 
v_pars <- list(MinTemp = 0, OptTemp = 4.7, MaxTemp = 14, RefTemp = 0, Beta = 1.0)

#tt_pars <- list(MinTemp = 0, OptTemp = 30, MaxTemp = 40, RefTemp = 0) 
tt_pars <- list()
tt_pars$MinTemp <- 1.6
tt_pars$OptTemp <- 25
tt_pars$MaxTemp <- 36
tt_pars$RefTemp <- 0
tt_pars$Beta <- 1.0


# read an apsim format met file
read.met <- function(conn) {
  inHeader <- T
  lines<- readLines(conn, 50, warn=F)
  lc = 1
  result <- list()
  while (inHeader) {
    line <- sub('^\\[.*', '', lines[lc])         ;# zap comments
    line <- sub('^!.*', '', line)         ;# zap comments
    line <- sub('[[:space:]]+$', '', line)     ;# and trailing spaces again
    if (line != "") {
      nv <- unlist(strsplit(line, "=", fixed=T))
      if (length(nv) == 2) {
        name<- sub('[[:space:]]+$', '', nv[1])
        value<- nv[2]  ;# should zap units sometime
        result[[name]] <- value
      } else {
        # must be the name line
        mynames<-unlist(strsplit(lines[lc], " +"))
        myunits<-unlist(strsplit(lines[lc+1], " +"))
        inHeader<-F
      }
    }
    lc<-lc+1
  }
  df <- read.table(conn,header=F,skip=lc,col.names=mynames)
  for (n in names(result)) {
     attr(df, n) <- result[[n]]
  }
  return(df)
}


# Wang/Engel as used in NG
WangEngelTempFunction2 <- function(maxt, mint) {
  MaximumTemperatureWeighting <- 0.5
  Temp <- MaximumTemperatureWeighting * maxt + (1 - MaximumTemperatureWeighting) * mint
  return(WangEngelTempFunction(Temp))
}

# WE function for a single temperature interpolation/mean
WangEngelTempFunction <- function(Temp, arg) {
  if (Temp < arg$MinTemp || Temp > arg$MaxTemp)
    return (0)
  
  RelEff <- 0
  RelEffRefTemp <- 1
  p = log(2.0) / log((arg$MaxTemp - arg$MinTemp) / (arg$OptTemp - arg$MinTemp));
  
  RelEff <- (2 * (Temp - arg$MinTemp) ^ p * (arg$OptTemp - arg$MinTemp) ^ p - (Temp - arg$MinTemp) ^ (2 * p)) / (arg$OptTemp - arg$MinTemp) ^ (2 * p);

  if ((arg$RefTemp > arg$MinTemp) && (arg$RefTemp < arg$MaxTemp))  {
    RelEffRefTemp = (2 * (arg$RefTemp - arg$MinTemp) ^ p * (arg$OptTemp - arg$MinTemp) ^ p - 
                       (arg$RefTemp - arg$MinTemp) ^ (2 * p)) / (arg$OptTemp - arg$MinTemp) ^ (2 * p);
  }
  
  return   (RelEff / RelEffRefTemp) ^ arg$Beta
}

Sign <- function(a, b) {
  return(ifelse (b >= 0.0, abs(a), 0.0 - Math.Abs(a)))
}

#ApsimX/Shared/MathUtilities.cs
DayLength <- function( DayOfYear,  SunAngle,  Latitude) {
  val <- SunAngle * 0.017453292519944444;
  num <- 0.40929995541202036 * sin(0.01720242383895962 * (as.double(DayOfYear) - 79.25));
  d <- NA
  if (abs(Latitude) == 90.0)
  {
    d = Sign(1.0, 0.0 - num) * Sign(1.0, Latitude)
  }
  else
  {
     num2 <- Latitude * 0.017453292519944444
     num3 <- sin(num2) * sin(num)
     num4 <- cos(num2) * cos(num)
     val2 <- asin(pmin(pmax(num3 - num4, -1.0), 1.0))
     val3 <- asin(pmin(pmax(num3 + num4, -1.0), 1.0))
     d <- (sin(pmin(pmax(val, val2), val3)) - num3) / num4;
     d <- pmin(pmax(d, -1.0), 1.0)
  }
  return (acos(d) * 3.8197186342052367 * 2.0)
}

# https://github.com/ApsimInitiative/ApsimX/blob/master/Models/Functions/HourlySinPpAdjusted.cs#L26-L27
HourlySinPpAdjusted <- function(maxt, mint, yesterday.maxt, tomorrow.mint, date, latitude)  {
  d = DayLength(as.numeric(format.Date(date, "%j")), -6, latitude);
  Tmin = mint;
  Tmax = maxt;
  if(length(yesterday.maxt) == 0) { TmaxB = maxt } else { TmaxB = yesterday.maxt} 
  if(is.na(tomorrow.mint)) { TminA = mint } else { TminA = tomorrow.mint }
  Hsrise =  12 - d / 2;
  Hsset = 12 + d / 2;
  P <- 1.5;
  TC <- 4.0;
  
  sdts = vector(length=24)
  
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
    sdts[Th + 1] <- Ta;
  }
  return (sdts);
}


calcThermalTimeNG <- function(maxt, mint, date, latitude){
  res <- rep(NA, length(maxt))
  for (i in 1:length(maxt)) {
    s <- vector(length=24); j <- 1
    for (interpTemp in HourlySinPpAdjusted(maxt[i], mint[i], maxt[i-1], mint[i+1], date[i], latitude)) {
      stopifnot(!is.na(interpTemp))
      s[j] <- WangEngelTempFunction(interpTemp, tt_pars)
      j<- j+1
    }
    res[i] <- sum(s) / length(s) * tt_pars$OptTemp
  }
  return(res)
}

calcVernalTimeNG <- function(maxt, mint, date, latitude){
  res <- rep(NA, length(maxt))
  for (i in 1:length(maxt)) {
    s <- vector(length=24); j <- 1
    for (interpTemp in HourlySinPpAdjusted(maxt[i], mint[i], maxt[i-1], mint[i+1], date[i], latitude)) {
      stopifnot(!is.na(interpTemp))
      s[j] <- WangEngelTempFunction(interpTemp, v_pars)
      j<- j+1
    }
    res[i] <- sum(s) / length(s) 
  }
  return(res)
}

#---------------------------------------------------------------------------------------------------------
#### function fot TT calculation
#    from Jeremy Whish (19/05/2022), modified for croptype
#---------------------------------------------------------------------------------------------------------
calcDegreeDays <- function(maxt, mint, croptype = "Chickpea"){
  Xtt <- list(); Ytt <- list()
  Xtt[["Fababean"]] <- c(0, 22.0, 32.0)
  Ytt[["Fababean"]] <- c(0, 22.0,  0.0)
  Xtt[["Lentil"]] <- c(0, 30.0, 40.0)
  Ytt[["Lentil"]] <- c(0, 30.0,  0.0)
  Xtt[["Chickpea"]] <- c(0, 30.0, 40.0)
  Ytt[["Chickpea"]] <- c(0, 30.0,  0.0)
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

# vvvvvvvvvvvvvThis bitvvvvvvvvvvvvv
metData <- read.met("2022001_Gatton.met") %>%
  mutate(Date = as.Date(paste(year, day), format="%Y %j"))

latitude <- readr::parse_number(attr(metData, "latitude"))
df <- metData %>%
  mutate(TT = calcThermalTimeNG(maxt, mint, Date, latitude),  
         VT = calcVernalTimeNG(maxt, mint, Date, latitude),
         TTClassic = calcDegreeDays(maxt, mint),
         TTDiff = TT - TTClassic)

ggplot(df) + 
  geom_point(aes(x=TT, y = TTClassic, colour=TTDiff)) + 
  geom_abline(slope=1)
# ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^


if (FALSE) {
  # open and read the apsim .db file 
  load("allApsim.RData")

  #apsim.devel <- read_apsimx("scrap.db", simplify=F)$DevelReport

  apsim.devel <- apsim.devel %>%
    mutate(StateXSite = paste(lapply(strsplit(apsim.devel$SimulationName, "_"), function(x) {return(paste0(x[2], "_", x[3]))}), sep="_"))

  latitude <- gt <- gv <- metData <- list()

  NaPA_Design <- NaPA_Design %>%
    mutate(StateXSite = paste0(NaPA_Design$State, "_", NaPA_Design$SiteName)) %>%
    filter(StateXSite %in% unique(apsim.devel$StateXSite))

  for (site in unique(NaPA_Design$StateXSite)) {
    latitude[[paste0("db_", site)]] <- first(NaPA_Experiment$SiteLatitude[site == paste0(NaPA_Experiment$State, "_", NaPA_Experiment$SiteName)])
    metData[[ site ]] <- read.met(paste0(site, ".met")) 
    latitude[[ site ]] <- readr::parse_number(attr(metData[[site]], "latitude"))
  
    metData[[ site ]] <-  metData[[ site ]] %>%
       mutate(Date = as.Date(paste(year, day), format="%Y %j"),
              source = "silo") %>%
       filter(Date > as.Date("2019-01-01")) %>%
       select(Date, maxt, mint, source)
  
    if (file.exists(paste0(site,'.logger.met'))) {
      metData[[ site ]] <-   metData[[ site ]] %>% 
        rows_update(read.met(paste0(site,'.logger.met')) %>%
          mutate(Date = as.Date(paste(year, day), format="%Y %j"),
                 source = "logger") %>%
          filter(Date > as.Date("2019-01-01"),
                 ! duplicated(Date)) %>%  # Some duplicates appear in logger data
          select(Date, maxt, mint, source),  
        by="Date")
    }
    metData[[ site ]] <- metData[[ site ]] %>% 
      arrange(Date) %>%
      mutate(TT_me = calcThermalTimeNG(maxt, mint, Date, latitude[[site]]),  
             VT_me = calcVernalTimeNG(maxt, mint, Date, latitude[[site]]))
  
    apsimData <- apsim.devel %>% filter(site == StateXSite) %>% 
      select(Date, IWeather.maxt, IWeather.mint, Chickpea.Phenology.AccumulatedVernalisation.DailyVernalisation, Chickpea.Phenology.ThermalTime) %>%
      unique()
  
    metData[[ site ]] <- metData[[ site ]] %>% merge(apsimData, by=c("Date")) %>%
      mutate(TDiff = Chickpea.Phenology.ThermalTime - TT_me,
             VDiff = Chickpea.Phenology.AccumulatedVernalisation.DailyVernalisation - VT_me)
  
    gv[[site]] <- ggplot(metData[[site]]) + 
      geom_point(aes(x=VT_me, y = Chickpea.Phenology.AccumulatedVernalisation.DailyVernalisation, colour=VDiff)) + 
      labs(title=site) +
      geom_abline(slope=1)
    gt[[site]] <- ggplot(metData[[site]]) + 
      geom_point(aes(x=TT_me, y = Chickpea.Phenology.ThermalTime, colour=source)) + 
      labs(title=site) +
      geom_abline(slope=1)
  }
}




stop()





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

df <-read_xlsx(path=paste0(DBDir, '/Database/NaPA_Partitioning.xlsx')) %>%
  separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  mutate(TOS=paste0("TOS", `Design::TOS`),
         AgronomyTrt = case_when(is.na(`Design::AgronomyTrt`) ~ "None", T ~ `Design::AgronomyTrt`),
         id = tolower(paste( Year, State, Site, Crop, TrialType, TOS, `Design::Variety`, `Design::WaterTrt`, sep = "_")),
         id = ifelse(AgronomyTrt =="None", id, paste0(id, "_", tolower(AgronomyTrt)))) %>%
  filter(!is.na(Node_count) | !is.na(Branch_count | !is.na(Leaf_count)) )


# photoperiod on a day after start
calcPP <- function(site, start, DAS) {
  latitude <- first(NaPA_Experiment$SiteLatitude[site == paste0(NaPA_Experiment$State, "_", NaPA_Experiment$SiteName)])
  pp <- metData[[site]] %>% 
    filter(Date >= start) %>%
    filter(row_number() <= DAS) %>%
    pull(Date)  
    
  if (length(pp) > 0) { return(last(photoperiod(pp, latitude))) }
  return(NA)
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

calcVT <- function(site, start, DAS) {
  tAll <- metData[[site]] %>% 
    filter(Date >= start) %>%
    filter(row_number() <= DAS) %>%
    pull(VT_NG)
  return(sum(tAll))
}


# photoperiod at 500dd after sowing
calc_PP500 <- function (site, start) {
  pp <- metData[[site]] %>% 
    filter(Date >= start) %>%
    filter(cumsum(TT) >= 500) %>%
    filter(row_number() == 1) %>%
    pull(PP) 
  if (length(pp) > 0) { return(pp) }
  return(NA)
}


# photoperiod at 250dd before budding
calc_PP250 <- function (site, start, DAS) {
  pp <- metData[[site]] %>% 
    filter(Date >= start) %>%
    filter(row_number() <= DAS)  %>%
    mutate(ctt = revcumsum(TT)) %>%
    filter(ctt < 250) %>%
    pull(PP) %>% 
    first()
    
  if (length(pp) > 0) { return(pp) }
  return(NA)
}

# pp at emergence
calc_PPEmerg <- function (site, start, emerg) {
  pp <- metData[[site]] %>% 
    filter(Date >= start) %>%
    filter(row_number() <= emerg) %>%
    pull(PP) 

  if (length(pp) > 0) { return(last(pp)) }
  return(NA)
}

# rate of change in daylength at emergence
calc_PPEmergRate <- function (site, start, emerg) {
  pp <- metData[[site]] %>% 
    filter(Date >= start) %>%
    filter(row_number() <= emerg) %>%
    pull(PP) 
  
  if (length(pp) > 0) { return(pp) }
  return(NA)
}

observed <- observed %>% mutate(Site = paste0(State, "_", Site)) 
if (FALSE) {
  g<- list()
  for (site in c("Qld_Gatton", "NSW_Greenethorpe", "SA_Warnertown", "WA_Northam")) {
    years <- unique( format.Date(observed$SowingDate[observed$Site == site], format="%Y"))
    for (year in years) {
      g[[paste0(site, year)]] <- metData[[site]] %>% 
        filter(Date > paste0(year, "-01-01"), Date < paste0(year, "-12-31"))  %>%
        mutate(diff = c(rep(NA, 5), diff(PP, lag=5))) %>% # 5+5=10 day
        ggplot() + #geom_histogram(aes(x=diff))
        geom_line(aes(x=Date, y=diff)) + 
        geom_vline(xintercept = observed$SowingDate[observed$Site == site], colour="blue") +
        geom_vline(xintercept = observed$SowingDate[observed$Site == site] + 
                     observed$BuddingDAS.obs[observed$Site == site], colour="red")  +
        geom_hline(yintercept=0, colour="grey") +
        labs(y="10 day length diff", title=paste(site, year)) +
        theme_minimal()
    }
  }
  
  do.call(gridExtra::grid.arrange, g[1:4])
  do.call(gridExtra::grid.arrange, g[5:8])
}

#metData[[site]] %>% 
#  filter(Date > paste0(year, "-01-01"), Date < paste0(year, "-12-31"))  %>%
#  mutate(diff = c(rep(NA, 5), diff(PP, lag=5))) %>% # 5+5=10 day
#  ggplot() + #geom_histogram(aes(x=diff))
#  geom_line(aes(x=Date, y=PP)) +
#  geom_hline(yintercept=15, colour="grey") 
  

observed$EmergPP.obs <- NA

observed$BuddingVT.obs <- NA
observed$BuddingTT.obs <- NA
observed$BuddingPP.obs <- NA
observed$BuddingPP_250.obs <- NA
observed$PoddingTT.obs <- NA
observed$PoddingPP.obs <- NA
observed$FloweringTT.obs <- NA
observed$MaturityTT.obs <- NA
for (i in 1:nrow(observed)) {
  observed$BuddingTT.obs[i] <- calcTT(observed$Site[i], observed$Emergence[i], observed$BuddingDAE.obs[i])
  observed$BuddingVT.obs[i] <- calcVT(observed$Site[i], observed$Emergence[i], observed$BuddingDAE.obs[i])
  observed$BuddingPP.obs[i] <- calcPP(observed$Site[i], observed$Emergence[i], observed$BuddingDAE.obs[i])
  observed$BuddingPP_250.obs[i] <- calc_PP250(observed$Site[i], observed$Emergence[i], observed$BuddingDAE.obs[i])
  observed$EmergPP.obs[i] <- calc_PPEmerg(observed$Site[i], observed$SowingDate[i], observed$EmergenceDAS.obs[i])
  #observed$EmergPPRate.obs[i] <- calc_PPEmergRate(observed$Site[i], observed$SowingDate[i], observed$EmergenceDAS.obs[i])
  
  observed$PoddingTT.obs[i] <- calcTT(observed$Site[i], observed$SowingDate[i], observed$PoddingDAS.obs[i])
  observed$PoddingPP.obs[i] <- calcPP(observed$Site[i], observed$SowingDate[i], observed$PoddingDAS.obs[i])
  observed$FloweringTT.obs[i] <- calcTT(observed$Site[i], observed$SowingDate[i], observed$FloweringDAS.obs[i])
  observed$MaturityTT.obs[i] <- calcTT(observed$Site[i], observed$SowingDate[i], observed$MaturityDAS.obs[i])
}


predicted <- predicted %>% 
  filter (CropHarvested=="Chickpea", TrialType != "Light") %>%
  mutate(Site = paste0(State, "_", SiteName)) 

predicted$BuddingVT.pred <- NA
predicted$BuddingTT.pred <- NA
predicted$BuddingPP.pred <- NA
predicted$PoddingTT.pred <- NA
predicted$PoddingPP.pred <- NA
predicted$FloweringTT.pred <- NA
predicted$MaturityTT.pred <- NA
predicted$Chickpea_BuddingDAE <- NA
predicted$Chickpea_EmergenceDate <- NA
for (i in 1:nrow(predicted)) {
  predicted$Chickpea_EmergenceDate[i] <- as.Date(predicted$Chickpea_SowingDate[i]) + predicted$Chickpea_EmergenceDAS[i]
  predicted$Chickpea_BuddingDAE[i]  <- predicted$Chickpea_BuddingDAS[i] - predicted$Chickpea_EmergenceDAS[i]
  predicted$BuddingTT.pred[i] <- calcTT(predicted$Site[i], predicted$Chickpea_BuddingDAE[i], predicted$Chickpea_BuddingDAS[i])
  predicted$BuddingPP.pred[i] <- calcPP(predicted$Site[i], predicted$Chickpea_SowingDate[i], predicted$Chickpea_BuddingDAS[i])
  predicted$BuddingVT.pred[i] <- calcVT(predicted$Site[i], predicted$Chickpea_SowingDate[i], predicted$Chickpea_BuddingDAS[i])
  predicted$PoddingTT.pred[i] <- calcTT(predicted$Site[i], predicted$Chickpea_SowingDate[i], predicted$Chickpea_PoddingDAS[i])
  predicted$PoddingPP.pred[i] <- calcPP(predicted$Site[i], predicted$Chickpea_SowingDate[i], predicted$Chickpea_PoddingDAS[i])
  predicted$FloweringTT.pred[i] <- calcTT(predicted$Site[i], predicted$Chickpea_SowingDate[i], predicted$Chickpea_FloweringDAS[i])
  predicted$MaturityTT.pred[i] <- calcTT(predicted$Site[i], predicted$Chickpea_SowingDate[i], predicted$Chickpea_MaturityDAS[i])
}

#pdf("checkPhenology.pdf",width = 8, height=5)

df.chickpea <- predicted %>%
  rename(BuddingDAS.pred = Chickpea_BuddingDAS, 
         BuddingDAE.pred = Chickpea_BuddingDAE, 
         PoddingDAS.pred = Chickpea_PoddingDAS,
         FloweringDAS.pred = Chickpea_FloweringDAS,
         MaturityDAS.pred = Chickpea_MaturityDAS) %>%
  merge(observed %>% 
          select(id, AgronomyTrt, BuddingDAE.obs, BuddingDAS.obs, PoddingDAS.obs, FloweringDAS.obs, MaturityDAS.obs,
                 EmergPP.obs,
                 BuddingTT.obs, BuddingVT.obs, BuddingPP.obs, BuddingPP_250.obs, PoddingTT.obs, PoddingPP.obs, 
                 FloweringTT.obs, MaturityTT.obs)) %>%
  mutate(BuddingDASResidual = BuddingDAS.pred - BuddingDAS.obs,
         PoddingDASResidual = PoddingDAS.pred - PoddingDAS.obs,
         FloweringDASResidual = FloweringDAS.pred - FloweringDAS.obs,
         MaturityDASResidual = MaturityDAS.pred - MaturityDAS.obs) %>%
  filter (Variety %in%  c( "PBA_Drummond", "CBA_Captain","PBA_HatTrick" ,"PBA_Striker"))

# Photoperiod - high/low in each site
df <- df.chickpea%>% 
  filter(BuddingTT.obs > 0) %>%
  group_by(SiteName) %>%
  mutate(PPEmerg = ifelse(EmergPP.obs > median(EmergPP.obs), "long", "short"))

#ggplot(df) +
#  geom_boxplot(aes(x=SiteName, y=EmergPP.obs, fill=TOS)) + 
#  labs(title="Photoperiod at emergence (obs)", y="hrs")

#dfs <- df %>% select(SiteName, BuddingPP.obs, BuddingTT.obs, TOS, Variety, WaterTrt, Year)
#save(dfs, file="buddTT.RData")
#library(dplyr)
#library(ggplot2)
#library(plotly)
#load(file="buddTT.RData")

g<- ggplot(df, aes(colour=Year, x=BuddingPP.obs, y=BuddingTT.obs)) +
  geom_point(aes(label=TOS,label1 = SiteName, label2=Variety, label3=WaterTrt,
                 label4=Year)) + 
  geom_hline(yintercept = 650, colour="grey") +
  geom_line(aes(group=interaction(SiteName, TOS, Variety))) + 
  labs(title="TT, PP at budding (obs - site+TOS+Cv)", y="Sum(TT) since emerg", x="Daylength (h)") + 
  scale_x_reverse() +
  theme_minimal()
#print(g)
#ggplotly(g)

g<- ggplot(df, aes(colour=Year, x=EmergPP.obs, y=BuddingTT.obs)) +
  geom_point(aes(label=TOS,label1 = SiteName, label2=Variety, label3=WaterTrt,
                 label4=Year)) + 
  geom_line(aes(group=interaction(SiteName, TOS, Variety))) + 
  labs(title="TT, PP at emergence (obs - site+TOS+Cv)", y="Sum(TT) since emerg", x="Daylength (h)") + 
  scale_x_reverse() +
  theme_minimal()
#print(g)
#ggplotly(g)

#rate of change in daylength?? fixme

g<- ggplot(df, aes(colour=Year, x=BuddingVT.obs, y=BuddingTT.obs)) +
  geom_point(aes(label=TOS,label1 = SiteName, label2=Variety, label3=WaterTrt,
                 label4=Year)) + 
  geom_line(aes(group=interaction(SiteName, TOS, Variety))) + 
  labs(title="Thermal time, VT at budding (obs)", y="Sum(TT)", x="Vernal Hrs (h)") + 
  scale_x_reverse() +
  theme_minimal()
#print(g)
#ggplotly(g)

# How well can a lm do?
mdl <- lm(BuddingDAE.obs ~ BuddingTT.obs + EmergPP.obs, data = df)
autoplot(mdl, label.size = 3)

# Adding VT reduces residuals
mdl <- lm(BuddingDAE.obs ~ BuddingTT.obs + EmergPP.obs + BuddingVT.obs, data = df)
autoplot(mdl, label.size = 3)

df.mp <- cbind(df[!is.na(df$EmergPP.obs),], 
               predict(mdl, interval = 'confidence'), 
               res = residuals(mdl))

# plot the residuals
ggplot(df.mp, aes(y=fit, x=BuddingDAE.obs)) + 
  geom_ribbon(aes(ymax=upr, ymin=lwr), colour="blue") +
  coord_obs_pred() +
  geom_point(aes(colour = SiteName)) +  # SiteName TOS, Variety, WaterTrt
  labs(title='lm fit vs observed', x='DAS to budding', y='Fit')


gridExtra::grid.arrange(ggplot(df.mp, aes(y=res, x=BuddingDAE.obs)) + 
                          geom_point(aes(colour = SiteName)) +  
                          labs(title='lm residual vs. Duration', x='Days to budding', y='Residuals'), 
                        ggplot(df.mp, aes(y=res, x=BuddingDAE.obs)) + 
                          geom_point(aes(colour = TOS)) +  
                          labs(x='Days to budding', y='Residuals'),
                        ggplot(df.mp, aes(y=res, x=BuddingDAE.obs)) + 
                          geom_point(aes(colour = Variety)) + 
                          labs(x='Days to budding', y='Residuals'),
                        ggplot(df.mp, aes(y=res, x=BuddingDAE.obs)) + 
                          geom_point(aes(colour = WaterTrt)) +
                          labs(x='Days to budding', y='Residuals'),
                        nrow=2)

#mdl %>% 
#  ggplot(aes(.fitted, .resid)) +
#  geom_point() +
#  geom_hline(yintercept = 0)+
#  labs(title='Residual vs. Fitted Values Plot', x='Fitted Values', y='Residuals')
#ggplotly(ggplot(mdl, aes(y=BuddingDAS.obs , x = BuddingTT.obs)) + 
##           geom_point() +
#           geom_smooth(method = "lm", se = FALSE))
           #geom_line(data=data.frame(BuddingDAS.pred = predict(mdl, df), BuddingTT.pred = df$BuddingTT.obs),
           #         aes(y=BuddingDAS.pred , x = BuddingTT.pred))) 

# 500dd after emergence - BuddingPP_500.obs. Constant for each TOS/variety
# find residuals
# find number of leaves.

ggplot(df) +
  geom_boxplot(aes(x=SiteName, y=BuddingVT.obs)) + 
  labs(title="Vern total (to budding)", y="hrs") +
  theme_minimal()

ggplot(df %>% filter(!is.na(PPEmerg))) +
  geom_abline(slope=1, colour="grey") +
  geom_point(aes(x=BuddingDAE.obs, y=BuddingDAE.pred, colour=SiteName, shape=PPEmerg),
             size=3) +
  coord_obs_pred() + 
  labs(title="Chickpea Budding", x="Obs(dae)", y ="Pred (dae)", 
       shape="Daylength\n@emerg", caption = "L/S calculated over entire dataset") + 
  theme_minimal()

g1 <- ggplot(df.chickpea %>% filter(AgronomyTrt == "None") %>%  filter(TrialType == "Detailed")) +
  geom_abline(slope=1, colour="grey") +
  geom_point(aes(x=BuddingDAS.obs, y=BuddingDAS.pred, colour=Variety)) +
  coord_obs_pred() + 
  labs(title="Chickpea Budding", x="Observed (das)", y ="Predicted Apsim (das)") + 
  theme_minimal()
g2 <- ggplot(df.chickpea %>% filter(AgronomyTrt == "None") %>%  filter(TrialType == "Detailed")) +
  geom_abline(slope=1, colour="grey") +
  geom_point(aes(x=BuddingDAS.obs, y=BuddingDAS.pred, colour=SiteName)) +
  coord_obs_pred() + 
  labs(title="Chickpea Budding", x="Observed (das)", y ="Predicted Apsim (das)") + 
  theme_minimal()

gridExtra::grid.arrange(g1, g2, nrow=1)


g3 <- ggplot(df.chickpea %>% filter(AgronomyTrt == "None")) +
  geom_hline(yintercept = 0, colour="grey") +
  geom_point(aes(x=BuddingDAS.obs, y=BuddingDASResidual, colour=Variety)) +
  labs(title="Chickpea Budding", x="Observed (das)", y ="Residual error(days)") + 
  theme_minimal()
g4 <- ggplot(df.chickpea %>% filter(AgronomyTrt == "None")) +
  geom_hline(yintercept = 0, colour="grey") +
  geom_point(aes(x=BuddingDAS.obs, y=BuddingDASResidual, colour=SiteName)) +
  labs(title="Chickpea Budding", x="Observed (das)", y ="Residual error(days)") + 
  theme_minimal()

gridExtra::grid.arrange(g1, g2, g3, g4, nrow=2)

g1 <- ggplot(df.chickpea %>% filter(BuddingTT.obs > 0, AgronomyTrt == "None")) +
  geom_abline(slope=1, colour="grey") +
  geom_point(aes(x=BuddingTT.obs, y=BuddingTT.pred, colour=Variety)) +
  coord_obs_pred() + 
  labs(title="Chickpea Budding", x="Observed (TT)", y ="Predicted (TT)") + 
  theme_minimal()
g2 <- ggplot(df.chickpea%>% filter(BuddingTT.obs > 0,AgronomyTrt == "None")) +
  geom_abline(slope=1, colour="grey") +
  geom_point(aes(x=BuddingTT.obs, y=BuddingTT.pred, colour=SiteName), size=4) +
  coord_obs_pred() + 
  labs(title="Chickpea Budding", x="Observed (TT)", y ="Predicted (TT)") + 
  theme_minimal()
gridExtra::grid.arrange(g1, g2, nrow=1)


g1 <- ggplot(df.chickpea %>% filter(AgronomyTrt == "None") %>%  filter(TrialType == "Detailed")) +
  geom_abline(slope=1, colour="grey") +
  geom_point(aes(x=FloweringDAS.obs, y=FloweringDAS.pred, colour=Variety)) +
  coord_obs_pred() + 
  labs(title="Chickpea Flowering", x="Observed (das)", y ="Predicted (das)")+ 
  theme_minimal()
g2 <- ggplot(df.chickpea %>% filter(AgronomyTrt == "None") %>%  filter(TrialType == "Detailed")) +
  geom_abline(slope=1, colour="grey") +
  geom_point(aes(x=FloweringDAS.obs, y=FloweringDAS.pred, colour=SiteName)) +
  coord_obs_pred() + 
  labs(title="Chickpea Flowering", x="Observed (das)", y ="Predicted (das)")+ 
  theme_minimal()
gridExtra::grid.arrange(g1, g2, nrow=1)


g <- ggplot(df %>%
              filter(PoddingPP.obs > 0) %>%
              mutate(obsTT = PoddingTT.obs - BuddingTT.obs,
                     predTT = PoddingTT.pred - BuddingTT.pred)) +
  #geom_abline(slope=1, colour="grey") +
  #geom_point(aes(x=obs, y=pred, colour=SiteName)) +
  #coord_obs_pred() + 
  ##geom_density(aes(x=pred, fill=SiteName), alpha=0.7) +
  geom_point(aes(x=PoddingPP.obs, y=obsTT)) +
  labs(title="Chickpea Budding : Podding", x="Observed (dTT)", y ="Predicted (dTT)") + 
  scale_x_reverse() +
  theme_minimal()
print(g)

stop()

##########
df.lentil <- predicted %>% filter (Crop=="Lentil") %>%
  rename(BuddingDAS.pred = Lentil_BuddingDAS, 
         PoddingDAS.pred = Lentil_PoddingDAS,
         FloweringDAS.pred = Lentil_FloweringDAS,
         MaturityDAS.pred = Lentil_MaturityDAS) %>%
  merge(observed %>% select(id, BuddingDAS.obs, PoddingDAS.obs, FloweringDAS.obs, MaturityDAS.obs))

g1 <- ggplot(df.lentil) +
  geom_abline(slope=1, colour="grey") +
  geom_point(aes(x=BuddingDAS.obs, y=BuddingDAS.pred, colour=Variety)) +
  coord_obs_pred() + 
  labs(title="Lentil Budding", x="Observed (das)", y ="Predicted (das)") + 
  theme_minimal()
g2 <- ggplot(df.lentil) +
  geom_abline(slope=1, colour="grey") +
  geom_point(aes(x=BuddingDAS.obs, y=BuddingDAS.pred, colour=SiteName)) +
  coord_obs_pred() + 
  labs(title="Lentil Budding", x="Observed (das)", y ="Predicted (das)") + 
  theme_minimal()
gridExtra::grid.arrange(g1, g2, nrow=1)

g1 <- ggplot(df.lentil) +
  geom_abline(slope=1, colour="grey") +
  geom_point(aes(x=FloweringDAS.obs, y=FloweringDAS.pred, colour=Variety)) +
  coord_obs_pred() + 
  labs(title="Lentil Flowering", x="Observed (das)", y ="Predicted (das)")+ 
  theme_minimal()
g2 <- ggplot(df.lentil) +
  geom_abline(slope=1, colour="grey") +
  geom_point(aes(x=FloweringDAS.obs, y=FloweringDAS.pred, colour=SiteName)) +
  coord_obs_pred() + 
  labs(title="Lentil Flowering", x="Observed (das)", y ="Predicted (das)")+ 
  theme_minimal()
gridExtra::grid.arrange(g1, g2, nrow=1)

#dev.off()

cat("simulated, but not in design = ", length(setdiff(predicted$id, NaPA_Design$id )), "\n")
cat("observed, but not in design = ", length(setdiff(observed$id, NaPA_Design$id )), "\n")
cat("designed, but not in simulations = ", length(setdiff(NaPA_Design$id, predicted$id )), "\n")
cat("designed, but not observed = ", length(setdiff(NaPA_Design$id, observed$id )), "\n")
#View(data.frame(d=setdiff(NaPA_Design$id, predicted$id )))

save(NaPA_Design, observed, predicted, df.chickpea, df.lentil, file = "checkPhenology.RData")
