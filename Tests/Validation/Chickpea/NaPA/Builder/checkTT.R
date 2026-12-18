rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

DBDir <- "~/Dropbox/NAPA_Clone/"

library(apsimx)
library(readxl)
library(dplyr)
library(data.table)
library(ggplot2)
library(ggfortify)
library(plotly)
library(tidymodels)
library(meteor)
library("spatstat.utils") #revcumsum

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

#VTarg <- list(MinTemp = 0, OptTemp = 4.7, MaxTemp = 14, RefTemp = 0)  lentils
VTarg <- list(MinTemp = 0, OptTemp = 2, MaxTemp = 15, RefTemp = 0) 
# Not in chickpea - taken from canola
calcVernalTimeCanola <- function(maxt, mint, croptype = "Chickpea"){
  Xvt <- list(); Yvt <- list()
  Xvt[["Chickpea"]] <- c(0, 2, 8,  15)
  Yvt[["Chickpea"]] <- c(0, 2, 1, 0.0)  # converted fraction -> degree
  calc3Hrly(maxt, mint, Xvt[[croptype]], Yvt[[croptype]])
}



# vvvvvvv cut here
# Wang/Engel as used in NG
WangEngelTempFunction2 <- function(maxt, mint) { # not used 
  MaximumTemperatureWeighting <- 0.5
  Tav <- MaximumTemperatureWeighting * maxt + (1 - MaximumTemperatureWeighting) * mint
  return(WangEngelTempFunction(Tav))
}

# https://github.com/APSIMInitiative/ApsimX/blob/3787815684da28c13467942b9d886fa04f54d4c6/Models/Functions/WangEngelTempFunction.cs#L18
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

sign <- function(z) {
  if (z == 0) {
    return(0)
  } else if (z < 0) {
    return(-1)
  }
  return(1)
}
bound <- function (x, lower, upper) {
  if (x < lower) {
    return(lower)
  } else if (x > upper) {
    return(upper)
  }
  return(x)
}
# https://github.com/APSIMInitiative/ApsimX/blob/3787815684da28c13467942b9d886fa04f54d4c6/APSIM.Shared/Utilities/MetUtilities.cs#L104-L105
# https://github.com/peter-devoil/ApsimX/blob/cce5ad640581609f2cf4e91d5e26e17b9eaac60b/APSIM.Shared/Utilities/MetUtilities.cs#L104-L105
day_length <- function( day,  lat,  sun_angle) {
  #// ------------------------------------------------------------------------
     DEC = 0;
  #// Declination - degrees
   DECr = 0;
  #// Declination - radians
   LATr = 0;
  #// Latitude - radians
   HS = 0;
  #// Hour angle
   sun_alt = 0;
  #// solar altitude
   coshra = 0;
  #// Cosine of hour angle
   slsd = 0;
   clcd = 0;
   altmn = 0;
   altmx = 0;
   alt = 0;
  
  sun_alt = sun_angle * 2.0 * pi / 365.25;
  
  DEC = 23.45 * sin(2.0 * pi / 365.25 * (day - 79.25));
  DECr = DEC * 2.0 * pi / 360.0;
  LATr = lat * 2.0 * pi / 360.0;
  
  if (lat == 90)
  {
    coshra = sign(-DEC) * sign(lat);
  }
  else
  {
    slsd = sin(LATr) * sin(DECr);
    clcd = cos(LATr) * cos(DECr);
    
    altmn = asin(bound(slsd - clcd, -1.0, 1.0));
    altmx = asin(bound(slsd + clcd, -1.0, 1.0));
    alt = bound(sun_alt, altmn, altmx);
    
    #// get cos of the hour angle
    
    coshra = (sin(alt) - slsd) / clcd;
    coshra = bound(coshra, -1.0, 1.0);
  }
  
  HS = acos(coshra);
  return (HS * 2.0 * 24.0 / (2.0 * pi));
}

# https://github.com/APSIMInitiative/ApsimX/blob/3787815684da28c13467942b9d886fa04f54d4c6/Models/Functions/HourlySinPpAdjusted.cs#L62-L63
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
  
  sdts = vector()
  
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
      # PERIOD C Hour between normal time of MaxT and sunset
      #  MinTA is min. temperature, after day considered
    {
      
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
# ^^^^^^^^^^^^^^^ cut here


#TTarg <- list(MinTemp = 1.6, OptTemp = 25, MaxTemp = 36)  lentil
TTarg <- list(MinTemp = 0, OptTemp = 30, MaxTemp = 40, RefTemp = 0) # chickpea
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

# compare a whole bunch of metfiles from all environments
# This is using the above R calculation
if (FALSE) {
  load("allApsim.RData")
  
  metData <- list()
  NaPA_Experiment$StateXSite <- paste0(NaPA_Experiment$State, "_", NaPA_Experiment$SiteName)
  for (site in unique(NaPA_Experiment$StateXSite)) {
    latitude <- first(NaPA_Experiment$SiteLatitude[site == paste0(NaPA_Experiment$State, "_", NaPA_Experiment$SiteName)])
    metData[[ site ]] <- read.met(paste0(site, ".met")) %>%
      mutate(Date = as.Date(paste(year, day), format="%Y %j"),
             tmean = (maxt + mint ) / 2,
             TT = calcDegreeDays(maxt, mint, "Chickpea"),
             TT_NG = calcTimeNG(maxt, mint, Date, latitude, TTarg),
             VT = calcVernalTimeCanola(maxt, mint, "Chickpea"),
             VT_NG = calcTimeNG(maxt, mint, Date, latitude, VTarg),
             PP = photoperiod(Date, latitude)) %>%
      filter(Date > as.Date("2019-01-01")) %>%
      select(Date, tmean, TT, TT_NG, VT, VT_NG, PP)
    if (file.exists(paste0(site,'.logger.met'))) {
      metData[[ site ]] <-   metData[[ site ]] %>% 
        rows_update(read.met(paste0(site,'.logger.met')) %>%
                      mutate(Date = as.Date(paste(year, day), format="%Y %j"),
                             tmean = (maxt + mint ) / 2,
                             TT = calcDegreeDays(maxt, mint, "Chickpea"),
                             TT_NG = calcTimeNG(maxt, mint, Date, latitude, TTarg),
                             VT = calcVernalTimeCanola(maxt, mint, "Chickpea"),
                             VT_NG = calcTimeNG(maxt, mint, Date, latitude, VTarg),
                             PP = photoperiod(Date, latitude)) %>%
                      filter(Date > as.Date("2019-01-01"),
                             ! duplicated(Date)) %>%  # Some duplicates appear in logger data
                      select(Date, tmean, TT, TT_NG, VT, VT_NG, PP),
                    by="Date")
    }
  }
  
  metData <- rbindlist(metData, idcol="site")
  print(ggplot(metData) + 
          geom_point(aes(TT, TT_NG)) + 
          geom_abline(slope=1, colour="red")+ 
          theme_minimal()) 
  
  
  print(ggplot(metData) + 
          geom_point(aes(VT, VT_NG)) + 
          geom_abline(slope=1, colour="red") +
          theme_minimal())
}

# compare daily TT against a NG simulation
######
# https://github.com/peter-devoil/ApsimX/blob/cce5ad640581609f2cf4e91d5e26e17b9eaac60b/Prototypes/Lentil/Lentil.apsimx#L50624
library(apsimx)
latitude <- -27.5436
  
lproto <- read_apsimx("Lentil.db", simplify=F)$DailyReport %>%
  filter(Simulation.Name == "Gatton23TOS1IrrDryCvJumbo2") %>%
  mutate(Date = as.Date(Clock.Today)) %>%
  select(Date, Lentil.Phenology.ThermalTime) 


TTargLentil <- list(MinTemp = 1.6, OptTemp = 25, MaxTemp = 36, RefTemp = 0)
lMet <- read.met("Met/GattonUQ.met") %>%
  mutate(Date = as.Date(paste(year, day), format = "%Y %j"),
         TT_NG = calcTimeNG(maxt, mint, Date, latitude, TTargLentil)) %>%
  merge(lproto, by="Date")
         
print(ggplot(lMet) + geom_point(aes(x=Lentil.Phenology.ThermalTime, y=TT_NG)) + geom_abline(slope=1))
ggplot(lMet) + geom_point(aes(x=Date, y=Lentil.Phenology.ThermalTime - TT_NG)) + geom_abline(slope=1)
