rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

DBDir <- "../TeamsFolder-20260909/"

library(apsimx)
library(apsimwise)
library(readxl)
library(dplyr)
library(ggplot2)
library(ggfortify)
library(ggpmisc)
library(plotly)
library(tidymodels)
library(meteor)
library("spatstat.utils") #revcumsum

load("allApsim.RData")

thisCrop <- "Chickpea"

Cultivars <- list(
  "Chickpea" = c("CBA_Captain", "PBA_Drummond", "PBA_HatTrick", "PBA_Striker"),
  "Lentil" = c("PBA_Bolt", "PBA_HallmarkXT", "PBA_Jumbo2", "PBA_KelpieXT"),
  "Fababean" = c("PBA_Amberley", "PBA_Marne", "PBA_Nasma", "PBA_Samira"),
  "Lupin" = c("Mandelup", "PBA_Bateman", "PBA_Jurien", "Wonga")
)

tt_pars <- list(
  "Chickpea" = list(MinTemp = 0, OptTemp = 30, MaxTemp = 40, RefTemp = 0),
  "Lentil"= list(MinTemp = 1.6, OptTemp = 25, MaxTemp = 36, RefTemp = 0),
  "Fababean" = list(MinTemp = 0, OptTemp = 30, MaxTemp = 40, RefTemp = 0),
  "Lupin" = list(MinTemp = 0, OptTemp = 30, MaxTemp = 40, RefTemp = 0))

v_pars <- list( 
  "Chickpea" = list(MinTemp = 0, OptTemp = 4.7, MaxTemp = 14, RefTemp = 0, Beta = 1.0),
  "Lentil" = list(MinTemp = 0, OptTemp = 4.7, MaxTemp = 14, RefTemp = 0, Beta = 1.0),
  "Fababean" = list(MinTemp = 0, OptTemp = 4.7, MaxTemp = 14, RefTemp = 0, Beta = 1.0),
  "Lupin" = list(MinTemp = 0, OptTemp = 4.7, MaxTemp = 14, RefTemp = 0, Beta = 1.0))

# Observations
observed <-   observedPhenology %>%
  merge(NaPA_Design %>% 
          select(id, ExpNo, SiteName, AgronomyTrt, TOSDateJw) %>% 
          unique() %>%
          mutate(SowingDate = as.Date(TOSDateJw, format="%d/%m/%Y"),  # FIXME - Jw is temporary
                 ExpNo = as.character(ExpNo)) %>%
          filter(!is.na(SowingDate)) %>%
          select(- TOSDateJw), 
        by="id") %>%
  pivot_longer(contains("Phenology"), names_sep=".Phenology.", names_to=c("Crop", ".value")) %>%
  filter(Crop == thisCrop) %>%
  filter (Variety %in% Cultivars[[thisCrop]]) %>%
  rename_with(~ paste0(., ".obs"), contains("DAS"))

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


calcThermalTimeNG <- function(maxt, mint, date, latitude, tt_pars){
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

calcVernalTimeNG <- function(maxt, mint, date, latitude, v_pars){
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

metData <- list()

df <- HarvestReport %>%
  separate(Experiment, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove =F) %>%
  filter(Crop == thisCrop) %>%
  merge(NaPA_Experiment %>% select(ExpNo, SiteLatitude), by="ExpNo") %>%
  mutate(metFileName = paste0(ExpNo, "_", SiteName, ".met", sep="")) %>%
  select(ExpNo, metFileName, SiteLatitude) %>%
  unique()

for (i in 1:nrow(df)) {
  metData[[ df$ExpNo[i] ]] <- read.met(df$metFileName[i]) %>%
     mutate(Date = as.Date(paste(year, day), format="%Y %j"),
            tmean = (maxt + mint ) / 2,
            TT = calcThermalTimeNG(maxt, mint, Date, df$SiteLatitude[i], tt_pars[[ thisCrop ]]), 
            VT = calcVernalTimeNG(maxt, mint, Date, df$SiteLatitude[i], v_pars[[ thisCrop ]])) %>%
     filter(Date > as.Date("2019-01-01")) %>%
     select(Date, TT, VT)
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
  if (is.na(DAS)) { return(NA) }
  tAll <- metData[[site]] %>% 
    filter(Date >= start) %>%
    filter(row_number() <= DAS) %>%
    pull(VT)
  return(sum(tAll))
}

# photoperiod on a day after start
calcPP <- function(expno, start, DAS) {
  latitude <- first(NaPA_Experiment$SiteLatitude[NaPA_Experiment$ExpNo == expno])
  pp <- metData[[ expno ]] %>% 
    filter(Date >= start) %>%
    filter(row_number() <= DAS) %>%
    pull(Date)  
  
  if (length(pp) > 0) { return(last(photoperiod(pp, latitude))) }
  return(NA)
}

observed <- observed %>%
  mutate(StartBuddingDAE.obs = NA, 
         StartBuddingVT.obs = NA,
         StartBuddingTT.obs = NA,
         StartBuddingPP.obs = NA,
         StartPoddingTT.obs = NA,
         StartFloweringTT.obs = NA,
         MaturityTT.obs = NA)

for (i in 1:nrow(observed)) {
  observed$StartBuddingDAE.obs[i] = observed$StartBuddingDAS.obs[i] - observed$EmergenceDAS.obs[i]
  observed$StartBuddingTT.obs[i] <- calcTT(observed$ExpNo[i], observed$SowingDate[i] + observed$EmergenceDAS.obs[i], observed$StartBuddingDAE.obs[i])
  observed$StartBuddingVT.obs[i] <- calcVT(observed$ExpNo[i], observed$SowingDate[i] + observed$EmergenceDAS.obs[i], observed$StartBuddingDAE.obs[i])
  observed$StartBuddingPP.obs[i] <- calcPP(observed$ExpNo[i], observed$SowingDate[i] + observed$EmergenceDAS.obs[i], observed$StartBuddingDAS.obs[i])
  
  observed$StartPoddingTT.obs[i] <- calcTT(observed$ExpNo[i], observed$SowingDate[i], observed$StartPoddingDAS.obs[i])
  observed$StartFloweringTT.obs[i] <- calcTT(observed$ExpNo[i], observed$SowingDate[i], observed$StartFloweringDAS.obs[i])
  observed$MaturityTT.obs[i] <- calcTT(observed$ExpNo[i], observed$SowingDate[i], observed$MaturityDAS.obs[i])
}

#pdf("checkPhenology.pdf",width = 8, height=5)

g1 <- ggplot( observed, aes(x=StartBuddingVT.obs, y=StartBuddingTT.obs )) +
  geom_point( aes(colour=SiteName)) + 
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  stat_poly_eq(formula = y ~ x,
               aes(label = paste(after_stat(eq.label), 
                                 after_stat(rr.label), 
                                 sep = "~~~")),
               parse = TRUE) +
  labs(title=thisCrop, x="Vern hrs after emergence", y="TT  after emergence") +
  facet_wrap(~Variety) +
  theme_minimal()
print(g1)

stop()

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
  geom_point(aes(x=StartBuddingDAS.obs, y=StartBuddingDAS.pred, colour=Variety)) +
  coord_obs_pred() + 
  labs(title="Chickpea Budding", x="Observed (das)", y ="Predicted Apsim (das)") + 
  theme_minimal()
g2 <- ggplot(df.chickpea %>% filter(AgronomyTrt == "None") %>%  filter(TrialType == "Detailed")) +
  geom_abline(slope=1, colour="grey") +
  geom_point(aes(x=StartBuddingDAS.obs, y=StartBuddingDAS.pred, colour=SiteName)) +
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
