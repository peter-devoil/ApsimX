rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

DBDir <- "../TeamsFolder-20260909/"

library(apsimx)
library(apsimwise)
library(readxl)
library(dplyr)
library(ggplot2)
library(ggfortify)
library(plotly)
library(tidymodels)
library(meteor)
library("spatstat.utils") #revcumsum

load("allApsim.RData")

# Simulations
predicted <- HarvestReport %>%
  separate(Experiment, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove =F, fill="right") %>%
  #filter(Crop=="Chickpea" | Crop == "Mixed") %>%
  mutate(HarvestDate = as.Date(Clock.Today),
         SowingDate = as.Date(Chickpea.SowingDate))

# Observations
observed <-   observedPhenology %>%
  merge(NaPA_Design %>% 
          select(id, ExpNo, AgronomyTrt, TOSDateJw) %>% 
          unique() %>%
          mutate(SowingDate = as.Date(TOSDateJw, format="%d/%m/%Y"),  # FIXME - Jw is temporary
                 ExpNo = as.character(ExpNo)) %>%
          filter(!is.na(SowingDate)) %>%
          select(- TOSDateJw), 
        by="id") %>%
  pivot_longer(contains("Phenology"), names_sep=".Phenology.", names_to=c("Crop", ".value")) %>%
  filter(Crop == "Chickpea") %>%
  rename_with(~ paste0(., ".obs"), contains("DAS"))

df <-read_xlsx(path=paste0(DBDir, '/Database/NaPA_Partitioning.xlsx')) %>%
  separate(`Experiments::SiteKey`, sep="_", into=c("Year", "State", "Site", "Crop", "TrialType"), remove =F) %>%
  mutate(TOS=paste0("TOS", `Design::TOS`),
         AgronomyTrt = case_when(is.na(`Design::AgronomyTrt`) ~ "None", T ~ `Design::AgronomyTrt`),
         id = tolower(paste( Year, State, Site, Crop, TrialType, TOS, `Design::Variety`, `Design::WaterTrt`, sep = "_")),
         id = ifelse(AgronomyTrt =="None", id, paste0(id, "_", tolower(AgronomyTrt)))) %>%
  filter(!is.na(Node_count) | !is.na(Branch_count | !is.na(Leaf_count)) )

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

tt_pars <- list(MinTemp = 0, OptTemp = 30, MaxTemp = 40, RefTemp = 0) 
v_pars <- list(MinTemp = 0, OptTemp = 4.7, MaxTemp = 14, RefTemp = 0, Beta = 1.0)

metData <- list()

df <- HarvestReport %>%
  separate(Experiment, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove =F) %>%
  merge(NaPA_Experiment %>% select(ExpNo, SiteLatitude), by="ExpNo") %>%
  mutate(metFileName = paste0(ExpNo, "_", SiteName, ".met", sep="")) %>%
  select(ExpNo, metFileName, SiteLatitude) %>%
  unique()

for (i in 1:nrow(df)) {
  metData[[ df$ExpNo[i] ]] <- read.met(df$metFileName[i]) %>%
     mutate(Date = as.Date(paste(year, day), format="%Y %j"),
            tmean = (maxt + mint ) / 2,
            TT = calcThermalTimeNG(maxt, mint, Date, df$SiteLatitude[i]), 
            VT = calcVernalTimeNG(maxt, mint, Date, df$SiteLatitude[i])) %>%
     filter(Date > as.Date("2019-01-01")) %>%
     select(Date, TT, VT)
}

#ggplot(rbindlist(metData, idcol="ExpNo")) + geom_point(aes(VT_NG, VT)) + geom_abline(slope=1, colour="red") + facet_wrap(~ExpNo)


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

observed$StartBuddingDAE.obs <- NA
observed$StartBuddingVT.obs <- NA
observed$StartBuddingTT.obs <- NA
observed$StartPoddingTT.obs <- NA
observed$StartFloweringTT.obs <- NA
observed$MaturityTT.obs <- NA

for (i in 1:nrow(observed)) {
  observed$StartBuddingDAE.obs[i] = observed$StartBuddingDAS.obs[i] - observed$EmergenceDAS.obs[i]
  observed$StartBuddingTT.obs[i] <- calcTT(observed$ExpNo[i], observed$SowingDate[i] + observed$EmergenceDAS.obs[i], observed$StartBuddingDAE.obs[i])
  observed$StartBuddingVT.obs[i] <- calcVT(observed$ExpNo[i], observed$SowingDate[i] + observed$EmergenceDAS.obs[i], observed$StartBuddingDAE.obs[i])

  observed$StartPoddingTT.obs[i] <- calcTT(observed$ExpNo[i], observed$SowingDate[i], observed$StartPoddingDAS.obs[i])
  observed$StartFloweringTT.obs[i] <- calcTT(observed$ExpNo[i], observed$SowingDate[i], observed$StartFloweringDAS.obs[i])
  observed$StartMaturityTT.obs[i] <- calcTT(observed$ExpNo[i], observed$SowingDate[i], observed$MaturityDAS.obs[i])
}

#pdf("checkPhenology.pdf",width = 8, height=5)

df.chickpea <- predicted %>%
  rename(StartBuddingDAS.pred = Chickpea.Phenology.StartBuddingDAS, 
         #BuddingDAE.pred = Chickpea_BuddingDAE, 
         StartPoddingDAS.pred = Chickpea.Phenology.StartPoddingDAS,
         FloweringDAS.pred = Chickpea.Phenology.StartFloweringDAS,
         MaturityDAS.pred = Chickpea.Phenology.MaturityDAS) %>%
  merge(observed %>% 
          select(id, AgronomyTrt, BuddingDAE.obs, StartBuddingDAS.obs, StartPoddingDAS.obs, StartFloweringDAS.obs, MaturityDAS.obs,
                 StartBuddingTT.obs, StartBuddingVT.obs, StartPoddingTT.obs, StartFloweringTT.obs, MaturityTT.obs)) %>%
  mutate(BuddingDASResidual = StartBuddingDAS.pred - BuddingDAS.obs,
         PoddingDASResidual = StartPoddingDAS.pred - PoddingDAS.obs,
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
