rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

library(gridExtra)
library(tidyr)
library(dplyr)
library(tidymodels)

DBDir <- "../NAPA_Clone/Data/"

# Generic function to read apsim met files. 
read.apsim <- function(apsim.name) {
  header<<-readLines(apsim.name, n=30)
  if (length(header) == 0 ) {return(NULL)}
  i<-which(grepl("year", header))
  apsim <- fread(apsim.name,skip=i+1,na.strings=c("NA","?"))
  names(apsim) <- unlist(strsplit(trimws(header[i]), " +"))
  return(cbind(file=apsim.name, apsim))
}


Sites<-read_xlsx(paste0(DBDir, 'Database/NaPA_Experiment.xlsx')) 

trialDates<-
   bind_rows(
     data.frame(crop="Chickpea", read_xlsx(path=paste0(DBDir, 'Phenology/Analysis/Phenology_Chickpea.xlsx'))),
     data.frame(crop="Lentil", read_xlsx(path=paste0(DBDir, 'Phenology/Analysis/Phenology_Lentil.xlsx'))),
     data.frame(crop="Lupin", read_xlsx(path=paste0(DBDir, 'Phenology/Analysis/Phenology_Lupin.xlsx'))),
     data.frame(crop="Fababean", read_xlsx(path=paste0(DBDir, 'Phenology/Analysis/Phenology_Fababean.xlsx')))) %>%
  merge(Sites %>% select(ExpNo, TOS1)) %>%
  mutate(t0 = as.Date(TOS1),
         t1 = as.Date(ifelse(is.na(Maturity), t0 + 150, as.Date(Maturity)))) %>%
  group_by(ExpNo) %>%
  summarise(t0 = unique(t0),
            t1 = max(t1)) %>%
  select(ExpNo, t0, t1)

Sites %>%
  merge(trialDates) %>%
  pmap(., function(ExpNo, SiteName, Year, t0, t1, ...) {
    g <- read.apsim(paste0(ExpNo, "_", SiteName, ".met")) %>%
      mutate(Date = as.Date(paste(year, day), format= "%Y %j")) %>%
      filter(Date >= t0, Date <= t1) %>%
      ggplot() +
      #geom_histogram(aes(x= radn)) +
      geom_histogram(aes(x= maxt - mint)) +
      labs(title=paste(SiteName, Year))
  })

