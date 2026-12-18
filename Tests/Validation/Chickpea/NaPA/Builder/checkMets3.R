rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

library(gridExtra)
library(tidyr)
library(dplyr)
library(tidymodels)

DBDir <- "../TeamsFolder-20261216/"

# Generic function to read apsim output files. 
read.apsim <- function(apsim.name) {
  header<<-readLines(apsim.name, n=30)
  if (length(header) == 0 ) {return(NULL)}
  i<-which(grepl("year", header))
  apsim <- fread(apsim.name,skip=i+1,na.strings=c("NA","?"))
  names(apsim) <- unlist(strsplit(trimws(header[i]), " +"))
  return(cbind(file=apsim.name, apsim))
}


Sites<-read_xlsx(paste0(DBDir, 'Database/NaPA_Experiment.xlsx')) %>%
  mutate(metfile = paste0(ExpNo, "_", SiteName, ".met"))

experiment <- Sites[Sites$SiteKey == "2024_WA_Bolgart_Chickpea_Detailed",]

local<-read.apsim( "2024040_Bolgart.met")%>%
  mutate(Date = as.Date(paste(year, day), format = "%Y %j")) %>%
  filter(Date > min(experiment$TOS1) - duration(3, unit="days"),
         Date < min(experiment$TOS1) + duration(6, unit="months")) %>%
  select(-Date)

if (!file.exists("2024040_Bolgart_silo.met")) {
  URL<-paste0('https://www.longpaddock.qld.gov.au/cgi-bin/silo/PatchedPointDataset.php?start=20240101',
              '&finish=20241231&station=10134&format=apsim&username=peter.devoil@uq.edu.au')
  download.file(URL, destfile = "2024040_Bolgart_silo.met" ,mode = 'wb')
}

silo<-read.apsim( "2024040_Bolgart_silo.met") %>%
  mutate(Date = as.Date(paste(year, day), format = "%Y %j")) %>%
  filter(Date > min(experiment$TOS1) - duration(3, unit="days"),
         Date < min(experiment$TOS1) + duration(6, unit="months")) %>%
  select(-Date)

all <- bind_rows(data.frame(source = "silo", silo),
                 data.frame(source = "local", local))
ggplot(all) +
  geom_histogram(aes(x=radn, colour=source, group=source), position="dodge")
ggplot(all) + geom_point(aes(x=day, y=radn, colour=source))
  
df <- data.frame(silo = quantile(lowThresh(silo[[what]], thresh), probs=seq(0,1,by=0.01)),
                      logger = quantile(lowThresh(logger[[what]], thresh), probs=seq(0,1,by=0.01)))
     all[[what]] <- ggplot() + 
       geom_abline(slope=1) +
       geom_point(data=df, aes(x=silo, y=logger)) +
       labs(x="Silo", y="Logger", title=paste(site, what)) +
       coord_obs_pred() + theme_minimal()
dev.off()

