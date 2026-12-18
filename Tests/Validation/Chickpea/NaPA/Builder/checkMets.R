rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

library(gridExtra)
library(tidyr)
library(dplyr)
library(tidymodels)

DBDir <- "~/Dropbox/NAPA_Clone/"

# Generic function to read apsim output files. 
read.apsim <- function(apsim.name) {
  header<<-readLines(apsim.name, n=30)
  if (length(header) == 0 ) {return(NULL)}
  i<-which(grepl("year", header))
  apsim <- fread(apsim.name,skip=i+1,na.strings=c("NA","?"))
  names(apsim) <- unlist(strsplit(trimws(header[i]), " +"))
  return(cbind(file=apsim.name, apsim))
}


Sites<-read_xlsx(paste0(DBDir, 'Database/NaPA_Experiment.xlsx')) 
pdf("checkMets.pdf", width=5, height=5)
lowThresh <- function(x, t) {
  x <- na.omit(x)
  return(x[x > t])
}
for( site in unique(Sites$SiteName)) {
   if (!file.exists(paste0(unique(Sites$State[Sites$SiteName==site]), "_", site,".logger.met"))) { next }
   silo<-read.apsim(paste0(unique(Sites$State[Sites$SiteName==site]), "_", site,".met"))
   logger <- read.apsim(paste0(unique(Sites$State[Sites$SiteName==site]), "_", site,".logger.met"))
   all<- list()
   for(what in c("rain", "radn", "mint", "maxt")) {
     
     thresh <- ifelse (what=="rain", 0.1, -50)
     df <- data.frame(silo = quantile(lowThresh(silo[[what]], thresh), probs=seq(0,1,by=0.01)),
                      logger = quantile(lowThresh(logger[[what]], thresh), probs=seq(0,1,by=0.01)))
     all[[what]] <- ggplot() + 
       geom_abline(slope=1) +
       geom_point(data=df, aes(x=silo, y=logger)) +
       labs(x="Silo", y="Logger", title=paste(site, what)) +
       coord_obs_pred() + theme_minimal()
   }
   grid.arrange(grobs=all, nrow = 2)
}
dev.off()

