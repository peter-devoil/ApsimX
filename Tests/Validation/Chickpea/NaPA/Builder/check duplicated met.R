rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

library(gridExtra)
library(tidyr)
library(dplyr)
library(tibbletime)

DBDir <- "~/Dropbox/NAPA_Clone/"

# Generic function to read apsim output files. 
read.apsim <- function(apsim.name) {
  header<<-readLines(apsim.name, n=30)
  if (length(header) == 0 ) {return(NULL)}
  i<-which(grepl("year", header))
  apsim <- fread(apsim.name,skip=i+1,na.strings=c("NA","?"))
  names(apsim) <- unlist(strsplit(trimws(header[i]), " +"))
  return( apsim )
}

for (f in list.files(pattern="^[0-9].*\\.met")) {
  df <- read.apsim(f) %>%
    mutate(Date=as.Date(paste(year, day), format="%Y %j")) 
  
  dt <- df %>% reframe(dt = diff(Date)) %>% pull(dt)
  
  if (any(dt != 1)) {
    cat(f, paste(dt[which(dt != 1)], sep=","), "\n")
    df2 <- distinct(df, Date, .keep_all = T) %>%
      select(-Date) 
    
    file.rename(f, paste0(f, ".orig"))
    cat (paste(header[1:11], collapse="\n"), file = f)
    cat ("year day radn maxt mint rain\n  () () (MJ/m2) (oC) (oC) (mm)\n", file = f, append = T)
    write.table(df2[,c("year","day","radn", "maxt","mint","rain")], 
                file=f, append=T, col.names=F, row.names=F)
  }
}

#f <- "2023031_Warra.met"
