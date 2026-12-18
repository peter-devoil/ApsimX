# Budding

rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R/")

#apsimx_path <- "/home/peter/src/ApsimXNaPA/bin/Debug/net8.0/Models"
apsimx_path <- "/home/uqpdevo1/src/ApsimXNaPA/bin/Debug/net8.0/Models"

source("jsonV8.R")

library(tidyr)
library(apsimx)
library(dplyr)
library(data.table)
library(purrr)
library(stringr)
library(readxl)
library(akima)

library(ParBayesianOptimization)
#devtools::load_all("~/src/ParBayesianOptimization", recompile = TRUE)

# Parameter bounds of optimiser
param_info <-
  list(`JuvY1` = c(300, 600),    
       `Juv_dY2` = c(0, -300),
       `IndY2` = c(0, 120))

mae<- function(a, b) {
  return(sum(abs(a - b)) / length(a))
}

rmsd <- function(a, b) {
  e2<-(a - b) * (a - b)
  rmsdv <- sqrt(sum(e2)/length(e2))
  return(rmsdv)
}

normalise <- function(x, na.rm = FALSE) {
  return((x- min(x)) /(max(x)-min(x)))
}


lossFn <- function (obs, pred) {
  obs <-normalise(obs)
  pred <-normalise(pred)
  
  loss <- NA
  denom <- sum((obs - mean(obs)) * (obs - mean(obs)))
  if (denom != 0) {
     nse <- 1 - sum((obs - pred) * (obs - pred)) / denom 
     # LOSS TRANSFORMATION
     # -------------------------
     # Keep full resolution for good fits
     if (nse >= 0)  {
        loss <- -1.0 * nse
     } else {
        # Smooth squash for poor fits (no hard cap)
        loss <- tanh( -1.0 * nse )
     }
  }
  return(loss)
}

# Write a temporary apsim file, run it, and return an error statistic
doit<- function( par ) {
  stopifnot(length(names(param_info)) == length(par))
  
  pars <- c(paste0("load ", tmp.apsimx))
  pars <- c(pars, paste0("[Replacements].", Variety, ".Command ="))
  
  root <- paste0("[Replacements].", Variety, ".Command += ")
  pars <- c(pars, paste0(root, " [Phenology].Juvenile.Target.XYPairs.X= 0, 40 "))
  pars <- c(pars, paste0(root, " [Phenology].Juvenile.Target.XYPairs.Y= ", 
                         round(par$JuvY1), ",", round(max(0, par$JuvY1 + par$Juv_dY2))))

  pars <- c(pars, paste0(root, " [Phenology].Inductive.Target.XYPairs.X= 15, 18"))
  pars <- c(pars, paste0(root, " [Phenology].Inductive.Target.XYPairs.Y= 120, ", 
                         round(par$IndY2)))

  pars <- c(pars, paste0("save ", tmp.apsimx))
  pars <- c(pars, paste0("run "))
  
  parFile <- gsub(".apsimx", ".par", tmp.apsimx, fixed=T)
  writeLines(paste(pars, sep="\n"), parFile)
  
  dbFile <- gsub(".apsimx", ".db", tmp.apsimx, fixed=T)
  if (file.exists(dbFile)) { file.remove(dbFile) }
  
  apsimExitCode <- system2(apsimx_path, c("--apply", 
                                paste0("\"", getwd(), "/", parFile, "\""), 
                                tmp.apsimx), stdout="", stderr=NULL)
  if (apsimExitCode != 0) {warning(paste0("Apsim exit code = ", apsimExitCode))}
  
  apsim <- tryCatch({ read_apsimx(dbFile, simplify = F) }, error=function(e){cat("dbf=",dbFile, ", e=", e$message, "\n")})

  #df.pred <- apsim$HarvestReport[, c("SimulationName", "Chickpea.Phenology.EmergenceDAS", "Chickpea.Phenology.StartBuddingDAS", "Chickpea.Phenology.StartPoddingDAS", "Chickpea.Phenology.StartFloweringDAS")]
  #df.obs <-  read_xlsx("Observed.xlsx", sheet="observedPhenology")[, c("SimulationName", "Chickpea.Phenology.EmergenceDAS", "Chickpea.Phenology.StartBuddingDAS", "Chickpea.Phenology.StartPoddingDAS", "Chickpea.Phenology.StartFloweringDAS")]
  df.pred <- apsim[, c("SimulationName", "Chickpea.Phenology.StartBuddingDAS")]
  df.obs <-  read_xlsx("Observed.xlsx", sheet="observedPhenology")[, c("SimulationName", "Chickpea.Phenology.StartBuddingDAS")]
  
  result <- df.pred %>% 
    left_join(df.obs, by = c("SimulationName"), suffix = c(".obs", ".pred")) %>%
    select(-SimulationName)
  
  if (any(is.na(result))) { warning(paste0("NAs found for pars = ", paste(par, collapse=",")))}
  return(result)
}

doit1<- function( par ) {
  df <- doit(par)
  if(any(is.na(df)) | nrow(df) == 0) {
    #cat("NAs found in ", paste(par, collapse = ","))
    df <- df %>% filter(complete.cases( . )) 
    # return(-1000)
  }
  
  result <- lossFn(df$Chickpea.Phenology.StartBuddingDAS.obs, 
                   df$Chickpea.Phenology.StartBuddingDAS.pred)
  return( result )
}

#doit2<- function( par ) {
#  res <- doit(par)
#  df <- readIt(res$HarvestReport)
#  return( list(rmsd = rmsd(df$Chickpea.Phenology.StartBuddingDAS.obs, df$Chickpea.Phenology.StartBuddingDAS.pred),
#               mae = mae(df$Chickpea.Phenology.StartBuddingDAS.obs, df$Chickpea.Phenology.StartBuddingDAS.pred)))
#}


NaPA_orig <- jsonManip("NaPA.apsimx")
for (rep in c("Static", "SoilReport", "DailyReport", "DevelReport", "Cultivars", "ObsPred", "Observed")) {
  for (p in rev(paths(NaPA_orig, paste0("$..[?(@.Name=='", rep, "')]")))) {
     delete.jsonManip(NaPA_orig, paste0(unlist(p), collapse = "."))
  }
} 


for (Variety in  c( "PBA_Drummond", "CBA_Captain","PBA_HatTrick" ,"PBA_Striker")) {
  simln <- jsonClone(NaPA_orig)

  appendChild(simln,  "$..[?(@.Name=='Replacements')].Children",  list(
     "$type" = "Models.PMF.Cultivar, Models",
     "Command" = list(),
     "Name" = Variety,
     "ResourceName" = NA,
     "Children"= list(),
     "Enabled"= TRUE,
     "ReadOnly"= FALSE))

  # only detailed chickpea trials
  for (expt in rev(paths(simln, paste0("$..[?(@.$type=='Models.Factorial.Experiment, Models')].Name")))) {
    Name <- getValue(simln, paste0(unlist(expt), collapse = "."), result="object")
    if (!grepl("Chickpea_Detailed", Name)) {
      delete.jsonManip(simln, paste0(unlist(expt[-1 * length(expt)]), collapse = "."))
    } 
  }

  # only want 1 cultivar
  for (varieties in rev(paths(simln, "$..[?(@.Name=='Variety')].Specification"))) {
    str <- getValue(simln, paste0(unlist(varieties), collapse = "."), result="object")
    thisVars <- NULL
    for (v in Variety) { # "PBA_HatTrick"
      if(grepl(v, str, fixed=T)) {
        thisVars <- c(thisVars, v)
      }
    }
    if (length(thisVars > 0)) {
      setValue(simln, paste0(unlist(varieties), collapse = "."), 
             paste0("[Manager].Script.Variety = ", paste(thisVars, collapse=",")))
    } else {
      setValue(simln, paste0(unlist(varieties), collapse = "."), "")
    }
  }

  tmp.apsimx <- tempfile(pattern = "NaPA", tmpdir = ".", fileext = ".apsimx")
  writeLines(getValue(simln, "", result="string"), tmp.apsimx)
  
  #debugonce(bayesOpt)
  de <- bayesOpt( function(JuvY1, Juv_dY2, IndY2) { list(Score = doit1(list(JuvY1 = JuvY1, Juv_dY2 = Juv_dY2, IndY2 = IndY2))) }, 
                  bounds=param_info, 
                  saveFile = gsub(".apsimx", ".RDS", tmp.apsimx, fixed=T),
                  initPoints = 50,
                  iters.n = 40,
                  iters.k = 1,
                  acq = "ei",
                  gsPoints = 8,
                  parallel = FALSE,
                  errorHandling = "continue",
                  verbose = 2)
  
  for (f in list.files(pattern = paste0("^", str_remove(str_remove(tmp.apsimx, ".apsimx"), "./"), "\\."))) {
    file.remove(f)
  }

  save(de, file=paste0("optimx6-", Variety, ".RData") )
}

stop()

g <- list()
for (Variety in  c( "PBA_Drummond", "CBA_Captain","PBA_HatTrick" ,"PBA_Striker")) {
  load(paste0("optimx6-", Variety, ".RData"))
  intrp <- interp(de$scoreSummary$ShootLag, 
                  de$scoreSummary$ShootRate, 
                  de$scoreSummary$Score,
                  xo = seq(param_info$ShootLag[1], param_info$ShootLag[2], length=100),
                  yo = seq(param_info$ShootRate[1], param_info$ShootRate[2], length=100),
                  extrap=F)
  df <- data.frame(ShootLag = rev(rep(intrp$x, each=length(intrp$y))), 
                   ShootRate= rev(rep(intrp$y,length(intrp$x))), 
                   Score=as.vector(intrp$z)) %>%
    filter(complete.cases( . ))
 
  g[[Variety]] <- 
    ggplot(df, aes(ShootLag, ShootRate, z=Score)) + 
    geom_contour_filled(bins=10) + #fill = after_stat(level)
    geom_point(data=de$scoreSummary, colour="grey") + 
    geom_point(data=de$scoreSummary[which.max(de$scoreSummary$Score),], 
               colour="red", size=2) +
    labs(title=Variety) +
    theme_minimal()
}
  
gridExtra::arrangeGrob(as.vector(g))
