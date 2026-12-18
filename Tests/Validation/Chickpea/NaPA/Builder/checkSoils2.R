rm(list=ls())
setwd("~/work/Projects/GRDC NaPA 2022/NaPA-R")

DBDir <- "~/Dropbox/NAPA_Clone/"

library(apsimx)
library(readxl)
library(dplyr)
library(ggplot2)
library(tidymodels)
library(shiny)

# Find the experiments from design (all plots)
design <- read_xlsx(paste0(DBDir, 'Database/NaPA_Design.xlsx'), guess_max = 5000)%>%
  mutate(SiteKey = `Experiments::SiteKey`) %>%
  separate(SiteKey, sep="_", into=c("Year", "State", "SiteName", "Crop", "TrialType"), remove =F) %>%
  mutate(Agronomy = AgronomyTrt,
         TOS=paste0("TOS", TOS),
         WaterTrt = case_match(WaterTrt, 
                               c(NA, "#N/A") ~ "None",
                               c("Dry", "Dryland", "Semi_Dry") ~ "Dryland",
                               c("RainFed", "Rainfed") ~ "Rainfed",
                               c("Fully_Irrigated","Irrigated") ~ "Irrigated"),
         Variety = case_match(Variety,
                              c("Genesis_90", "Genesis_90_W") ~ "Genesis_090",
                              c("PBA_HatTrick_W") ~ "PBA_HatTrick",
                              "PBA_Jumbo_2" ~ "PBA_Jumbo2",
                              .default = Variety),
         id = tolower(paste(SiteKey, TOS, Variety, WaterTrt, sep = "_")),
         id = ifelse(is.na(Agronomy), id, paste0(id, "_", tolower(Agronomy)))) %>%
  select(-c(PlotType, PlotNo, PairPlotNo, BlockNo, NBlockNo, 
            CropBlockNo, MainPlotNo, SubPlotNo, SubSubPlotNo, 
            IrrigationBlockNo, PlotPosition, DuplicateNo, FieldColNo, FieldRowNo, ExpColNo, ExpRowNo, 
            WalkingOrderNo,BarcodeCalc) ) %>%
  unique() %>%
  mutate(StateSiteName = paste(design$State, design$SiteName, sep="_"))



doitSoil <- function(experiment, key) {
  dbf <- paste0(key$SiteKey, ".db")
  df <- tryCatch({ read_apsimx(dbf, simplify = F)$SoilReport }, error=function(e){cat("dbf=",dbf, ", e=", e$message, "\n")})
  
  if (!is.null(df)) {
    df <- df %>% 
      rename_with(function(x) {gsub("\\)$", "", x)}) %>%
      mutate(Date = as.Date(Date))
    
    df <- df %>% select(id, Date, event, PAW_800mm, contains("sw")) %>% unique() %>%
      pivot_longer(cols=starts_with("sw"), 
                   names_to=c(".value", "layer"),
                   names_sep="\\(") %>% 
      mutate(layer=as.numeric(layer)) %>%
      group_by(id) %>%
      arrange(layer) 
  }  
  return(df)
}

# Read in soil of each experiment
doitStatic <- function(experiment, key) {
  dbf <- paste0(key$SiteKey, ".db")
  df <- tryCatch({ read_apsimx(dbf, simplify = F)$Static }, error=function(e){cat("dbf=",dbf, ", e=", e$message, "\n")}) 
  
  if (!is.null(df)) {
    df <- df %>% rename_with(function(x) {gsub("\\)$", "", x)}) 
    
    s1 <- merge(df %>% select(id, contains("Thickness")) %>% unique() %>%
                  pivot_longer(cols=starts_with("Thickness"), 
                               names_to=c(".value", "layer"),
                               names_sep="\\("), 
                df %>% select(id, contains("AirDry")) %>% unique() %>%
                  pivot_longer(cols=starts_with("AirDry"), 
                               names_to=c(".value", "layer"),
                               names_sep="\\("), 
                by = c("id", "layer")) %>% unique()
    s1 <- merge(s1,
                df %>%  select(id, contains("LL15")) %>% unique() %>%
                  pivot_longer(cols=starts_with("LL15"), 
                               names_to=c(".value", "layer"),
                               names_sep="\\("), 
                by = c("id", "layer")) %>% unique()
    s1 <- merge(s1,
                df %>%  select(id, contains("CLL")) %>% unique() %>%
                  pivot_longer(cols=contains("CLL"), 
                               names_to=c(".value", "layer"),
                               names_sep="\\("), 
                by = c("id", "layer"))
    s1 <- merge(s1,
                df %>% select(id, contains("DUL")) %>% unique() %>%
                  pivot_longer(cols=starts_with("DUL"), 
                               names_to=c(".value", "layer"),
                               names_sep="\\("), 
                by = c("id", "layer"))
    s1 <- merge(s1,
                df %>% select(id, contains("SAT")) %>% unique() %>%
                  pivot_longer(cols=starts_with("SAT"), 
                               names_to=c(".value", "layer"),
                               names_sep="\\("), 
                by = c("id", "layer"))
    df <- s1 %>% 
      mutate(layer=as.numeric(layer)) %>%
      group_by(id) %>%
      arrange(layer) %>%
      mutate(depth=cumsum(Thickness))
  }  
  return(df)
}

static <- design %>%
  group_by(SiteKey) %>%
  group_map(doitStatic) %>%
  rbindlist(fill=T) 

soil <- design %>%
  group_by(SiteKey) %>%
  group_map(doitSoil) %>%
  rbindlist(fill=T)



# Define UI for application that draws a histogram
ui <- fluidPage(
  
  # Application title
  titlePanel("Soil Water"),
  
  # Sidebar with a slider input for number of bins 
  sidebarLayout(
    sidebarPanel(
      selectInput("year", "Year", unique(design$Year)),
      selectInput("site", "Site", unique(paste(design$State, design$SiteName))),
      selectInput("crop", "Crop", c("Chickpea", "Fababean", "Lentil", "Lupin")),
      selectInput("type", "Type", c("Detailed", "Satellite", "Mixed")),
      selectInput("tos", "TOS", c("TOS1", "TOS2")),
      selectInput("variety", "Variety", c("PBA_Jumbo2")),
      selectInput("water", "Water", c("dryland")),
      selectInput("agron", "Agronomy", c("NA"))
    ),
    
    # Show a plot of the generated distribution
    mainPanel(
      plotOutput("distPlot")
    )
  )
)

# Define server logic required to draw a histogram
server <- function(input, output, session) {
  sites = reactive({
    myYear = input$year
    design %>% 
      filter(Year == myYear) %>%
      pull(StateSiteName) %>%
      unique()
  })  
  observe({ updateSelectInput(session, "site", choices = sites())})
  
  crops = reactive({
    myExperiment = paste(input$year, input$site, sep="_")
    design %>% 
      mutate(yearSite = paste(Year, StateSiteName, sep="_")) %>%
      filter(yearSite == myExperiment) %>%
      pull(Crop) %>%
      unique()
  })
  observe({ updateSelectInput(session, "crop", choices = crops())})

  types = reactive({
    myExperiment = paste(input$year, input$site, input$crop, sep="_")
    design %>% 
      mutate(yearSite = paste(Year, StateSiteName, Crop, sep="_")) %>%
      filter(yearSite == myExperiment) %>%
      pull(TrialType) %>%
      unique()
  })
  
  observe({ updateSelectInput(session, "type", choices = types()) })
  
  toss = reactive({
    myExperiment = paste(input$year, input$site, input$type, input$crop, sep="_")
    design %>% 
      mutate(yearSite = paste(Year, StateSiteName, TrialType, Crop, sep="_")) %>%
      filter(yearSite == myExperiment) %>%
      pull(TOS) %>%
      unique()
  })
  observe({ updateSelectInput(session, "tos", choices = toss()) })

  varieties = reactive({
    myExperiment = paste(input$year, input$site, input$type, input$crop, sep="_")
    design %>% 
      mutate(yearSite = paste(Year, StateSiteName, TrialType, Crop, sep="_")) %>%
      filter(yearSite == myExperiment) %>%
      pull(Variety) %>%
      unique()
  })
  observe({ updateSelectInput(session, "variety", choices = varieties()) })

  waters = reactive({
    myExperiment = paste(input$year, input$site, input$type, input$crop, sep="_")
    design %>% 
      mutate(yearSite = paste(Year, StateSiteName, TrialType, Crop, sep="_")) %>%
      filter(yearSite == myExperiment) %>%
      pull(WaterTrt) %>%
      unique()
  })
  observe({ updateSelectInput(session, "water", choices = waters()) })

  agrons = reactive({
    myExperiment = paste(input$year, input$site, input$type, input$crop, sep="_")
    res = design %>% 
      mutate(yearSite = paste(Year, StateSiteName, TrialType, Crop, sep="_")) %>%
      filter(yearSite == myExperiment) %>%
      pull(Agronomy) %>%
      unique()
    res[is.na(res)] = "NA"
    res
  })
  observe({ updateSelectInput(session, "agron", choices = agrons()) })
  
  output$distPlot <- renderPlot({
    myId <- paste(input$year, gsub(" ", "_", input$site, fixed=T), 
             input$crop, input$type, input$tos, input$variety, 
             input$water, sep="_")
    if (input$agron != "NA") {myId <- paste0(myId, "_", input$agron)}
    myId <- tolower(myId)
      
    cat("id=" , myId, "\n")
    soil %>% 
      filter(id == myId,
             event == "Flowering") %>%
      merge(static %>% filter(id == myId), by=c("id", "layer")) %>%
      ggplot(aes(x=-1 * depth)) + 
      geom_line(aes(y = AirDry), colour="brown") +
      #geom_line(data=static, aes(y = LL15), colour="green") +
      geom_line(aes(y = Lentil_CLL), colour="green") +
      geom_line(aes(y = DUL), colour="blue") +
      geom_line(aes(y = SAT), colour="red") +
      geom_line(aes(y=sw)) +
      labs(x = "Depth", y="sw (mm/mm)") + 
      coord_flip() +
      theme_minimal()
  })
}

# Run the application 
shinyApp(ui = ui, server = server)
