##F5595 Final - Flow data relationships final coding 
#Loads,cleans,sums data. 
#Determines relationships. Saves summary data. 
#
#
pacman::p_load(odbc, DBI, dbplyr,
               tidyverse, dplyr,  stringr, #DF manipulation
               DT, openxlsx, readxl,        #Excel
               lubridate, zoo,         #Dates
               slider, #rolling flow
               minpack.lm, quantreg, #curve fit
               sf, shadowtext, extrafont, #mapping
               glmmTMB, purrr, emmeans, car, broom, multcomp, #Analyses
               knitr, kableExtra, scales, gt, gtExtras,
               scales,
               install = TRUE)
#
#
#### Set up ----
#
Flow_date <- as.Date("2023-09-01") # Date to start flow data to cover report period (includes 13 days)
Start_date <- as.Date("2023-10-01") # Report start date. Start 13 days prior for rolling sum, then limit data when cleaning
End_date <- as.Date("2026-09-30") # Report end date
Database <- "Oysters_26-11-02"  #Set the local database to use
Server <- "localhost\\ERICALOCALSQL" #Set the local Server to use
Estuaries <- c("LW")
#
loadfonts(device = "win")
runANDsavePlots <- c("N")
#
#
#
#### Data files ----
#
## Stations
Stations <- readWorkbook("PBC/Data/F5595_Stations.xlsx", sheet = "Sheet1", detectDates = TRUE, check.names = TRUE)
#
## DBHYDRO - raw = daily mean flow
Flow_raw <- readWorkbook("DBHYDRO/Shared_data/LW_Flow.xlsx", sheet = paste0(Estuaries, 'Sum'), 
                         detectDates = TRUE, check.names = TRUE) 
# Clean flow, add 7-day rolling sum & 14-day
Flow_df <- Flow_raw %>% 
  #Get North and South total (sum mean daily) flows
  mutate(North_Flow = rowSums(dplyr::select(., S155_Flow, S44_Flow), na.rm = T),
         South_Flow = rowSums(dplyr::select(., S155_Flow, S41_Flow), na.rm = T)) %>%
  # Sum of daily means
  mutate(Sum7 = slide_index_dbl(.x = LWSum, .i = Date, .f = sum, 
                                .before = days(6)), # Current day + 6 days prior = 7 days total
         Sum14 = slide_index_dbl(.x = LWSum, .i = Date, .f = sum, 
                                 .before = days(13)), # Current day + 13 days prior = 14 days total
         Sum21 = slide_index_dbl(.x = LWSum, .i = Date, .f = sum, 
                                 .before = days(20)),
         Sum28 = slide_index_dbl(.x = LWSum, .i = Date, .f = sum, 
                                 .before = days(28)),
         Sum7_155 = slide_index_dbl(.x = S155_Flow, .i = Date, .f = sum, 
                                    .before = days(6)), # Current day + 6 days prior = 7 days total
         Sum14_155 = slide_index_dbl(.x = S155_Flow, .i = Date, .f = sum, 
                                     .before = days(13)), # Current day + 13 days prior = 14 days total
         Sum21_155 = slide_index_dbl(.x = S155_Flow, .i = Date, .f = sum, 
                                     .before = days(20)),
         Sum28_155 = slide_index_dbl(.x = S155_Flow, .i = Date, .f = sum, 
                                     .before = days(28)),
         Sum7_North = slide_index_dbl(.x = North_Flow, .i = Date, .f = sum, 
                                      .before = days(6)), # Current day + 6 days prior = 7 days total
         Sum14_North = slide_index_dbl(.x = North_Flow, .i = Date, .f = sum, 
                                       .before = days(13)), # Current day + 13 days prior = 14 days total
         Sum21_North = slide_index_dbl(.x = North_Flow, .i = Date, .f = sum, 
                                       .before = days(20)),
         Sum28_North = slide_index_dbl(.x = North_Flow, .i = Date, .f = sum, 
                                       .before = days(28)),
         Sum7_South = slide_index_dbl(.x = South_Flow, .i = Date, .f = sum, 
                                      .before = days(6)), # Current day + 6 days prior = 7 days total
         Sum14_South = slide_index_dbl(.x = South_Flow, .i = Date, .f = sum, 
                                       .before = days(13)), # Current day + 13 days prior = 14 days total
         Sum21_South = slide_index_dbl(.x = South_Flow, .i = Date, .f = sum, 
                                       .before = days(20)),
         Sum28_South = slide_index_dbl(.x = South_Flow, .i = Date, .f = sum, 
                                       .before = days(28))
  )
#
#
Flow_mean_df <- Flow_raw %>% 
  #Get North and South mean flows
  mutate(North_Flow = rowMeans(dplyr::select(., S155_Flow, S44_Flow), na.rm = T),
         South_Flow = rowMeans(dplyr::select(., S155_Flow, S41_Flow), na.rm = T)) %>%
  # Mean daily flows
  mutate(Mean7 = slide_index_dbl(.x = LWSum, .i = Date, .f = mean, 
                                 .before = days(6)), # Current day + 6 days prior = 7 days total
         Mean14 = slide_index_dbl(.x = LWSum, .i = Date, .f = mean, 
                                  .before = days(13)), # Current day + 13 days prior = 14 days total
         Mean21 = slide_index_dbl(.x = LWSum, .i = Date, .f = mean, 
                                  .before = days(20)),
         Mean28 = slide_index_dbl(.x = LWSum, .i = Date, .f = mean, 
                                  .before = days(28)),
         Mean7_155 = slide_index_dbl(.x = S155_Flow, .i = Date, .f = mean, 
                                     .before = days(6)), # Current day + 6 days prior = 7 days total
         Mean14_155 = slide_index_dbl(.x = S155_Flow, .i = Date, .f = mean, 
                                      .before = days(13)), # Current day + 13 days prior = 14 days total
         Mean21_155 = slide_index_dbl(.x = S155_Flow, .i = Date, .f = mean, 
                                      .before = days(20)),
         Mean28_155 = slide_index_dbl(.x = S155_Flow, .i = Date, .f = mean, 
                                      .before = days(28)),
         Mean7_North = slide_index_dbl(.x = North_Flow, .i = Date, .f = mean, 
                                       .before = days(6)), # Current day + 6 days prior = 7 days total
         Mean14_North = slide_index_dbl(.x = North_Flow, .i = Date, .f = mean, 
                                        .before = days(13)), # Current day + 13 days prior = 14 days total
         Mean21_North = slide_index_dbl(.x = North_Flow, .i = Date, .f = mean, 
                                        .before = days(20)),
         Mean28_North = slide_index_dbl(.x = North_Flow, .i = Date, .f = mean, 
                                        .before = days(28)),
         Mean7_South = slide_index_dbl(.x = South_Flow, .i = Date, .f = mean, 
                                       .before = days(6)), # Current day + 6 days prior = 7 days total
         Mean14_South = slide_index_dbl(.x = South_Flow, .i = Date, .f = mean, 
                                        .before = days(13)), # Current day + 13 days prior = 14 days total
         Mean21_South = slide_index_dbl(.x = South_Flow, .i = Date, .f = mean, 
                                        .before = days(20)),
         Mean28_South = slide_index_dbl(.x = South_Flow, .i = Date, .f = mean, 
                                        .before = days(28))
  )
#
## All data = Flow_df, Flow_mean_df
## Report period data 
Flow_dfREP <- Flow_df %>%
  filter(Date >= Flow_date & Date <= End_date)

Flow_mean_dfREP <- Flow_mean_df %>%
  filter(Date >= Flow_date & Date <= End_date)
#
#
#
Sali_raw <- readWorkbook("DBHYDRO/Shared_data/LW_Sali.xlsx", 
                         sheet = paste0(Estuaries, 'AvgMean'), detectDates = TRUE, check.names = TRUE) %>%
  #filter(Date >= Start_date & Date <= End_date) %>%
  mutate(across(matches("^LWL(20|19).*Sali*"), ~ ifelse(.x < 0, NA, .x))) %>%
  rowwise() %>%
  mutate(LWAvgMean = rowMeans(pick(matches("^LWL(20|19).*Sali")), na.rm = TRUE)) %>%
  ungroup()
#
Turb_raw <- readWorkbook("DBHYDRO/Shared_data/LW_Turb.xlsx", 
                         sheet = paste0(Estuaries, 'AvgMean'), detectDates = TRUE, check.names = TRUE) 
  #filter(Date >= Start_date & Date <= End_date)
#
#
## Oysters
LocationID_order <- c("0235", "0236", "0237", "0240", "0241", "0312")
# Connect to Local database server and pull all necessary data, then close connection 
con <- dbConnect(odbc(),
                 Driver = "SQL Server", 
                 Server = Server,
                 Database = Database,
                 Authentication = "ActiveDirectoryIntegrated")

dboFixedLocations <- tbl(con,in_schema("dbo", "FixedLocations")) %>%
  collect() %>% 
  filter(Estuary %in% Estuaries & grepl("^0", FixedLocationID)) %>% 
  filter(EndDate >= Start_date)
# Water quality
hsdbSampleEventWQ <- tbl(con,in_schema("hsdb", "SampleEventWQ")) %>%
  collect() %>% 
  #Create FixedLocationID column and filter to matching IDs
  mutate(FixedLocationID = substring(SampleEventID, 19, 22)) %>% 
  filter(FixedLocationID %in% dboFixedLocations$FixedLocationID & str_detect(SampleEventWQID, 'COLL')) %>% 
  filter(as.Date(substr(SampleEventID, 8, 15), format = "%Y%m%d") > Start_date & as.Date(substr(SampleEventID, 8, 15), format = "%Y%m%d") < End_date)
dboSampleEventWQ <- tbl(con,in_schema("dbo", "SampleEventWQ")) %>%
  collect() %>% 
  #Create FixedLocationID column and filter to matching IDs
  mutate(FixedLocationID = substring(SampleEventID, 19, 22)) %>% 
  filter(FixedLocationID %in% dboFixedLocations$FixedLocationID & str_detect(SampleEventWQID, 'COLL')) %>% 
  filter(as.Date(substr(SampleEventID, 8, 15), format = "%Y%m%d") > Start_date & as.Date(substr(SampleEventID, 8, 15), format = "%Y%m%d") < End_date)
WQ_raw <- left_join(
  rbind((hsdbSampleEventWQ %>% filter(DataStatus == "Proofed" | DataStatus == "Completed")), 
        (dboSampleEventWQ %>% filter(DataStatus == "Proofed"))) %>%
    #Create date columns and Secchi penetration
    mutate(RetDate = as.Date(substring(SampleEventID, 8, 15), format = "%Y%m%d"),
           AnalysisDate = as.Date(floor_date(RetDate, unit = "month"))+14) %>%
    #Filter data to desired columns needed for summary
    dplyr::select(AnalysisDate, RetDate, SampleEventWQID, SampleEventID, FixedLocationID, Salinity, CollectionTime, SampleDepth, TurbidityYSI, Comments) %>% 
    rename(Sal = Salinity) %>%
    #Arrange by station then date
    arrange(match(FixedLocationID, c(LocationID_order)), AnalysisDate),
  #Add simplified StationName 
  dboFixedLocations %>% 
    mutate(StationName = paste0(Estuary, "-", SectionName, StationNumber),
           Site = paste0(Estuary, "-", SectionName)) %>%
    dplyr::select(FixedLocationID, Site, StationName, StationNumber)) %>%
  filter(!if_all(c("Sal"), ~is.na(.)))
#
# Sediment
Sedi_Sites <- c("LW-L", "LW-R")
Sedi_order <- c("LW-L1", "LW-L2", "LW-L3", "LW-R2", "LW-R3", "LW-R4")
Positions <- c("North", "South")
NorthStations <- c("0312", "0235", "0236")
SouthStations <- c("0240", "0241", "0237")
#
hsdbSedi <- tbl(con,in_schema("hsdb", "SedimentTrap")) %>%
  collect() %>% 
  #Create FixedLocationID column and filter to matching IDs
  mutate(FixedLocationID = substring(SampleEventID, 19, 22)) %>% 
  filter(FixedLocationID %in% dboFixedLocations$FixedLocationID) %>%
  filter(as.Date(substr(SampleEventID, 8, 15), format = "%Y%m%d") > Start_date & as.Date(substr(SampleEventID, 8, 15), format = "%Y%m%d") < End_date)
dboSedi <- tbl(con,in_schema("dbo", "SedimentTrap")) %>%
  collect() %>% 
  #Create FixedLocationID column and filter to matching IDs
  mutate(FixedLocationID = substring(SampleEventID, 19, 22)) %>% 
  filter(FixedLocationID %in% dboFixedLocations$FixedLocationID) %>%
  filter(as.Date(substr(SampleEventID, 8, 15), format = "%Y%m%d") > Start_date & as.Date(substr(SampleEventID, 8, 15), format = "%Y%m%d") < End_date)
#
Sedi_raw <- left_join(
  rbind((hsdbSedi %>% filter(DataStatus == "Proofed" | DataStatus == "Completed") %>%
           #Sept 2025 data
           mutate(FilterDryWeight = case_when(grepl("^LWR2509-02", CupSampleID) ~ 3.49, grepl("^LWR2509-03", CupSampleID) ~ 3.40, grepl("^LWR2509-04", CupSampleID) ~ 3.33, TRUE ~ FilterDryWeight), FilterTareWeight = case_when(grepl("^LWR2509-02", CupSampleID) ~ 0, grepl("^LWR2509-03", CupSampleID) ~ 0, grepl("^LWR2509-04", CupSampleID) ~ 0, TRUE ~ FilterTareWeight))), 
        (dboSedi %>% filter(DataStatus == "Proofed"))) %>%
    #Create date columns 
    mutate(RetDate = as.Date(substring(SampleEventID, 8, 15), format = "%Y%m%d"),
           DeployedDate = as.Date(DeployedDate, format = "%Y-%m-%d"),
           AnalysisDate = as.Date(floor_date(RetDate, unit = "month"))+14,
           Position = case_when(FixedLocationID %in% NorthStations ~ "North",
                                FixedLocationID %in% SouthStations ~ "South",
                                TRUE ~ NA),
           TotalDW = (PanDryWeight - PanTareWeight) + (FilterDryWeight - FilterTareWeight),
           Proportion = round((CrucibleDW-TareCrucible)/((PanDryWeight - PanTareWeight) + (FilterDryWeight - FilterTareWeight)),3),
           TotalAsh = case_when(is.na(Proportion) ~(AshWeight - TareCrucible)*(1/PortionofSample), TRUE ~ (AshWeight - TareCrucible)*(1/Proportion)),
           PctOrganic = ((TotalDW-round(TotalAsh,3))/TotalDW)*100,
           OrganicWt = TotalDW*(PctOrganic/100)) %>%
    #Filter data to desired columns needed for summary
    dplyr::select(AnalysisDate, RetDate, DeployedDate, CupSampleID, SampleEventID, FixedLocationID, Position, TotalDW, PctOrganic, OrganicWt) %>% 
    #Arrange by station then date
    arrange(match(FixedLocationID, c(LocationID_order)), AnalysisDate),
  #Add simplified StationName 
  dboFixedLocations %>% 
    mutate(StationName = paste0(Estuary, "-", SectionName, StationNumber),
           Site = paste0(Estuary, "-", SectionName)) %>%
    dplyr::select(FixedLocationID, Site, StationName, StationNumber)) %>% 
  filter(Site %in% Sedi_Sites)
#
DBI::dbDisconnect(con)
#
rm(hsdbSampleEventWQ, hsdbSedi, dboFixedLocations, dboSampleEventWQ, dboSedi, con)
#
#
#
#
#### Clean and combine ----
#
Salinity <- bind_rows(Sali_raw %>% 
                        rename_with(~ sub("(_Sali).*", "\\1", .x)) %>% 
                        dplyr::select(-LWAvgMean) %>%
                        pivot_longer(cols = c(LWL20_Sali, LWL19_Sali),
                                     names_to = c("Station", ".value"),
                                     names_pattern = "(.*)_(.*)") %>%
                        drop_na(Sali) %>%
                        rename(Sal = Sali, AnalysisDate = Analysis_Date),
                      WQ_raw %>% 
                        dplyr::select(AnalysisDate, RetDate, StationName, Sal) %>%
                        mutate(Estuary = "LW") %>%
                        rename(Date = RetDate, Station = StationName))
MeanSalinity <- merge(Salinity %>% 
                        group_by(AnalysisDate, Estuary, Station) %>%
                        summarise(MeanSal = mean(Sal, na.rm = T)) %>%
                        pivot_wider(names_from = "Station", values_from = "MeanSal"),
                      Salinity %>% 
                        left_join(Stations %>% dplyr::select(StationNam, Section), by = c("Station" = "StationNam")) %>%
                        group_by(AnalysisDate, Estuary, Section) %>%
                        summarise(MeanSal = mean(Sal, na.rm = T)) %>%
                        pivot_wider(names_from = "Section", values_from = "MeanSal"))
head(MeanSalinity)
Sal_summ <- Salinity %>%
  group_by(Station) %>%
  rstatix::get_summary_stats(type = c("full"))
#
Turbidity <- bind_rows(Turb_raw %>% 
                         rename_with(~ sub("(_Turb).*", "\\1", .x)) %>% 
                         dplyr::select(-LWAvgMean) %>%
                         pivot_longer(cols = c(LWL20_Turb, LWL19_Turb),
                                      names_to = c("Station", ".value"),
                                      names_pattern = "(.*)_(.*)") %>%
                         mutate(Turb = ifelse(Turb < 0, NA, Turb)) %>%
                         drop_na(Turb) %>%
                         rename(AnalysisDate = Analysis_Date),
                       WQ_raw %>% 
                         dplyr::select(AnalysisDate, RetDate, StationName, TurbidityYSI) %>%
                         mutate(Estuary = "LW") %>%
                         rename(Date = RetDate, Station = StationName, Turb = TurbidityYSI))
MeanTurbidity <- merge(Turbidity %>% 
                         group_by(AnalysisDate, Estuary, Station) %>%
                         summarise(MeanTurb = mean(Turb, na.rm = T)) %>%
                         pivot_wider(names_from = "Station", values_from = "MeanTurb"),
                       Turbidity %>% 
                         left_join(Stations %>% dplyr::select(StationNam, Section), by = c("Station" = "StationNam")) %>%
                         group_by(AnalysisDate, Estuary, Section) %>%
                         summarise(MeanTurb = mean(Turb, na.rm = T)) %>%
                         pivot_wider(names_from = "Section", values_from = "MeanTurb"))
head(MeanTurbidity)
Turb_summ <- Turbidity %>%
  group_by(Station) %>%
  rstatix::get_summary_stats(type = c("full"))
#
#
#
## Sediment data
Sediment_sta <- Sedi_raw %>%
  group_by(AnalysisDate, RetDate, StationName) %>%
  summarise(RateMean = mean(TotalDW/(as.integer(RetDate-DeployedDate)/28), na.rm = T),
            RateSD = sd(TotalDW/(as.integer(RetDate-DeployedDate)/28), na.rm = T),
            PctOrganicMean = mean(PctOrganic, na.rm = T),
            PctOrganicSD = sd(PctOrganic, na.rm = T),
            OrgWtMean = mean(OrganicWt/(as.integer(RetDate-DeployedDate)/28), na.rm = T),
            OrgWtSD = sd(OrganicWt/(as.integer(RetDate-DeployedDate)/28), na.rm = T))
head(Sediment_sta)
#
Sediment_sec <- Sedi_raw %>%
  left_join(Stations %>% dplyr::select(StationNam, Section), by = c("StationName" = "StationNam")) %>%
  group_by(AnalysisDate, RetDate, Section) %>%
  summarise(RateMean = mean(TotalDW/(as.integer(RetDate-DeployedDate)/28), na.rm = T),
            RateSD = sd(TotalDW/(as.integer(RetDate-DeployedDate)/28), na.rm = T),
            PctOrganicMean = mean(PctOrganic, na.rm = T),
            PctOrganicSD = sd(PctOrganic, na.rm = T),
            OrgWtMean = mean(OrganicWt/(as.integer(RetDate-DeployedDate)/28), na.rm = T),
            OrgWtSD = sd(OrganicWt/(as.integer(RetDate-DeployedDate)/28), na.rm = T))
#
head(Sediment_sec)
Sedi_summ <- Sediment_sta %>%
  group_by(StationName) %>%
  rstatix::get_summary_stats(RateMean, type = c("full"))
#
OrgW_summ <- Sediment_sta %>%
  group_by(StationName) %>%
  rstatix::get_summary_stats(OrgWtMean, type = c("full"))
#
OrgP_summ <- Sediment_sta %>%
  group_by(StationName) %>%
  rstatix::get_summary_stats(PctOrganicMean, type = c("full"))

#
#
#
#### Station map ----
#
FL_outline <- st_read("PBC/Data/FL_Outlines/FL_Outlines.shp")
#
Stations_sf <- st_as_sf(Stations, 
                        coords = c("Long", "Lat"), 
                        crs = 4326) # Start with WGS 84
# Map with or without station lavbels
ggplot()+
  geom_sf(data = FL_outline)+
  #Individual station points if grouping:
  geom_sf(data = Stations_sf, aes(color = Source, shape = Source), alpha = 0.8, size = 4)+
  #Station labels - DBHydro
  geom_shadowtext(data = Stations %>% filter(Source != "Oysters"), 
                  aes(Long, Lat, label = StationNam),
                  nudge_x = -0.009, nudge_y = 0, # ADJUST AS NEEDED
                  size = 3.5, fontface = "bold", family = "Arial", hjust = 1,
                  color = "black", bg.color = "white")+
  #Station labels - FWRI
  geom_shadowtext(data = Stations %>% filter(Source == "Oysters"), 
                  aes(Long, Lat, label = StationNam),
                  nudge_x = 0.009, nudge_y = 0, # ADJUST AS NEEDED
                  size = 3, fontface = "bold", family = "Arial", hjust = 0,
                  color = "black", bg.color = "white")+theme_classic()+
  scale_color_manual(values = c("#333333", "#D55E00"))+
  scale_shape_manual(values = c(16, 15))+
  theme(panel.border = element_rect(color = "black", fill = NA), 
        axis.title = element_text(size = 12, color = "black"), 
        axis.text =  element_text(size = 10, color = "black"))+
  coord_sf(xlim = c(-80.15, -79.95),
           ylim = c(26.5, 26.85),  
           crs = 4326)
#1100 * ##
#
#
#
#### Output cleaned data ----
#
# Create workbook
wb <- createWorkbook()

# Add each data frame to its own worksheet
addWorksheet(wb, "Flow_df")
writeData(wb, "Flow_df", Flow_df)

addWorksheet(wb, "Flow_mean_df")
writeData(wb, "Flow_mean_df", Flow_mean_df)

addWorksheet(wb, "Sali_raw")
writeData(wb, "Sali_raw", Sali_raw)

addWorksheet(wb, "MeanSalinity")
writeData(wb, "MeanSalinity", MeanSalinity)

addWorksheet(wb, "Turb_raw")
writeData(wb, "Turb_raw", Turb_raw)

addWorksheet(wb, "MeanTurbidity")
writeData(wb, "MeanTurbidity", MeanTurbidity)

addWorksheet(wb, "Sediment_sta")
writeData(wb, "Sediment_sta", Sediment_sta)

addWorksheet(wb, "Sediment_sec")
writeData(wb, "Sediment_sec", Sediment_sec)

# Save workbook
saveWorkbook(
  wb,
  file = "PBC/Data/LWL_WQ_Data_report.xlsx",
  overwrite = TRUE
)
#
rm(wb, Salinity, Sedi_raw, WQ_raw)
#
#
#
#
#### Themes and functions ----
#
#
base_theme <- ggplot2::theme_classic() +
  ggplot2::theme(
    axis.title = element_text(size = 20, face = "bold", color = "black", family = "Arial"),
    axis.text = ggplot2::element_text(size = 18, family = "Arial", color = "black"),
    axis.text.x = element_text(margin = margin(t=0.25, r=0.5, b=0, l=0.5, unit = "cm")), #unit(c(0.25, 0.5, 0, 0.5), "cm")), 
    axis.text.y = element_text(margin = margin(t=0, r=0.35, b=0, l=0, unit = "cm")), #unit(c(0, 0.25, 0, 0), "cm")),
    axis.ticks = element_line(color = "black", linewidth = 0.1),
    axis.ticks.length = unit(-0.15, "cm"),
    panel.border = ggplot2::element_rect(color = "black", fill = NA, linewidth = 0.1),
    plot.margin = grid::unit(c(0.05, 0.05, 0.05, 0.05), "cm"),
    plot.title = ggplot2::element_text(margin = ggplot2::margin(b = 5), family = "Arial"),
    plot.caption = ggplot2::element_text(face = "italic", size = 9),
    legend.title = element_text(size = 12, family = "Arial"),
    legend.text = element_text(size = 10, family = "Arial"))
#
scales_cont <- list(
  scale_x_continuous(limits = c(0, NA), 
                     breaks = pretty_breaks(n = 4),
                     expand = expansion(mult = c(0, 0.05))),
  scale_x_continuous(limits = c(0, NA), 
                     breaks = pretty_breaks(n = 4),
                     expand = expansion(mult = c(0, 0.05)))
)
#
#
# Hyperbolic model
fit_flow_models <- function(flow_data, associated_data, flow_col = "Mean_Flow", other_col = "Mean_Salinity"){
  # Assumptions:
  # - flow_data: data frame with columns for Date, Station, and specified flow_col
  # - associated_data: data frame with columns for Date, Station, and specified other_col
  # - The function pairs each associated data station with each flow station by matching on Date
  # - It performs an inner join on Date, so only matching time points are used
  # - Requires at least 4 data points for fitting (to avoid underdetermined models)
  station_col <- "Station"
  time_col <- "Date"
  # Get unique station IDs
  other_stations <- unique(associated_data[[station_col]])
  flow_stations <- unique(flow_data[[station_col]])
  # Initialize a list to store results
  results <- list()
  data_lookup <- list()
  
  # Loop over each combination
  for (other_station in other_stations) {
    for (flow_station in flow_stations) {
      # Subset salinity data for the current station
      other_sub <- associated_data %>%
        dplyr::filter(.data[[station_col]] == other_station) %>%
        dplyr::select(all_of(time_col), !!other_col := all_of(other_col))
      
      # Subset flow data for the current station
      flow_sub <- flow_data %>%
        dplyr::filter(.data[[station_col]] == flow_station) %>%
        dplyr::select(all_of(time_col), !!flow_col := all_of(flow_col))
      
      # Merge on time (inner join to get matching time points)
      combined <- inner_join(other_sub, flow_sub, by = time_col) %>% tidyr::drop_na()
      
      # Get model name
      model_name <- paste(
        stringr::str_replace_all(other_station, "_", ""),
        stringr::str_replace_all(flow_station, "_", ""),
        sep = "_"
      )
      
      # Store data_lookup table
      if (nrow(combined) > 0) {
        data_lookup[[model_name]] <- combined
      }
      
      # Check if there are enough data points (at least 4 for NLS)
      if (nrow(combined) >= 4) {
        #
        # Handling zero-flow days 
        if (any(combined[[flow_col]] == 0, na.rm = TRUE)) {
          combined[[flow_col]] <- combined[[flow_col]] + 0.001
        }
        # Build the formula dynamically
        formula_str <- paste0(other_col, " ~ y0 + (a * b) / (b + ", flow_col, ")")
        
        # Attempt to fit the model
        fit <- try(
          nlsLM(
            as.formula(formula_str),
            data = combined,
            start = list(
              # Handling extreme outliers using 1% and 99% quantiles
              y0 = quantile(combined[[other_col]], 0.01, na.rm = TRUE)[[1]], #min(combined[[other_col]], na.rm = TRUE),
              a  = quantile(combined[[other_col]], 0.99, na.rm = TRUE)[[1]] - quantile(combined[[other_col]], 0.01, na.rm = TRUE)[[1]], #max(combined[[other_col]], na.rm = TRUE) - min(combined[[other_col]], na.rm = TRUE),
              b  = median(combined[[flow_col]], na.rm = TRUE)
            )
          ),
          silent = TRUE
        )
        results[[model_name]] <- combined
        # Store the summary if fit succeeded, otherwise store an error message
        if (!inherits(fit, "try-error")) {
          results[[model_name]] <- list(
            model = fit,
            summary = summary(fit)
          )
        } else {
          results[[model_name]] <- paste("Fit failed for data station", other_station, "and flow station", flow_station, ":", attr(fit, "condition")$message)
        }
      } else {
        results[[model_name]] <- paste("Insufficient data for data station", other_station, "and flow station", flow_station, "(only", nrow(combined), "matching time points)")
      }
    }
  }
  # Print the list of all model names (combinations) that were attempted
  print("Models attempted (otherStation_flowStation):")
  print(names(results))
  #assign("Model_data", results_data, envir = .GlobalEnv)
  return(list(models = results,
              data_lookup = data_lookup))
}
# Linear model
fit_flow_turb_models <- function(flow_data,
                                 associated_data,
                                 flow_col = "Mean_Flow",
                                 other_col = "Mean_Turbidity") {
  
  library(quantreg)
  
  station_col <- "Station"
  time_col <- "Date"
  
  # Get unique station IDs
  other_stations <- unique(associated_data[[station_col]])
  flow_stations  <- unique(flow_data[[station_col]])
  
  # Initialize lists
  results <- list()
  data_lookup <- list()
  
  # Loop over each station combination
  for (other_station in other_stations) {
    for (flow_station in flow_stations) {
      
      # Subset associated data
      other_sub <- associated_data %>%
        dplyr::filter(.data[[station_col]] == other_station) %>%
        dplyr::select(all_of(time_col), !!other_col := all_of(other_col))
      
      # Subset flow data
      flow_sub <- flow_data %>%
        dplyr::filter(.data[[station_col]] == flow_station) %>%
        dplyr::select(all_of(time_col), !!flow_col := all_of(flow_col))
      
      # Merge by date
      combined <- suppressWarnings(dplyr::inner_join(other_sub, flow_sub, by = time_col) %>%
                                     tidyr::drop_na() %>%
                                     mutate(logFlow = log10(.data[[flow_col]] + 1),
                                            logOther = log10(.data[[other_col]] + 1)))
      
      # Model name
      model_name <- paste(
        stringr::str_replace_all(other_station, "_", ""),
        stringr::str_replace_all(flow_station, "_", ""),
        sep = "_"
      )
      
      # Store merged data
      if (nrow(combined) > 0) {
        data_lookup[[model_name]] <- combined
      }
      
      # Need at least 2 observations to fit a linear model
      if (nrow(combined) >= 2) {
        
        # Fit model
        fit <- try(
          rq(logOther ~ logFlow + I(logFlow^2), tau = 0.95, data = combined),#lm(logOther ~ logFlow, data = combined),#lm(logOther ~ poly(logFlow, 2, raw = TRUE), data = combined),
          silent = TRUE
        )
        
        if (!inherits(fit, "try-error")) {
          results[[model_name]] <- list(
            model = fit,
            summary = summary(fit)
          )
        } else {
          results[[model_name]] <- paste(
            "Fit failed for data station",
            other_station,
            "and flow station",
            flow_station,
            ":",
            attr(fit, "condition")$message
          )
        }
        
      } else {
        
        results[[model_name]] <- paste(
          "Insufficient data for data station",
          other_station,
          "and flow station",
          "(only",
          nrow(combined),
          "matching time points)"
        )
      }
    }
  }
  
  print("Models attempted (otherStation_flowStation):")
  print(names(results))
  
  return(list(
    models = results,
    data_lookup = data_lookup
  ))
}
# Update models:
filter_models <- function(results, models, mode = c("keep", "remove")) {
  #
  stopifnot(
    is.list(results),
    all(c("models", "data_lookup") %in% names(results))
  )
  #
  mode <- match.arg(mode)
  # Get model names
  model_names <- names(results$models)
  # Keep or remove models 
  if (mode == "keep") {
    valid_models <- intersect(models, model_names)
    
    if (length(valid_models) == 0) {
      stop("None of the specified models were found in results$models.")
    }
    
    if (length(valid_models) < length(models)) {
      warning("Some requested models were not found and were ignored.")
    }
    
    keep_names <- valid_models
    
  } else {  # mode == "remove"
    
    invalid_models <- setdiff(models, model_names)
    if (length(invalid_models) > 0) {
      warning("Some models to remove were not found and were ignored.")
    }
    
    keep_names <- setdiff(model_names, models)
  }
  # Output filtered data
  list(
    models      = results$models[keep_names],
    data_lookup = results$data_lookup[names(results$data_lookup) %in% keep_names]
  )
}
#
ggplot_hyperbolic_fit <- function(resultsdf, 
                                  results, 
                                  model_name,
                                  flow_col = "Flow",
                                  value_col = "Salinity",
                                  Salinity_min = NULL, Salinity_max = NULL,
                                  Flow_min = NULL, Flow_max = NULL) {
  #
  #
  make_plot <- function(model_name) {
    #
    fit <- results[[model_name]]$summary
    #
    if (!(model_name %in% names(resultsdf))) {
      stop("Model name not found in results.")
    }
    # Skip models that failed to fit
    if (!inherits(fit, "summary.nls")) {
      message("Skipping ", model_name, " (fit unsuccessful).")
      return(NULL)
    }
    #
    df <- resultsdf[[model_name]]
    
    if (!all(c(flow_col, value_col) %in% names(df)))
      return(NULL)
    
    p <- coef(fit)
    y0 <- p[1]
    a  <- p[2]
    b  <- p[3]
    
    xseq <- seq(min(df[[flow_col]]),
                max(df[[flow_col]]),
                length.out = 300)
    
    pred_df <- data.frame(
      flow = xseq,
      fitted = y0 + (a * b)/(b + xseq)
    ) %>%
      rename(!!flow_col := flow)
    
    ggplot(df,
           aes(x = .data[[flow_col]],
               y = .data[[value_col]])) +
      {if(!is.null(Salinity_min) && !is.null(Salinity_max))
        annotate("rect",
                 xmin=-Inf,xmax=Inf,
                 ymin=Salinity_min,ymax=Salinity_max,
                 alpha=.6,fill="#B8FFB8")} +
      {if(!is.null(Flow_min) && !is.null(Flow_max))
        annotate("rect",
                 xmin=Flow_min,xmax=Flow_max,
                 ymin=-Inf,ymax=Inf,
                 alpha=.6,fill="#97FFFF")} +
      geom_point(color="gray30", size=2) +
      geom_line(data=pred_df,
                aes(x=.data[[flow_col]], y=fitted),
                color="blue",
                linewidth=1.2) +
      scale_y_continuous(expand=c(.005,.1)) +
      scale_x_continuous(expand=c(.005,.1)) +
      labs(
        title=model_name,
        subtitle=paste0(
          "y = ", round(y0,2),
          " + (", round(a,2),
          " × ", round(b,2),
          ")/(", round(b,2), " + x)"
        ),
        x=flow_col,
        y=value_col
      ) +
      theme_classic()
  }
  #
  ## HANDLE "all" FIRST
  ## =========================
  ## Return a grid of all models
  if (tolower(model_name) == "all") {
    
    plots <- lapply(names(resultsdf), make_plot)
    
    ## remove failed models
    plots <- plots[!sapply(plots, is.null)]
    
    n <- length(plots)
    
    if (n == 0)
      stop("No successful models to plot.")
    
    ncol <- ceiling(sqrt(n))
    nrow <- ceiling(n / ncol)
    
    return(
      patchwork::wrap_plots(
        plots,
        ncol = ncol,
        nrow = nrow
      )
    )
  }
  
  ## SINGLE MODEL PATH
  ## =========================
  if (!(model_name %in% names(resultsdf))) {
    stop("Model name not found in results.")
  }
  
  make_plot(model_name)
}
#
#
ggplot_quad_fit <- function(resultsdf, 
                            results, 
                            model_name,
                            flow_col = "Flow",
                            value_col = "Turbidity",
                            Value_min = NULL, Value_max = NULL,
                            Flow_min = NULL, Flow_max = NULL) {
  #
  #
  make_plot <- function(model_name) {
    #
    fit <- results[[model_name]]$summary
    #
    if (!(model_name %in% names(resultsdf))) {
      stop("Model name not found in results.")
    }
    # Skip models that failed to fit
    if (!inherits(fit, "summary.rq")) {
      message("Skipping ", model_name, " (fit unsuccessful).")
      return(NULL)
    }
    #
    df <- resultsdf[[model_name]]
    df <- df %>%
      mutate(logFlow = log10(.data[[flow_col]] + 1),
             logOther = log10(.data[[value_col]] + 1))
    
    if (!all(c("logFlow", "logOther") %in% names(df)))#if (!all(c(flow_col, value_col) %in% names(df)))
      return(NULL)
    
    # Extract coefficients
    p <- coef(fit)
    y0 <- p[1]
    a  <- p[2]
    b  <- p[3]
    
    # Range of original data
    xseq <- seq(min(df[[flow_col]], na.rm = T),
                max(df[[flow_col]], na.rm = T),
                length.out = 1000)
    log_x <- log10(xseq + 1)
    
    # Predict on log+1 scale
    pred_df <- data.frame(
      Flow = xseq,
      logFlow = log_x,
      fittedLog = y0 + a * log_x + b * log_x^2 #fitted = y0 + (a * b)/(b + xseq)
    ) %>%
      mutate(Other = (10^fittedLog) - 1)
    
    ggplot(df,
           aes(x = .data[[flow_col]],
               y = .data[[value_col]])) +
      {if(!is.null(Value_min) && !is.null(Value_max))
        annotate("rect",
                 xmin=-Inf,xmax=Inf,
                 ymin=Value_min,ymax=Value_max,
                 alpha=.6,fill="#B8FFB8")} +
      {if(!is.null(Flow_min) && !is.null(Flow_max))
        annotate("rect",
                 xmin=Flow_min,xmax=Flow_max,
                 ymin=-Inf,ymax=Inf,
                 alpha=.6,fill="#97FFFF")} +
      geom_point(color="gray30", size=2) +
      geom_line(data=pred_df,
                aes(x=Flow, y=Other),#.data[[flow_col]], y=fitted),
                color="blue",
                linewidth=1.2) +
      scale_y_continuous(expand=expansion(mult=c(0,0.05))) +
      scale_x_continuous(expand=expansion(mult=c(0,0.05))) +
      labs(
        title=model_name,
        subtitle=paste0("y = 10^[", round(y0, 2)," + (", round(a, 2), "*log(x))"," + (", round(b, 2), "*log(x)^2)] - 1"), #Normal scale
        #paste0("log(y) = ", round(y0,2)," + (", round(a,2),"*log(x)) + (", round(b,2), "*log(x)^2)"), #Log scale
        x=flow_col,
        y=value_col
      ) +
      theme_classic()
  }
  #
  ## HANDLE "all" FIRST
  ## =========================
  ## Return a grid of all models
  if (tolower(model_name) == "all") {
    
    plots <- lapply(names(resultsdf), make_plot)
    
    ## remove failed models
    plots <- plots[!sapply(plots, is.null)]
    
    n <- length(plots)
    
    if (n == 0)
      stop("No successful models to plot.")
    
    ncol <- ceiling(sqrt(n))
    nrow <- ceiling(n / ncol)
    
    return(
      patchwork::wrap_plots(
        plots,
        ncol = ncol,
        nrow = nrow
      )
    )
  }
  
  ## SINGLE MODEL PATH
  ## =========================
  if (!(model_name %in% names(resultsdf))) {
    stop("Model name not found in results.")
  }
  
  make_plot(model_name)
}
#
#
# Calculate flow at specified salinity (from HSM curves)
flow_at_salinity_hyp2 <- function(results, target_sal, data_lookup) {
  # results: output from fit_salinity_flow_models (list of summaries or error messages)
  # target_sal: target salinity value
  # data_lookup: named list of data frames used in each model
  #              must include columns: salinity, flow
  # Initialize a data frame to store results
  flow_results <- data.frame(
    salinity_station = character(),
    flow_station = character(),
    flow_min         = numeric(),
    flow_max         = numeric(),
    flow_at_target = numeric(),
    status = character(),
    stringsAsFactors = FALSE
  )
  # Loop through each result
  for (model_name in names(results)) {
    result <- results[[model_name]]
    
    # Split the model name to get salinity and flow stations (assuming format: sal_station_flow_station)
    parts <- str_split(model_name, "_", n = 2)[[1]]
    sal_station_clean <- parts[1]
    flow_station_clean <- parts[2]
    
    flow_min <- NA
    flow_max <- NA
    flow_val <- NA
    status   <- "Failed fit"
    #
    # Successful fit ----
    if (inherits(result$summary, "summary.nls")) {
      # Successful fit: extract coefficients and compute flow
      p <- coef(result$model)
      y0 <- p[1]
      a  <- p[2]
      b  <- p[3]
      
      if (target_sal <= y0) {
        status <- "Target salinity < y0"
      } else {
        flow_val <- (a * b) / (target_sal - y0) - b
        status <- "Success"
      }
    }
    #
    # All flow in ideal salinity range ----
    if (is.na(flow_val) && model_name %in% names(data_lookup)) {
      dat <- data_lookup[[model_name]]
      
      if (target_sal <= min(dat$Mean_Salinity, na.rm = TRUE) ||
          target_sal >= max(dat$Mean_Salinity, na.rm = TRUE)) {
        
        flow_min <- min(dat$Mean_Flow, na.rm = TRUE)
        flow_max <- max(dat$Mean_Flow, na.rm = TRUE)
        status   <- "All flows within target range; returning flow bounds"
        
        if(target_sal <= min(dat$Mean_Salinity, na.rm = TRUE)){
          flow_val <- flow_max
        } else if(target_sal >= max(dat$Mean_Salinity, na.rm = TRUE)){
          flow_val <- flow_min
        }
      }
    }
    # Append to results data frame ----
    flow_results <- rbind(
      flow_results, 
      data.frame(
        salinity_station = sal_station_clean,
        flow_station = flow_station_clean,
        flow_min = flow_min,
        flow_max = flow_max,
        flow_at_target = flow_val,
        status = status,
        stringsAsFactors = FALSE
      ))
  }
  return(flow_results)
}
#
extract_model_coefficients <- function(models, sep = "_") {
  
  coef_df <- purrr::imap_dfr(models, function(model_info, model_name) {
    
    # Extract actual model ----
    if (is.list(model_info) && "model" %in% names(model_info)) {
      model <- model_info$model
    } else {
      model <- model_info
    }
    #
    # Split model name -----
    stations <- strsplit(model_name, sep, fixed = TRUE)[[1]]
    
    other_station <- stations[1]
    flow_station <- stations[2]
    #
    # Determine model type -----
    model_type <- dplyr::case_when(
      inherits(model, "rq") ~ "quantile",
      inherits(model, "lm") ~ "linear",
      inherits(model, "nls") ~ "nls",
      TRUE ~ class(model)[1]
    )
    #
    # Extract coefficents ------
    coefs <- coef(model)
    coef_df <- tibble::as_tibble(as.list(coefs))
    #
    # Calculate R2 / pseudo-R2 ----
    if (inherits(model, "rq")) {
      tau <- model$tau
      dat <- model$model
      y <- model.response(dat)
      yhat <- predict(model)
      rho <- function(u, tau) {
        u * (tau - (u < 0))
      }
      
      loss_model <- sum(
        rho(y - yhat, tau))
      
      yhat_null <- rep(
        quantile(
          y,
          probs = tau,
          na.rm = TRUE),
        length(y))
      
      loss_null <- sum(
        rho(y - yhat_null, tau))
      
      fit_stat <- 1 - loss_model / loss_null
      fit_stat_type <- "pseudo-R2"
      
    } else if (inherits(model, "lm")) {
      # Ordinary linear regression R2
      tau <- NA_real_
      fit_stat <- summary(model)$r.squared
      fit_stat_type <- "R2"
      
    } else if (inherits(model, "nls")) {
      # Nonlinear least-squares R2-like statistic
      tau <- NA_real_
      y <- model$m$resid() + model$m$fitted()
      yhat <- model$m$fitted()
      fit_stat <- 1 - sum((y - yhat)^2) /
        sum((y - mean(y, na.rm = TRUE))^2)
      
      fit_stat_type <- "R2-like"
      
    } else {
      tau <- NA_real_
      fit_stat <- NA_real_
      fit_stat_type <- NA_character_
      
    }
    # Convert coefficient vector to one-row data frame
    #coefs <- as.data.frame(model$coefficients) %>% rownames_to_column()
    coef_df <- tibble::tibble(
      model_name = model_name,
      other_station = other_station,
      flow_station = flow_station,
      model_type = model_type,
      tau = tau,
      fit_stat = fit_stat,
      fit_stat_type = fit_stat_type
    ) %>%
      dplyr::bind_cols(coef_df)
    #
  })
  
  coef_df %>% dplyr::select(where(~ !all(is.na(.))))
}
#
#
#
#
#### Curves total F vs salinity ----
#
### Flow vs salinity
#
## Daily flow vs daily salinity
flow_t <- Flow_df %>% 
  dplyr::select(Analysis_Date, Estuary, Date, S155_Flow, S41_Flow, S44_Flow, North_Flow, South_Flow) %>%
  pivot_longer(cols = c(S155_Flow, S41_Flow, S44_Flow, North_Flow, South_Flow), names_to = c("Station", ".value"), names_pattern = "(.*)_(.*)")
sal_t <- Sali_raw %>%
  rename_with(~ sub("(_Sali).*", "\\1", .x)) %>% 
  pivot_longer(cols = c(LWL20_Sali, LWL19_Sali), names_to = c("Station", ".value"), names_pattern = "(.*)_(.*)")
models_fs_d <- fit_flow_models(flow_data = flow_t, 
                               associated_data = sal_t,
                               flow_col = "Flow",
                               other_col = "Sali")
#Limit to desired models
models_fs_d <- filter_models(models_fs_d, c("LWL20_S41", "LWL20_South", "LWL19_S44", "LWL19_North"), 
                             mode = "remove")
#Plot models
(p <- ggplot_hyperbolic_fit(resultsdf = models_fs_d$data_lookup,
                            results = models_fs_d$models,
                            model_name = "all",
                            flow_col = "Flow",
                            value_col = "Sali"))
#
if(runANDsavePlots == "Y"){
  # Save combined plot:
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_salinity_daily_curves_",Sys.Date(),".png"),
    plot = p, width = 9, height = 5, units = "in", dpi = 300)
  #
  # Save indivudal plots:
  for (m_name in names(models_fs_d$models)) {
    
    p0 <- ggplot_hyperbolic_fit(resultsdf = models_fs_d$data_lookup,
                                results = models_fs_d$models,
                                model_name = m_name,
                                flow_col = "Flow",
                                value_col = "Sali")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow (cfs)",
           y = "Salinity")
    
    ggsave(
      filename = paste0("../PBC/Output/Flow/Individual/Flow_salinity_daily_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#Optimal flow ranges & model formulas
fs_daily_range <- rbind(
  flow_at_salinity_hyp2(models_fs_d$models, 10, models_fs_d$data_lookup) %>% mutate(Sal = "min", Flow = "max"), 
  flow_at_salinity_hyp2(models_fs_d$models, 20, models_fs_d$data_lookup) %>% mutate(Sal = "max", Flow = "min")) %>%
  left_join(
    extract_model_coefficients(models_fs_d$models) %>% 
      rename("salinity_station" = other_station))
#
fs_daily_range %>% 
  dplyr::select(salinity_station, flow_station, Sal, Flow, flow_at_target) %>% distinct()
fs_daily_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name)
#
#
##
##
#
#
## 7day and 14day flow vs daily salinity
flow_t7 <- Flow_df %>% 
  dplyr::select(Analysis_Date, Estuary, Date, Sum7, Sum14, Sum7_155, Sum14_155, Sum7_North, Sum14_North, Sum7_South, Sum14_South) %>%
  pivot_longer(cols = c(Sum7, Sum14, Sum7_155, Sum14_155, Sum7_North, Sum14_North, Sum7_South, Sum14_South), names_to = "Station", values_to = "Flow")
models_fs_d7 <- fit_flow_models(flow_data = flow_t7, 
                                associated_data = sal_t,
                                flow_col = "Flow",
                                other_col = "Sali")
#Limit to desired models
models_fs_d7 <- filter_models(models_fs_d7, c("LWL20_Sum7South", "LWL20_Sum14South", 
                                              "LWL19_Sum7North", "LWL19_Sum14North"), mode = "remove")
#
#Plot models
(p2 <- ggplot_hyperbolic_fit(resultsdf = models_fs_d7$data_lookup,
                             results = models_fs_d7$models,
                             model_name = "all",
                             flow_col = "Flow",
                             value_col = "Sali"))
#
if(runANDsavePlots == "Y"){
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_salinity_7d_14d_curves_",Sys.Date(),".png"),
    plot = p2, width = 9, height = 5, units = "in", dpi = 300)
  #
  for (m_name in names(models_fs_d7$models)) {
    p0 <- ggplot_hyperbolic_fit(resultsdf = models_fs_d7$data_lookup,
                                results = models_fs_d7$models,
                                model_name = m_name,
                                flow_col = "Flow",
                                value_col = "Sali")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow (cfs)",
           y = "Salinity")
    ggsave(
      filename = paste0("../PBC/Output/Flow/Individual/Flow_salinity_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#Optimal flow ranges & model formulas
fs_714_range <- rbind(
  flow_at_salinity_hyp2(models_fs_d7$models, 10, models_fs_d7$data_lookup) %>% mutate(Sal = "min", Flow = "max"), 
  flow_at_salinity_hyp2(models_fs_d7$models, 20, models_fs_d7$data_lookup) %>% mutate(Sal = "max", Flow = "min")) %>%
  left_join(
    extract_model_coefficients(models_fs_d7$models) %>% 
      rename("salinity_station" = other_station))
#
fs_714_range %>% 
  dplyr::select(salinity_station, flow_station, Sal, Flow, flow_at_target) %>% distinct()
fs_714_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name)
#
fs_714_range_best <- fs_714_range %>%
  filter(str_detect(model_name, "North|South"))
fs_714_range_best %>% 
  dplyr::select(model_name, fit_stat, Flow, flow_at_target) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name)
#
##
##
#
#
## Monthly mean sum flow vs monthly salinity
flow_tm <- Flow_df %>% 
  dplyr::select(Analysis_Date, Estuary, S155_Flow, S41_Flow, S44_Flow, North_Flow, South_Flow) %>%
  pivot_longer(cols = c(S155_Flow, S41_Flow, S44_Flow, North_Flow, South_Flow), names_to = c("Station", ".value"), names_pattern = "(.*)_(.*)") %>%
  group_by(Analysis_Date, Station) %>%
  summarise(Flow = sum(Flow, na.rm = T)) %>%
  rename(Date = Analysis_Date)
sal_tm <- MeanSalinity %>%
  pivot_longer(cols = c(-AnalysisDate, -Estuary), names_to = c("Station"), values_to = "Sali") %>%
  rename(Date = AnalysisDate) 
models_fs_m <- fit_flow_models(flow_data = flow_tm, 
                               associated_data = sal_tm,
                               flow_col = "Flow",
                               other_col = "Sali")
#Limit to desired models
models_fs_m <- filter_models(models_fs_m, c("LWL19_S155", "LWL19_North", "LWL19_S41",
                                            "LWL20_S155", "LWL20_South", "LWL20_S44", 
                                            "LW-R4_S44", "LW-R4_S155", "LW-R4_North",  
                                            "LW-L3_S155", "LW-L3_S41", "LW-L3_South",
                                            "LW-L1_S155", "LW-L2_S155", "LW-R2_S155", "LW-R3_S155",
                                            "LW-L1_North", "LW-L2_North", "LW-R2_South", "LW-R3_South", 
                                            "SC_S155", "NC_S155", "NC_S44", "SC_S41", "NC_North", "SC_South"), 
                             mode = "keep")
#Plot models
(p3 <- ggplot_hyperbolic_fit(resultsdf = models_fs_m$data_lookup,
                             results = models_fs_m$models,
                             model_name = "all",
                             flow_col = "Flow",
                             value_col = "Sali"))
#
if(runANDsavePlots == "Y"){
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_salinity_monthly_curves_",Sys.Date(),".png"),
    plot = p3, width = 9, height = 5, units = "in", dpi = 300)
  #
  for (m_name in names(models_fs_m$models)) {
    p0 <- ggplot_hyperbolic_fit(resultsdf = models_fs_m$data_lookup,
                                results = models_fs_m$models,
                                model_name = m_name,
                                flow_col = "Flow",
                                value_col = "Sali")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow (cfs)",
           y = "Salinity")
    ggsave(
      filename = paste0("../PBC/Output/Flow/Individual/Flow_salinity_monthly_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#Optimal flow ranges & model formulas
fs_m_range <- rbind(
  flow_at_salinity_hyp2(models_fs_m$models, 10, models_fs_m$data_lookup) %>% mutate(Sal = "min", Flow = "max"), 
  flow_at_salinity_hyp2(models_fs_m$models, 20, models_fs_m$data_lookup) %>% mutate(Sal = "max", Flow = "min")) %>%
  left_join(
    extract_model_coefficients(models_fs_m$models) %>% 
      rename("salinity_station" = other_station))
#
fs_m_range %>% 
  dplyr::select(salinity_station, flow_station, Sal, Flow, flow_at_target) %>% distinct()
fs_m_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name)
#
fs_m_range_best <- fs_m_range %>%
  filter(str_detect(model_name, "North|South")) %>%
  filter(str_detect(model_name, "19|20|NC|SC")) 
fs_m_range_best %>% 
  dplyr::select(model_name, fit_stat, Flow, flow_at_target) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name)
#
#
#
#
#
#### Curves total F vs turbidity ----
#
### Flow vs turbidity
#
## Daily flow vs daily mean turbidity
head(flow_t)
#flow_t <- Flow_df %>% dplyr::select(Analysis_Date, Estuary, Date, S155_Flow, S41_Flow, S44_Flow) %>% pivot_longer(cols = c(S155_Flow, S41_Flow, S44_Flow), names_to = c("Station", ".value"), names_pattern = "(.*)_(.*)")
turb_t <- Turb_raw %>% 
  dplyr::select(-LWAvgMean) %>%
  rename_with(~ sub("(_Turb).*", "\\1", .x)) %>% 
  pivot_longer(cols = c(LWL20_Turb, LWL19_Turb), names_to = c("Station", ".value"), names_pattern = "(.*)_(.*)") %>%
  drop_na(Turb)
#
left_join(flow_t %>% filter(Station == "S155") %>% group_by(Date) %>% summarise(Flow = sum(Flow, na.rm = T)), 
          turb_t %>% filter(Station == "LWL19")%>% group_by(Date) %>% summarise(Turb = mean(Turb, na.rm = T))) %>%
  ggplot(aes(Flow, Turb))+ geom_point()
#
models_ft_d <- fit_flow_turb_models(flow_data = flow_t, 
                                    associated_data = turb_t,
                                    flow_col = "Flow",
                                    other_col = "Turb")
#Limit to desired models
models_ft_d <- filter_models(models_ft_d, c("LWL20_S41", "LWL19_S44", "LWL20_South", "LWL19_North"), mode = "remove")
names(models_ft_d$models)
#Plot models
(p4 <- ggplot_quad_fit(resultsdf = models_ft_d$data_lookup,
                       results = models_ft_d$models,
                       model_name = "all",
                       flow_col = "Flow",
                       value_col = "Turb"))
#
ft_daily_model <- extract_model_coefficients(models_ft_d$models)
ft_daily_model %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name)
#
if(runANDsavePlots == "Y"){
  # Save combined plot:
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_turbidity_daily_curves_",Sys.Date(),".png"),
    plot = p4, width = 9, height = 5, units = "in", dpi = 300)
  #
  # Save indivudal plots:
  for (m_name in names(models_ft_d$models)) {
    
    p0 <- ggplot_quad_fit(resultsdf = models_ft_d$data_lookup,
                          results = models_ft_d$models,
                          model_name = m_name,
                          flow_col = "Flow",
                          value_col = "Turb")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow (cfs)",
           y = "Turbidity (NTU)")
    
    ggsave(
      filename = paste0("../PBC/Output/Flow/Individual/Flow_turbidity_daily_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#
#
##
###
##
#
#
## Daily flow lag1 and lag2 vs daily turbidity
flow_tlag <- flow_t %>% 
  group_by(Station) %>%
  mutate(Flow1 = lag(Flow, n = 1),
         Flow2 = lag(Flow, n = 2))
head(turb_t)
#turb_t <- Turb_raw %>% dplyr::select(-LWMean) %>% pivot_longer(cols = c(LWL20_Turb, LWL19_Turb), names_to = c("Station", ".value"), names_pattern = "(.*)_(.*)")
#
#
models_ft_dlag <- fit_flow_turb_models(flow_data = flow_tlag %>% drop_na(), 
                                       associated_data = turb_t,
                                       flow_col = "Flow1",
                                       other_col = "Turb")
#Limit to desired models
models_ft_dlag <- filter_models(models_ft_dlag, c("LWL20_S41", "LWL19_S44", "LWL20_South", "LWL19_North"), 
                                mode = "remove")
names(models_ft_dlag$models)
#Plot models
(p5 <- ggplot_quad_fit(resultsdf = models_ft_dlag$data_lookup,
                       results = models_ft_dlag$models,
                       model_name = "all",
                       flow_col = "Flow1",
                       value_col = "Turb"))
#
ft_dayLag1_model <- extract_model_coefficients(models_ft_dlag$models)
ft_dayLag1_model %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name)
#
if(runANDsavePlots == "Y"){
  # Save combined plot:
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_turbidity_dayLag1_curves_",Sys.Date(),".png"),
    plot = p5, width = 9, height = 5, units = "in", dpi = 300)
  #
  # Save indivudal plots:
  for (m_name in names(models_ft_dlag$models)) {
    
    p0 <- ggplot_quad_fit(resultsdf = models_ft_dlag$data_lookup,
                          results = models_ft_dlag$models,
                          model_name = m_name,
                          flow_col = "Flow1",
                          value_col = "Turb")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow lag 1 day(cfs)",
           y = "Turbidity (NTU)")
    
    ggsave(
      filename = paste0("../PBC/Output/Flow/Flow_turbidity_dayLag1_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#
models_ft_d2lag <- fit_flow_turb_models(flow_data = flow_tlag %>% drop_na(), 
                                        associated_data = turb_t,
                                        flow_col = "Flow2",
                                        other_col = "Turb")
#Limit to desired models
models_ft_d2lag <- filter_models(models_ft_d2lag, c("LWL20_S41", "LWL19_S44", "LWL20_South", "LWL19_North"), mode = "remove")
names(models_ft_d2lag$models)
#Plot models
(p6 <- ggplot_quad_fit(resultsdf = models_ft_d2lag$data_lookup,
                       results = models_ft_d2lag$models,
                       model_name = "all",
                       flow_col = "Flow2",
                       value_col = "Turb"))
#
ft_dayLag2_model <- extract_model_coefficients(models_ft_d2lag$models)
ft_dayLag2_model %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name)
#
if(runANDsavePlots == "Y"){
  # Save combined plot:
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_turbidity_dayLag2_curves_",Sys.Date(),".png"),
    plot = p6, width = 9, height = 5, units = "in", dpi = 300)
  #
  # Save indivudal plots:
  for (m_name in names(models_ft_d2lag$models)) {
    
    p0 <- ggplot_quad_fit(resultsdf = models_ft_d2lag$data_lookup,
                          results = models_ft_d2lag$models,
                          model_name = m_name,
                          flow_col = "Flow2",
                          value_col = "Turb")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow lag 2 day(cfs)",
           y = "Turbidity (NTU)")
    
    ggsave(
      filename = paste0("../PBC/Output/Flow/Flow_turbidity_dayLag2_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#
#
##
##
#
#
## 7day and 14day flow vs daily mean turbidity 
head(flow_t7)
flow_t4 <- Flow_raw %>% 
  # Sum of daily means
  mutate(Sum7_41 = slide_index_dbl(.x = S41_Flow, .i = Date, .f = sum, 
                                .before = days(6)), # Current day + 6 days prior = 7 days total
         Sum14_41 = slide_index_dbl(.x = S41_Flow, .i = Date, .f = sum, 
                                 .before = days(13)), # Current day + 13 days prior = 14 days total
         Sum21_41 = slide_index_dbl(.x = S41_Flow, .i = Date, .f = sum, 
                                 .before = days(20)),
         Sum28_41 = slide_index_dbl(.x = S41_Flow, .i = Date, .f = sum, 
                                 .before = days(27)),
         Sum7_44 = slide_index_dbl(.x = S44_Flow, .i = Date, .f = sum, 
                                    .before = days(6)), # Current day + 6 days prior = 7 days total
         Sum14_44 = slide_index_dbl(.x = S44_Flow, .i = Date, .f = sum, 
                                     .before = days(13)), # Current day + 13 days prior = 14 days total
         Sum21_44 = slide_index_dbl(.x = S44_Flow, .i = Date, .f = sum, 
                                     .before = days(20)),
         Sum28_44 = slide_index_dbl(.x = S44_Flow, .i = Date, .f = sum, 
                                     .before = days(27))) %>% 
  dplyr::select(Analysis_Date, Estuary, Date, Sum7_41, Sum14_41, Sum21_41, Sum28_41, 
                Sum7_44, Sum14_44, Sum21_44, Sum28_44)%>%
  pivot_longer(cols = c(Sum7_41, Sum14_41, Sum21_41, Sum28_41, 
                        Sum7_44, Sum14_44, Sum21_44, Sum28_44), 
               names_to = "Station", values_to = "Flow")

#flow_t7 <- Flow_df %>% dplyr::select(Analysis_Date, Estuary, Date, Sum7, Sum14, Sum7_155, Sum14_155) %>% pivot_longer(cols = c(Sum7, Sum14, Sum7_155, Sum14_155), names_to = "Station", values_to = "Flow")
models_ft_d7 <- fit_flow_turb_models(flow_data = flow_t4, 
                                     associated_data = turb_t,
                                     flow_col = "Flow",
                                     other_col = "Turb")
#
#Limit to desired models
models_ft_d7 <- filter_models(models_ft_d7, c("LWL19_Sum744", "LWL19_Sum1444", "LWL19_Sum2144", "LWL19_Sum2844", 
                                              "LWL20_Sum741", "LWL20_Sum1441", "LWL20_Sum2141", "LWL20_Sum2841"), 
                              mode = "remove")
names(models_ft_d7$models)
#
#Plot models 
(p7 <- ggplot_quad_fit(resultsdf = models_ft_d7$data_lookup,
                       results = models_ft_d7$models,
                       model_name = "all",
                       flow_col = "Flow",
                       value_col = "Turb"))
#
if(runANDsavePlots == "Y"){
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_turbidity_7d_14d_curves_",Sys.Date(),".png"),
    plot = p7, width = 9, height = 5, units = "in", dpi = 300)
  #
  for (m_name in names(models_ft_d7$models)) {
    p0 <- ggplot_hyperbolic_fit(resultsdf = models_ft_d7$data_lookup,
                                results = models_ft_d7$models,
                                model_name = m_name,
                                flow_col = "Flow",
                                value_col = "Turb")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow (cfs)",
           y = "Turbidity (NTU)")
    ggsave(
      filename = paste0("../PBC/Output/Flow/Individual/Flow_turbidity_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#Optimal flow ranges & model formulas
ft_714_range <- extract_model_coefficients(models_ft_d7$models)
ft_714_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name)
#
#
#
##
##
#
#
#
#### Curves total F vs sedimentation ----
#
### Total flow vs sedimentation rate
head(Flow_df)
head(Sediment_sec)
head(Sediment_sta)
#
flow_d <- Flow_df %>% 
  dplyr::select(Analysis_Date, Estuary, Date, Sum7:Sum28, Sum7_155:Sum28_South) %>%
  pivot_longer(cols = c(Sum7:Sum28_South), names_to = "Station", values_to = "Flow")
#
sed_st <- Sediment_sta %>%
  ungroup() %>%
  dplyr::select(AnalysisDate, StationName, RateMean) %>%
  rename(Date = AnalysisDate, Station = StationName) 
sed_ns <- Sediment_sec %>%
  ungroup() %>%
  dplyr::select(AnalysisDate, Section, RateMean) %>%
  rename(Date = AnalysisDate, Station = Section) 
#
# 
#  By Stations:
## 7, 14, 21, 28 day flow vs monthly sedimentation
models_fds_d7 <- fit_flow_turb_models(flow_data = flow_d, 
                                      associated_data = sed_st,
                                      flow_col = "Flow",
                                      other_col = "RateMean")
#
#Limit to desired models
models_fds_d7 <- filter_models(models_fds_d7, c("LW-R4_Sum7South",  "LW-R4_Sum14South", "LW-R4_Sum21South", "LW-R4_Sum28South",
                                                "LW-R3_Sum7North",  "LW-R3_Sum14North", "LW-R3_Sum21North", "LW-R3_Sum28North",
                                                "LW-R2_Sum7North",  "LW-R2_Sum14North", "LW-R2_Sum21North", "LW-R2_Sum28North",
                                                "LW-L3_Sum7North",  "LW-L3_Sum14North", "LW-L3_Sum21North", "LW-L3_Sum28North",
                                                "LW-L2_Sum7South",  "LW-L2_Sum14South", "LW-L2_Sum21South","LW-L2_Sum28South",
                                                "LW-L1_Sum7South",  "LW-L1_Sum14South", "LW-L1_Sum21South", "LW-L1_Sum28South"), 
                               mode = "remove")
#
#Plot models 
(p8 <- ggplot_quad_fit(resultsdf = models_fds_d7$data_lookup,
                       results = models_fds_d7$models,
                       model_name = "all",
                       flow_col = "Flow",
                       value_col = "RateMean"))
#Optimal flow ranges & model formulas
fd_s_range <- extract_model_coefficients(models_fds_d7$models)
fd_s_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name) %>% 
  print(n = 75)
#
if(runANDsavePlots == "Y"){
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_sediment_stations_curves_",Sys.Date(),".png"),
    plot = p8, width = 9, height = 5, units = "in", dpi = 300)
  #
  for (m_name in names(models_fds_d7$models)) {
    p0 <- ggplot_quad_fit(resultsdf = models_fds_d7$data_lookup,
                          results = models_fds_d7$models,
                          model_name = m_name,
                          flow_col = "Flow",
                          value_col = "RateMean")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow (cfs)",
           y = "Sedimentation rate")
    ggsave(
      filename = paste0("../PBC/Output/Flow/Individual/Flow_sedimentation_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#
#
#  By Sections:
## 7, 14, 21, 28 day flow vs monthly sedimentation
models_fdn_d7 <- fit_flow_turb_models(flow_data = flow_d, 
                                      associated_data = sed_ns,
                                      flow_col = "Flow",
                                      other_col = "RateMean")
#Limit to desired models
models_fdn_d7 <- filter_models(models_fdn_d7, c("NC_Sum7South",  "NC_Sum14South", "NC_Sum21South", "NC_Sum28South",
                                                "SC_Sum7North",  "SC_Sum14North", "SC_Sum21North", "SC_Sum28North"), 
                               mode = "remove")
#
#Plot models 
(p9 <- ggplot_quad_fit(resultsdf = models_fdn_d7$data_lookup,
                       results = models_fdn_d7$models,
                       model_name = "all",
                       flow_col = "Flow",
                       value_col = "RateMean"))
#Optimal flow ranges & model formulas
fd_n_range <- extract_model_coefficients(models_fdn_d7$models)
fd_n_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name) %>%
  print(n=25)
#
if(runANDsavePlots == "Y"){
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_sediment_section_curves_",Sys.Date(),".png"),
    plot = p9, width = 9, height = 5, units = "in", dpi = 300)
  #
  for (m_name in names(models_fdn_d7$models)) {
    p0 <- ggplot_quad_fit(resultsdf = models_fdn_d7$data_lookup,
                          results = models_fdn_d7$models,
                          model_name = m_name,
                          flow_col = "Flow",
                          value_col = "RateMean")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow (cfs)",
           y = "Sedimentation rate")
    ggsave(
      filename = paste0("../PBC/Output/Flow/Individual/Flow_sedimentation_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#
##
###
###
##
#
#
### Total flow vs organic weight
head(flow_d)
head(Sediment_sec)
head(Sediment_sta)
#
#
orw_st <- Sediment_sta %>%
  ungroup() %>%
  dplyr::select(AnalysisDate, StationName, OrgWtMean) %>%
  rename(Date = AnalysisDate, Station = StationName) 
orw_ns <- Sediment_sec %>%
  ungroup() %>%
  dplyr::select(AnalysisDate, Section, OrgWtMean) %>%
  rename(Date = AnalysisDate, Station = Section) 
#
# 
#  By Stations:
## 7, 14, 21, 28 day flow vs monthly organic weight
models_fdo_d7 <- fit_flow_turb_models(flow_data = flow_d, 
                                      associated_data = orw_st,
                                      flow_col = "Flow",
                                      other_col = "OrgWtMean")
#
#Limit to desired models
models_fdo_d7 <- filter_models(models_fdo_d7, c("LW-R4_Sum7South",  "LW-R4_Sum14South", "LW-R4_Sum21South", "LW-R4_Sum28South",
                                                "LW-R3_Sum7North",  "LW-R3_Sum14North", "LW-R3_Sum21North", "LW-R3_Sum28North",
                                                "LW-R2_Sum7North",  "LW-R2_Sum14North", "LW-R2_Sum21North", "LW-R2_Sum28North",
                                                "LW-L3_Sum7North",  "LW-L3_Sum14North", "LW-L3_Sum21North", "LW-L3_Sum28North",
                                                "LW-L2_Sum7South",  "LW-L2_Sum14South", "LW-L2_Sum21South","LW-L2_Sum28South",
                                                "LW-L1_Sum7South",  "LW-L1_Sum14South", "LW-L1_Sum21South", "LW-L1_Sum28South"), 
                               mode = "remove")

##Plot models 
(p10 <- ggplot_quad_fit(resultsdf = models_fdo_d7$data_lookup,
                        results = models_fdo_d7$models,
                        model_name = "all",
                        flow_col = "Flow",
                        value_col = "OrgWtMean"))
#Optimal flow ranges & model formulas
fo_s_range <- extract_model_coefficients(models_fdo_d7$models)
fo_s_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name) %>%
  print(n=75)
#
if(runANDsavePlots == "Y"){
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_organicwt_stations_curves_",Sys.Date(),".png"),
    plot = p10, width = 9, height = 5, units = "in", dpi = 300)
  #
  for (m_name in names(models_fdo_d7$models)) {
    p0 <- ggplot_quad_fit(resultsdf = models_fdo_d7$data_lookup,
                          results = models_fdo_d7$models,
                          model_name = m_name,
                          flow_col = "Flow",
                          value_col = "OrgWtMean")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow (cfs)",
           y = "Organic weight (g)")
    ggsave(
      filename = paste0("../PBC/Output/Flow/Individual/Flow_organicwt_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#
#
#  By Sections:
## 7, 14, 21, 28 day flow vs monthly sedimentation
models_fon_d7 <- fit_flow_turb_models(flow_data = flow_d, 
                                      associated_data = orw_ns,
                                      flow_col = "Flow",
                                      other_col = "OrgWtMean")
#
#Limit to desired models
models_fon_d7 <- filter_models(models_fon_d7, c("NC_Sum7South",  "NC_Sum14South", "NC_Sum21South", "NC_Sum28South",
                                                "SC_Sum7North",  "SC_Sum14North", "SC_Sum21North", "SC_Sum28North"), 
                               mode = "remove")

#Plot models 
(p11 <- ggplot_quad_fit(resultsdf = models_fon_d7$data_lookup,
                        results = models_fon_d7$models,
                        model_name = "all",
                        flow_col = "Flow",
                        value_col = "OrgWtMean"))
#Optimal flow ranges & model formulas
fo_n_range <- extract_model_coefficients(models_fon_d7$models)
fo_n_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name) %>%
  print(n= 25)
#
if(runANDsavePlots == "Y"){
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_organicwt_section_curves_",Sys.Date(),".png"),
    plot = p11, width = 9, height = 5, units = "in", dpi = 300)
  #
  for (m_name in names(models_fon_d7$models)) {
    p0 <- ggplot_quad_fit(resultsdf = models_fon_d7$data_lookup,
                          results = models_fon_d7$models,
                          model_name = m_name,
                          flow_col = "Flow",
                          value_col = "OrgWtMean")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow (cfs)",
           y = "Oragnic weight (g)")
    ggsave(
      filename = paste0("../PBC/Output/Flow/Flow_organicwt_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#
#
#
#
#
### Total flow vs percent organic
head(flow_d)
head(Sediment_sec)
head(Sediment_sta)
#
#
orP_st <- Sediment_sta %>%
  ungroup() %>%
  dplyr::select(AnalysisDate, StationName, PctOrganicMean) %>%
  rename(Date = AnalysisDate, Station = StationName) 
orP_ns <- Sediment_sec %>%
  ungroup() %>%
  dplyr::select(AnalysisDate, Section, PctOrganicMean) %>%
  rename(Date = AnalysisDate, Station = Section) 
#
# 
#  By Stations:
## 7, 14, 21, 28 day flow vs monthly organic weight
models_fdp_d7 <- fit_flow_turb_models(flow_data = flow_d, 
                                      associated_data = orP_st,
                                      flow_col = "Flow",
                                      other_col = "PctOrganicMean")
#
#Limit to desired models
models_fdp_d7 <- filter_models(models_fdp_d7, c("LW-R4_Sum7South",  "LW-R4_Sum14South", "LW-R4_Sum21South", "LW-R4_Sum28South",
                                                "LW-R3_Sum7North",  "LW-R3_Sum14North", "LW-R3_Sum21North", "LW-R3_Sum28North",
                                                "LW-R2_Sum7North",  "LW-R2_Sum14North", "LW-R2_Sum21North", "LW-R2_Sum28North",
                                                "LW-L3_Sum7North",  "LW-L3_Sum14North", "LW-L3_Sum21North", "LW-L3_Sum28North",
                                                "LW-L2_Sum7South",  "LW-L2_Sum14South", "LW-L2_Sum21South","LW-L2_Sum28South",
                                                "LW-L1_Sum7South",  "LW-L1_Sum14South", "LW-L1_Sum21South", "LW-L1_Sum28South"), 
                               mode = "remove")

##Plot models 
(p12 <- ggplot_quad_fit(resultsdf = models_fdp_d7$data_lookup,
                        results = models_fdp_d7$models,
                        model_name = "all",
                        flow_col = "Flow",
                        value_col = "PctOrganicMean"))
#Optimal flow ranges & model formulas
foP_s_range <- extract_model_coefficients(models_fdp_d7$models)
foP_s_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name) %>%
  print(n=75)
#
if(runANDsavePlots == "Y"){
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_organicwt_stations_curves_",Sys.Date(),".png"),
    plot = p12, width = 9, height = 5, units = "in", dpi = 300)
  #
  for (m_name in names(models_fdp_d7$models)) {
    p0 <- ggplot_quad_fit(resultsdf = models_fdp_d7$data_lookup,
                          results = models_fdp_d7$models,
                          model_name = m_name,
                          flow_col = "Flow",
                          value_col = "PctOrganicMean")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow (cfs)",
           y = "Percent organic")
    ggsave(
      filename = paste0("../PBC/Output/Flow/Individual/Flow_Pctorganic_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#
#
#  By Sections:
## 7, 14, 21, 28 day flow vs monthly sedimentation
models_fPn_d7 <- fit_flow_turb_models(flow_data = flow_d, 
                                      associated_data = orP_ns,
                                      flow_col = "Flow",
                                      other_col = "PctOrganicMean")
#
#Limit to desired models
models_fPn_d7 <- filter_models(models_fPn_d7, c("NC_Sum7South",  "NC_Sum14South", "NC_Sum21South", "NC_Sum28South",
                                                "SC_Sum7North",  "SC_Sum14North", "SC_Sum21North", "SC_Sum28North"), 
                               mode = "remove")

#Plot models 
(p13 <- ggplot_quad_fit(resultsdf = models_fPn_d7$data_lookup,
                        results = models_fPn_d7$models,
                        model_name = "all",
                        flow_col = "Flow",
                        value_col = "PctOrganicMean"))
#Optimal flow ranges & model formulas
fP_n_range <- extract_model_coefficients(models_fPn_d7$models)
fP_n_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name) %>%
  print(n= 25)
#
if(runANDsavePlots == "Y"){
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_Pctorganic_section_curves_",Sys.Date(),".png"),
    plot = p13, width = 9, height = 5, units = "in", dpi = 300)
  #
  for (m_name in names(models_fPn_d7$models)) {
    p0 <- ggplot_quad_fit(resultsdf = models_fPn_d7$data_lookup,
                          results = models_fPn_d7$models,
                          model_name = m_name,
                          flow_col = "Flow",
                          value_col = "PctOrganicMean")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow (cfs)",
           y = "Percent oragnic weight")
    ggsave(
      filename = paste0("../PBC/Output/Flow/Flow_Pctorganic_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#
#
#
#
#
#### Curves total F vs sedimentation most recent days ----
#
### Total flow vs sedimentation rate
head(Flow_df)
# Want flow at S155 fre days prior to sediment collection date
Collection_dates <- Sediment_sec %>% ungroup() %>%
  distinct(RetDate)
#
Flow_Accum <- Collection_dates %>%
  mutate(
    StartDate_7  = RetDate - 6,
    StartDate_14 = RetDate - 13,
    StartDate_21 = RetDate - 20,
    StartDate_28 = RetDate - 27) %>%
  left_join(Flow_df %>% dplyr::select(Date, S155_Flow),
            by = join_by(StartDate_28 <= Date, RetDate >= Date)) %>%
  group_by(RetDate) %>%
  summarise(
    Flow_7day_Sum = sum(
      S155_Flow[Date >= first(RetDate) - 6],
      na.rm = TRUE),
    Flow_14day_Sum = sum(
      S155_Flow[Date >= first(RetDate) - 13],
      na.rm = TRUE),
    Flow_21day_Sum = sum(
      S155_Flow[Date >= first(RetDate) - 20],
      na.rm = TRUE),
    Flow_28day_Sum = sum(S155_Flow, na.rm = TRUE),
    
    Flow_Days_7  = sum(!is.na(S155_Flow[Date >= first(RetDate) - 6])),
    Flow_Days_14 = sum(!is.na(S155_Flow[Date >= first(RetDate) - 13])),
    Flow_Days_21 = sum(!is.na(S155_Flow[Date >= first(RetDate) - 20])),
    Flow_Days_28 = sum(!is.na(S155_Flow)),
    .groups = "drop"
  )
#
# Add flow summaries back to sediment dataset
SediDF_sta <- Sediment_sta %>%
  dplyr::select(RetDate, StationName, RateMean, PctOrganicMean, OrgWtMean) %>%
  left_join(
    Flow_Accum,
    by = c("RetDate")) %>%
  rename("Date" = RetDate, "Station" = StationName) 
#
sedi_data <- SediDF_sta %>% ungroup() %>%
  dplyr::select(AnalysisDate:OrgWtMean)
sedi_pos_data <- Sediment_sec %>%
  dplyr::select(AnalysisDate, RetDate, Section, RateMean, PctOrganicMean, OrgWtMean) %>%
  rename("Date" = RetDate, "Station" = Section) 
flow_data <- SediDF_sta %>% ungroup() %>%
  dplyr::select(Date, Flow_7day_Sum:Flow_28day_Sum) %>%
  pivot_longer(names_to = "Station", values_to = "Flow", cols = -c(Date))
#
# 
#  By Stations:
## 7, 14, 21, 28 day flow vs monthly sedimentation
models_fds <- fit_flow_turb_models(flow_data = flow_data, 
                                      associated_data = sedi_data,
                                      flow_col = "Flow",
                                      other_col = "RateMean")
#
#
#Plot models 
(p8 <- ggplot_quad_fit(resultsdf = models_fds$data_lookup,
                       results = models_fds$models,
                       model_name = "all",
                       flow_col = "Flow",
                       value_col = "RateMean"))
#Optimal flow ranges & model formulas
fSUM_range <- extract_model_coefficients(models_fds$models)
fSUM_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name) %>% 
  print(n = 75)
#
#
#
#
#  By Sections:
## 7, 14, 21, 28 day flow vs monthly sedimentation
models_fdn <- fit_flow_turb_models(flow_data = flow_data, 
                                      associated_data = sedi_pos_data,
                                      flow_col = "Flow",
                                      other_col = "RateMean")
#
#Plot models 
(p9 <- ggplot_quad_fit(resultsdf = models_fdn$data_lookup,
                       results = models_fdn$models,
                       model_name = "all",
                       flow_col = "Flow",
                       value_col = "RateMean"))
#Optimal flow ranges & model formulas
fSUM_n_range <- extract_model_coefficients(models_fdn$models)
fSUM_n_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name) %>%
  print(n=25)
#
#
##
###
###
##
#
#
### Total flow vs organic weight
# 
#  By Stations:
## 7, 14, 21, 28 day flow vs monthly organic weight
models_fdo <- fit_flow_turb_models(flow_data = flow_data, 
                                      associated_data = sedi_data,
                                      flow_col = "Flow",
                                      other_col = "OrgWtMean")
#
##Plot models 
(p10 <- ggplot_quad_fit(resultsdf = models_fdo$data_lookup,
                        results = models_fdo$models,
                        model_name = "all",
                        flow_col = "Flow",
                        value_col = "OrgWtMean"))
#Optimal flow ranges & model formulas
foSUM_range <- extract_model_coefficients(models_fdo$models)
foSUM_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name) %>%
  print(n=75)
#
#
#
#
#  By Sections:
## 7, 14, 21, 28 day flow vs monthly sedimentation
models_fon <- fit_flow_turb_models(flow_data = flow_data, 
                                      associated_data = sedi_pos_data,
                                      flow_col = "Flow",
                                      other_col = "OrgWtMean")
#
#Plot models 
(p11 <- ggplot_quad_fit(resultsdf = models_fon$data_lookup,
                        results = models_fon$models,
                        model_name = "all",
                        flow_col = "Flow",
                        value_col = "OrgWtMean"))
#Optimal flow ranges & model formulas
foSUM_n_range <- extract_model_coefficients(models_fon$models)
foSUM_n_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name) %>%
  print(n= 25)
#
#
#
#
#
#
#
### Total flow vs percent organic
# 
#  By Stations:
## 7, 14, 21, 28 day flow vs monthly organic weight
models_fdp <- fit_flow_turb_models(flow_data = flow_data, 
                                      associated_data = sedi_data,
                                      flow_col = "Flow",
                                      other_col = "PctOrganicMean")
#
##Plot models 
(p12 <- ggplot_quad_fit(resultsdf = models_fdp$data_lookup,
                        results = models_fdp$models,
                        model_name = "all",
                        flow_col = "Flow",
                        value_col = "PctOrganicMean"))
#Optimal flow ranges & model formulas
foPSUM_range <- extract_model_coefficients(models_fdp$models)
foPSUM_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name) %>%
  print(n=75)
#
#
#
#  By Sections:
## 7, 14, 21, 28 day flow vs monthly sedimentation
models_fPn <- fit_flow_turb_models(flow_data = flow_data, 
                                      associated_data = sedi_pos_data,
                                      flow_col = "Flow",
                                      other_col = "PctOrganicMean")
#
#Plot models 
(p13 <- ggplot_quad_fit(resultsdf = models_fPn$data_lookup,
                        results = models_fPn$models,
                        model_name = "all",
                        flow_col = "Flow",
                        value_col = "PctOrganicMean"))
#Optimal flow ranges & model formulas
fPSUM_range <- extract_model_coefficients(models_fPn$models)
fPSUM_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name) %>%
  print(n= 25)
#
#
#
#
#
#
#### Curves mean F vs salinity ----
#
### Mean flow vs salinity
#
## Mean daily flow vs daily salinity
flow_mt <- Flow_mean_df %>% 
  dplyr::select(Analysis_Date, Estuary, Date, S155_Flow, S41_Flow, S44_Flow, North_Flow, South_Flow) %>%
  pivot_longer(cols = c(S155_Flow, S41_Flow, S44_Flow, North_Flow, South_Flow), names_to = c("Station", ".value"), names_pattern = "(.*)_(.*)")
sal_t <- Sali_raw %>%
  rename_with(~ sub("(_Sali).*", "\\1", .x)) %>% 
  pivot_longer(cols = c(LWL20_Sali, LWL19_Sali), names_to = c("Station", ".value"), names_pattern = "(.*)_(.*)")
models_fs_md <- fit_flow_models(flow_data = flow_mt, 
                                associated_data = sal_t,
                                flow_col = "Flow",
                                other_col = "Sali")
#Limit to desired models
models_fs_md <- filter_models(models_fs_md, c("LWL20_S41", "LWL20_South", "LWL19_S44", "LWL19_North"), mode = "remove")
#Plot models
(p <- ggplot_hyperbolic_fit(resultsdf = models_fs_md$data_lookup,
                            results = models_fs_md$models,
                            model_name = "all",
                            flow_col = "Flow",
                            value_col = "Sali"))
#
if(runANDsavePlots == "Y"){
  # Save combined plot:
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_salinity_MEANdaily_curves_",Sys.Date(),".png"),
    plot = p, width = 9, height = 5, units = "in", dpi = 300)
  #
  # Save indivudal plots:
  for (m_name in names(models_fs_md$models)) {
    
    p0 <- ggplot_hyperbolic_fit(resultsdf = models_fs_md$data_lookup,
                                results = models_fs_md$models,
                                model_name = m_name,
                                flow_col = "Flow",
                                value_col = "Sali")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow (cfs)",
           y = "Salinity")
    
    ggsave(
      filename = paste0("../PBC/Output/Flow/Individual/Flow_salinity_MEANdaily_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#Optimal flow ranges & model formulas
fs_mdaily_range <- rbind(
  flow_at_salinity_hyp2(models_fs_md$models, 10, models_fs_md$data_lookup) %>% mutate(Sal = "min", Flow = "max"), 
  flow_at_salinity_hyp2(models_fs_md$models, 20, models_fs_md$data_lookup) %>% mutate(Sal = "max", Flow = "min")) %>%
  left_join(
    extract_model_coefficients(models_fs_md$models) %>% 
      rename("salinity_station" = other_station))
#
fs_mdaily_range %>% 
  dplyr::select(salinity_station, flow_station, Sal, Flow, flow_at_target) %>% distinct()
fs_mdaily_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name)
#
#
##
##
#
#
## 7day and 14day flow vs daily salinity
flow_mt7 <- Flow_mean_df %>% 
  dplyr::select(Analysis_Date, Estuary, Date, Mean7, Mean14, Mean7_155, Mean14_155, Mean7_North, Mean14_North, Mean7_South, Mean14_South) %>%
  pivot_longer(cols = c(Mean7, Mean14, Mean7_155, Mean14_155, Mean7_North, Mean14_North, Mean7_South, Mean14_South), names_to = "Station", values_to = "Flow")
models_fs_md7 <- fit_flow_models(flow_data = flow_mt7, 
                                 associated_data = sal_t,
                                 flow_col = "Flow",
                                 other_col = "Sali")
#Limit to desired models
models_fs_md7 <- filter_models(models_fs_md7, c("LWL20_Mean7South", "LWL20_Mean14South", "LWL19_Mean7North", "LWL19_Mean14North"), mode = "remove")
#
#Plot models
(p2 <- ggplot_hyperbolic_fit(resultsdf = models_fs_md7$data_lookup,
                             results = models_fs_md7$models,
                             model_name = "all",
                             flow_col = "Flow",
                             value_col = "Sali"))
#
if(runANDsavePlots == "Y"){
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_MEANsalinity_7d_14d_curves_",Sys.Date(),".png"),
    plot = p2, width = 9, height = 5, units = "in", dpi = 300)
  #
  for (m_name in names(models_fs_md7$models)) {
    p0 <- ggplot_hyperbolic_fit(resultsdf = models_fs_md7$data_lookup,
                                results = models_fs_md7$models,
                                model_name = m_name,
                                flow_col = "Flow",
                                value_col = "Sali")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow (cfs)",
           y = "Salinity")
    ggsave(
      filename = paste0("../PBC/Output/Flow/Individual/Flow_MEANsalinity_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#Optimal flow ranges & model formulas
fs_m714_range <- rbind(
  flow_at_salinity_hyp2(models_fs_md7$models, 10, models_fs_md7$data_lookup) %>% mutate(Sal = "min", Flow = "max"), 
  flow_at_salinity_hyp2(models_fs_md7$models, 20, models_fs_md7$data_lookup) %>% mutate(Sal = "max", Flow = "min")) %>%
  left_join(
    extract_model_coefficients(models_fs_md7$models) %>% 
      rename("salinity_station" = other_station))
#
fs_m714_range %>% 
  dplyr::select(salinity_station, flow_station, Sal, Flow, flow_at_target) %>% distinct()
fs_m714_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name)
#
#
##
##
#
#
## Monthly mean flow vs monthly salinity - SALINTY FLOW CURVE
flow_mtm <- Flow_mean_df %>% 
  dplyr::select(Analysis_Date, Estuary, S155_Flow, S41_Flow, S44_Flow, North_Flow, South_Flow) %>%
  pivot_longer(cols = c(S155_Flow, S41_Flow, S44_Flow, North_Flow, South_Flow), names_to = c("Station", ".value"), names_pattern = "(.*)_(.*)") %>%
  group_by(Analysis_Date, Station) %>%
  summarise(Flow = mean(Flow, na.rm = T)) %>%
  rename(Date = Analysis_Date)
sal_tm <- MeanSalinity %>%
  pivot_longer(cols = c(-AnalysisDate, -Estuary), names_to = c("Station"), values_to = "Sali") %>%
  rename(Date = AnalysisDate) 
models_fs_mm <- fit_flow_models(flow_data = flow_mtm, 
                                associated_data = sal_tm,
                                flow_col = "Flow",
                                other_col = "Sali")
#Limit to desired models
models_fs_mm <- filter_models(models_fs_mm, c("LW-R4_S44", "LWL19_S155","LWL20_S155", "LW-L1_S155",
                                              "LW-L2_S155", "LW-L3_S155", "LW-R2_S155", "LW-R3_S155",
                                              "LW-R4_S155", "SC_S155", "NC_S155", "LW-L3_S41",
                                              "LW-L1_North", "LW-L2_North", "LW-L3_South", "LW-R2_South", "LW-R3_South", "LW-R4_North",
                                              "NC_S44", "SC_S41", "NC_North", "SC_South"), 
                              mode = "keep")
#Plot models
(p3 <- ggplot_hyperbolic_fit(resultsdf = models_fs_mm$data_lookup,
                             results = models_fs_mm$models,
                             model_name = "all",
                             flow_col = "Flow",
                             value_col = "Sali"))
#
if(runANDsavePlots == "Y"){
  ggsave(
    filename = paste0("../PBC/Output/Flow/Flow_MEANsalinity_monthly_curves_",Sys.Date(),".png"),
    plot = p3, width = 9, height = 5, units = "in", dpi = 300)
  #
  for (m_name in names(models_fs_mm$models)) {
    p0 <- ggplot_hyperbolic_fit(resultsdf = models_fs_mm$data_lookup,
                                results = models_fs_mm$models,
                                model_name = m_name,
                                flow_col = "Flow",
                                value_col = "Sali")
    plot0 <- p0 + 
      base_theme +
      scales_cont +
      labs(x = "Flow (cfs)",
           y = "Salinity")
    ggsave(
      filename = paste0("../PBC/Output/Flow/Individual/Flow_MEANsalinity_monthly_",m_name,"_",Sys.Date(),".png"),
      plot = plot0, width = 9, height = 5, units = "in", dpi = 300)
  }
} else {
  message("Manually save plots using existing code or update 'runANDsavePlots' to 'Y'.")
}
#
#Optimal flow ranges & model formulas
fs_mm_range <- rbind(
  flow_at_salinity_hyp2(models_fs_mm$models, 10, models_fs_mm$data_lookup) %>% mutate(Sal = "min", Flow = "max"), 
  flow_at_salinity_hyp2(models_fs_mm$models, 20, models_fs_mm$data_lookup) %>% mutate(Sal = "max", Flow = "min")) %>%
  left_join(
    extract_model_coefficients(models_fs_mm$models))
#
fs_mm_range %>% 
  dplyr::select(salinity_station, flow_station, Sal, Flow, flow_at_target) %>% distinct()
fs_mm_range %>% 
  dplyr::select(model_name, fit_stat) %>% 
  distinct() %>% 
  mutate(fit_stat = round(fit_stat, 4)) %>% 
  arrange(model_name)
#
#
#
#
#
#### Output summary and results data ----
#
#
# Create workbook
wb <- createWorkbook()

# Add each data frame to its own worksheet

#Summmary data
addWorksheet(wb, "Sal_summ")
writeData(wb, "Sal_summ", Sal_summ)

addWorksheet(wb, "Turb_summ")
writeData(wb, "Turb_summ", Turb_summ)

addWorksheet(wb, "Sedi_summ")
writeData(wb, "Sedi_summ", Sedi_summ)

addWorksheet(wb, "OrgW_summ")
writeData(wb, "OrgW_summ", OrgW_summ)

addWorksheet(wb, "OrgP_summ")
writeData(wb, "OrgP_summ", OrgP_summ)

addWorksheet(wb, "Sedi_df")
writeData(wb, "Sedi_df", SediDF_sta)

# BEST FLOW (only North and South comps)
addWorksheet(wb, "F_sal_7d14dB")
writeData(wb, "F_sal_7d14dB", fs_714_range_best)

addWorksheet(wb, "F_sal_monthlyB")
writeData(wb, "F_sal_monthlyB", fs_m_range_best)

# MEAN FLOW
addWorksheet(wb, "MF_sal_daily")
writeData(wb, "MF_sal_daily", fs_mdaily_range)

addWorksheet(wb, "F_sal_m7d14d")
writeData(wb, "F_sal_m7d14d", fs_m714_range)

addWorksheet(wb, "F_sal_mmonthly")
writeData(wb, "F_sal_mmonthly", fs_mm_range)

# TOTAL FLOW
addWorksheet(wb, "F_sal_daily")
writeData(wb, "F_sal_daily", fs_daily_range)

addWorksheet(wb, "F_sal_7d14d")
writeData(wb, "F_sal_7d14d", fs_714_range)

addWorksheet(wb, "F_sal_monthly")
writeData(wb, "F_sal_monthly", fs_m_range)

addWorksheet(wb, "F_turb_daily")
writeData(wb, "F_turb_daily", ft_daily_model)

addWorksheet(wb, "F_turb_lag1")
writeData(wb, "F_turb_lag1", ft_dayLag1_model)

addWorksheet(wb, "F_turb_lag2")
writeData(wb, "F_turb_lag2", ft_dayLag2_model)

addWorksheet(wb, "F_turb_7d14d")
writeData(wb, "F_turb_7d14d", ft_714_range)

addWorksheet(wb, "F_sedi_sta")
writeData(wb, "F_sedi_sta", fd_s_range)

addWorksheet(wb, "F_sedi_sec")
writeData(wb, "F_sedi_sec", fd_n_range)

addWorksheet(wb, "F_orwt_sta")
writeData(wb, "F_orwt_sta", fo_s_range)

addWorksheet(wb, "F_orwt_sec")
writeData(wb, "F_orwt_sec", fo_n_range)

addWorksheet(wb, "F_orpt_sta")
writeData(wb, "F_orpt_sta", foP_s_range)

addWorksheet(wb, "F_orpt_sec")
writeData(wb, "F_orpt_sec", fP_n_range)

addWorksheet(wb, "F_sediSUM_sta")
writeData(wb, "F_sediSUM_sta", fSUM_range)

addWorksheet(wb, "F_sediSUM_sec")
writeData(wb, "F_sediSUM_sec", fSUM_n_range)

addWorksheet(wb, "F_orwtSUM_sta")
writeData(wb, "F_orwtSUM_sta", foSUM_range)

addWorksheet(wb, "F_orwtSUM_sec")
writeData(wb, "F_orwtSUM_sec", foSUM_n_range)

addWorksheet(wb, "F_orptSUM_sta")
writeData(wb, "F_orptSUM_sta", foPSUM_range)

addWorksheet(wb, "F_orptSUM_sec")
writeData(wb, "F_orptSUM_sec", fPSUM_range)

# Save workbook
saveWorkbook(
  wb,
  file = "PBC/Output/LWL_Flow_Summary.xlsx",
  overwrite = TRUE
)
#
#
