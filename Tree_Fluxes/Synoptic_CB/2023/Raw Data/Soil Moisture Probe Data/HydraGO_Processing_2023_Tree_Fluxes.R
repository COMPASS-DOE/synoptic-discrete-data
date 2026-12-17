### HydraGO Data Organization code ### 
library(dplyr)
library(tidyverse)
library(stringr)
library(lubridate)

# Read in files from folder with all 2022 files and make them all into one file 
file.list <- list.files(pattern = "HydraGO.*\\.csv$")
file.list
#Read in the data 
alldat1 <- lapply(file.list, read.csv)

alldat <- data.table::rbindlist(alldat1, fill=TRUE)
head(alldat)

##Fix column names
colnames(alldat)

alldat <- alldat %>% 
  rename(
    Soil.Moisture.wfv = Soil.Moisture..wfv., 
    Soil.Moisture.percent = Soil.Moisture...., 
    Soil.Temperature.C = Soil.Temperature..C., 
    Soil.Temperature.F = Soil.Temperature..F., 
    Bulk.EC.Raw.dS.per.m. = Bulk.EC.Raw...dS.m., 
    Bulk.EC.TC.dS.per.m = Bulk.EC.TC...dS.m., 
    Pore.Water.EC.dS.per.m = Pore.Water.EC..dS.m.
  )

# capitalize the memo column
alldat$Memo <- toupper(alldat$Memo)

# parse data so we get the info that we want 
alldat$Memo <- gsub(" ", "_", alldat$Memo)
alldat$Memo <- gsub("-", "_", alldat$Memo)
head(alldat)

#if there is no memo then remove that line or if the memo is NA
alldat <- alldat[!(is.na(alldat$Memo) | alldat$Memo=="" | alldat$Memo=="TEST"| str_detect(alldat$Memo, "TEMPEST")), ]

#parse dates in columns
alldat$Timestamp <- mdy_hm(alldat$Timestamp)
alldat$Year <- paste(format(as.POSIXct(alldat$Timestamp), format = "%Y"))
alldat$Month <- paste(format(as.POSIXct(alldat$Timestamp), format = "%m"))
alldat$Month_Name <- paste(format(as.POSIXct(alldat$Timestamp), format = "%b"))
alldat$Date <- paste0(alldat$Year, alldat$Month)
alldat$Sample_Date <- date(alldat$Timestamp)

##Select 2023 data
alldat <- alldat %>%
  filter(Year == "2023") 

##Select the most recent measurement (in case of redo's)
alldat_redo <- alldat %>% 
  filter(str_detect(Memo, "REDO"))

##Get Sapflow Data
alldat <- alldat %>%
  filter(str_detect(Memo, "SF")) ##Is this the only data for tree fluxes? What do the A-C data mean? 

##Summarize data across replicates
alldat_sum <- alldat %>% 
  mutate(Replicate = str_sub(Memo, -1)) %>% 
  mutate(Memo1 = str_sub(Memo, end = -2)) %>% 
  group_by(Sample_Date, Memo1) %>% 
  summarize(  
    Soil.Moisture.wfv = mean(Soil.Moisture.wfv), 
    Soil.Moisture.percent = mean(Soil.Moisture.percent), 
    Soil.Temperature.C = mean(Soil.Temperature.C), 
    Soil.Temperature.F = mean(Soil.Temperature.F), 
    Bulk.EC.Raw.dS.per.m. = mean(Bulk.EC.Raw.dS.per.m.), 
    Bulk.EC.TC.dS.per.m = mean(Bulk.EC.TC.dS.per.m), 
    Pore.Water.EC.dS.per.m = mean(Pore.Water.EC.dS.per.m), 
    Latitude = mean(Latitude), 
    Longitude = mean(Longitude), 
    Timestamp = first(Timestamp)
  )

# #Parse Memo into site; zone; ID and replicate then put it in a column 
# alldat$Site <- alldat$Memo
# alldat <- alldat %>% 
#   mutate(Site = case_when(
#     str_detect(Site, "GCW") ~ "GCW",
#     str_detect(Site, "GCReW") ~ "GCReW",
#     str_detect(Site, "GWI") ~ "GWI",
#     str_detect(Site, "MSM") ~ "MSM",
#     str_detect(Site, "SWH") ~ "SWH",
#     str_detect(Site, "SHW") ~ "SWH",
#     TRUE ~ Site)) 
# 
# alldat$Zone <- alldat$Memo
# alldat <- alldat %>% 
#   mutate(Zone = case_when(
#     str_detect(Zone, "SWH_UPC") ~ "UP",
#     str_detect(Zone, "SWH_UPCON") ~ "UP",
#     str_detect(Zone, "SWH_UP") ~ "SWAMP",
#     str_detect(Zone, "UP") ~ "UP",
#     str_detect(Zone, "TR") ~ "TR",
#     str_detect(Zone, "WC") ~ "WC",
#     str_detect(Zone, "W") ~ "WC",
#     TRUE ~ Zone)) 
# 
# alldat$Type <- alldat$Memo
# alldat <- alldat %>% 
#   mutate(Type = case_when(
#     str_detect(Type, "Collar") ~ "Collar",
#     str_detect(Type, "COLLAR") ~ "Collar",
#     str_detect(Type, "Sip") ~ "Sipper",
#     str_detect(Type, "SIP") ~ "Sipper",
#     str_detect(Type, "SF") ~ "SapFlow Tree",
#     str_detect(Type, "TREE") ~ "SapFlow Tree",
#     str_detect(Type, "SIPPER") ~ "Sipper",
#     str_detect(Type, "COMPASS_") ~ "SapFlow Tree",
#     str_detect(Type, "_1A") ~ "SapFlow Tree",
#     str_detect(Type, "_1B") ~ "SapFlow Tree",
#     str_detect(Type, "_1C") ~ "SapFlow Tree",
#     str_detect(Type, "_2A") ~ "SapFlow Tree",
#     str_detect(Type, "_2B") ~ "SapFlow Tree",
#     str_detect(Type, "_2C") ~ "SapFlow Tree",
#     str_detect(Type, "_3A") ~ "SapFlow Tree",
#     str_detect(Type, "_3B") ~ "SapFlow Tree",
#     str_detect(Type, "_3C") ~ "SapFlow Tree",
#     str_detect(Type, "_4A") ~ "SapFlow Tree",
#     str_detect(Type, "_4B") ~ "SapFlow Tree",
#     str_detect(Type, "_4C") ~ "SapFlow Tree",
#     str_detect(Type, "_5A") ~ "SapFlow Tree",
#     str_detect(Type, "_5B") ~ "SapFlow Tree",
#     str_detect(Type, "_5C") ~ "SapFlow Tree",
#     str_detect(Type, "_6A") ~ "SapFlow Tree",
#     str_detect(Type, "_6B") ~ "SapFlow Tree",
#     str_detect(Type, "_6C") ~ "SapFlow Tree",
#     str_detect(Type, "_7A") ~ "SapFlow Tree",
#     str_detect(Type, "_7B") ~ "SapFlow Tree",
#     str_detect(Type, "_7C") ~ "SapFlow Tree",
#     str_detect(Type, "_8A") ~ "SapFlow Tree",
#     str_detect(Type, "_8B") ~ "SapFlow Tree",
#     str_detect(Type, "_8C") ~ "SapFlow Tree",
#     str_detect(Type, "1_A") ~ "SapFlow Tree",
#     str_detect(Type, "1_B") ~ "SapFlow Tree",
#     str_detect(Type, "1_C") ~ "SapFlow Tree",
#     str_detect(Type, "2_A") ~ "SapFlow Tree",
#     str_detect(Type, "2_B") ~ "SapFlow Tree",
#     str_detect(Type, "2_C") ~ "SapFlow Tree",
#     str_detect(Type, "3_A") ~ "SapFlow Tree",
#     str_detect(Type, "3_B") ~ "SapFlow Tree",
#     str_detect(Type, "3_C") ~ "SapFlow Tree",
#     str_detect(Type, "4_A") ~ "SapFlow Tree",
#     str_detect(Type, "4_B") ~ "SapFlow Tree",
#     str_detect(Type, "4_C") ~ "SapFlow Tree",
#     str_detect(Type, "5_A") ~ "SapFlow Tree",
#     str_detect(Type, "5_B") ~ "SapFlow Tree",
#     str_detect(Type, "5_C") ~ "SapFlow Tree",
#     str_detect(Type, "COL") ~ "Collar",
#     str_detect(Type, "WC_1") ~ "Collar",
#     str_detect(Type, "WC_A") ~ "Sipper",
#     str_detect(Type, "WC_2") ~ "Collar",
#     str_detect(Type, "WC_B") ~ "Sipper",
#     str_detect(Type, "WC_3") ~ "Collar",
#     str_detect(Type, "WC_C") ~ "Sipper",
#     str_detect(Type, "WC_4") ~ "Collar",
#     str_detect(Type, "WC_5") ~ "Collar",
#     str_detect(Type, "TR_1") ~ "Collar",
#     str_detect(Type, "TR_2") ~ "Collar",
#     str_detect(Type, "TR_3") ~ "Collar",
#     str_detect(Type, "TR_4") ~ "Collar",
#     str_detect(Type, "TR_5") ~ "Collar",
#     str_detect(Type, "W_1") ~ "Collar",
#     str_detect(Type, "W_A") ~ "Sipper",
#     str_detect(Type, "W_2") ~ "Collar",
#     str_detect(Type, "W_B") ~ "Sipper",
#     str_detect(Type, "W_3") ~ "Collar",
#     str_detect(Type, "W_C") ~ "Sipper",
#     str_detect(Type, "W_4") ~ "Collar",
#     str_detect(Type, "W_5") ~ "Collar",
#     TRUE ~ NA))
# # alldat$Type <- (ifelse(is.na(alldat$Type), "Collar", alldat$Type)) #needed to add collar to some of them that didn't have it in name
# 
# alldat$Replicate <- alldat$Memo
# alldat <- alldat %>% 
#   mutate(Replicate = case_when(
#     str_detect(Replicate, "_1") ~ "1",
#     str_detect(Replicate, "_2") ~ "2",
#     str_detect(Replicate, "_3") ~ "3",
#     str_detect(Replicate, "_4") ~ "4",
#     str_detect(Replicate, "_5") ~ "5",
#     str_detect(Replicate, "_6") ~ "6",
#     str_detect(Replicate, "_7") ~ "7",
#     str_detect(Replicate, "_8") ~ "8",
#     str_detect(Replicate, "_9") ~ "9",
#     str_detect(Replicate, "_19") ~ "19",
#     str_detect(Replicate, "_COLLAR1") ~ "1",
#     str_detect(Replicate, "_COLLAR2") ~ "2",
#     str_detect(Replicate, "_COLLAR3") ~ "3",
#     str_detect(Replicate, "_COLLAR4") ~ "4",
#     str_detect(Replicate, "_COLLAR5") ~ "5",
#     str_detect(Replicate, "_COL1") ~ "1",
#     str_detect(Replicate, "_COL2") ~ "2",
#     str_detect(Replicate, "_COL3") ~ "3",
#     str_detect(Replicate, "_COL4") ~ "4",
#     str_detect(Replicate, "_COL5") ~ "5",
#     str_detect(Replicate, "_A") ~ "A",
#     str_detect(Replicate, "_B") ~ "B",
#     str_detect(Replicate, "_C") ~ "C",
#     str_detect(Replicate, "SipA") ~ "A",
#     str_detect(Replicate, "SipB") ~ "B",
#     str_detect(Replicate, "SipC") ~ "C",
#     str_detect(Replicate, "SIPA") ~ "A",
#     str_detect(Replicate, "SIPB") ~ "B",
#     str_detect(Replicate, "SIPC") ~ "C",
#     str_detect(Replicate, "_1REDO") ~ "1",
#     str_detect(Replicate, "_2REDO") ~ "2",
#     str_detect(Replicate, "_3REDO") ~ "3",
#     str_detect(Replicate, "_4REDO") ~ "4",
#     str_detect(Replicate, "_5REDO") ~ "5",
#     TRUE ~ Replicate))
# 
# 
# head(alldat)
# 
# ##Make Plot ID to match flux data: GCW_TR_1_202506
# alldat <- alldat %>% 
#   mutate(Plot = paste(Site, Zone, Replicate, Date, sep = "_"))
# 
# head(alldat)
# 
# #remove unnecessary columns
# finaldat <- alldat[ , -c(4,19:25)]
# head(finaldat)
# 
# 
# finaldat_unique <- distinct(finaldat)

# output data to csv 
write.csv(alldat_sum, "COMPASS_Synoptic_2023_TreeFlux_SoilCond_Data.csv", row.names = FALSE)
