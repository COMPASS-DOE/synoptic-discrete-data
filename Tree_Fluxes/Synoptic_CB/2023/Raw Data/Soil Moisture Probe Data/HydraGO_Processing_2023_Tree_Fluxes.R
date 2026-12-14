### HydraGO Data Organization code ### 
library(dplyr)
library(tidyverse)
library(stringr)
library(lubridate)

# Read in files from folder with all 2022 files and make them all into one file 
file.list <- list.files(pattern = "HydraGO.*\\.csv$")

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
#head(alldat)

#if there is no memo then remove that line or if the memo is NA
alldat <- alldat[!(is.na(alldat$Memo) | alldat$Memo=="" | alldat$Memo=="test"), ]

#parse dates in columns
alldat$Timestamp <- mdy_hm(alldat$Timestamp)
alldat$Year <- paste(format(as.POSIXct(alldat$Timestamp), format = "%Y"))
alldat$Month <- paste(format(as.POSIXct(alldat$Timestamp), format = "%m"))
alldat$Month_Name <- paste(format(as.POSIXct(alldat$Timestamp), format = "%b"))
alldat$Date <- paste0(alldat$Year, alldat$Month)

##Select 2026 data
alldat <- alldat %>%
  filter(Year == "2026")

##Fix duplicates
alldat <- alldat %>% 
  filter(!(Memo == "SWH_TR_1" & Date == "202611")) %>% 
  filter(Memo != "SWH_TR_1_TRUE") %>% 
  mutate(Memo = gsub("SWH_TR_1_A", "SWH_TR_1", Memo))

#Parse Memo into site; zone; ID and replicate then put it in a column 
alldat$Site <- alldat$Memo
alldat <- alldat %>% 
  mutate(Site = case_when(
    str_detect(Site, "GCW") ~ "GCW",
    str_detect(Site, "GCReW") ~ "GCW",
    str_detect(Site, "GCREW") ~ "GCW",
    str_detect(Site, "gcrew") ~ "GCW",
    str_detect(Site, "GWI") ~ "GWI",
    str_detect(Site, "gwi") ~ "GWI",
    str_detect(Site, "GWi") ~ "GWI",
    str_detect(Site, "MSM") ~ "MSM",
    str_detect(Site, "msm") ~ "MSM",
    str_detect(Site, "SWH") ~ "SWH",
    TRUE ~ Site)) 

alldat$Zone <- alldat$Memo
alldat <- alldat %>% 
  mutate(Zone = case_when(
    str_detect(Zone, "SWAMP") ~ "SWAMP",
    str_detect(Zone, "SWH_UPCON") ~ "UP",
    #str_detect(Zone, "SWH_UP") ~ "SWAMP", #old from 2023 when we had up and upcon
    str_detect(Zone, "UP") ~ "UP",
    str_detect(Zone, "up") ~ "UP",
    str_detect(Zone, "TR") ~ "TR",
    str_detect(Zone, "tr") ~ "TR",
    str_detect(Zone, "WC") ~ "WC",
    str_detect(Zone, "W") ~ "WC",
    str_detect(Zone, "w") ~ "WC",
    str_detect(Zone, "wc") ~ "WC",
    str_detect(Zone, "WT") ~ "WC",
    TRUE ~ Zone)) 

alldat$Type <- alldat$Memo
alldat <- alldat %>% 
  mutate(Type = "Collar")

alldat$Replicate <- alldat$Memo
alldat <- alldat %>% 
  mutate(Replicate = case_when(
    str_detect(Replicate, "_1") ~ "1",
    str_detect(Replicate, "_2") ~ "2",
    str_detect(Replicate, "_3") ~ "3",
    str_detect(Replicate, "_4") ~ "4",
    str_detect(Replicate, "_5") ~ "5",
    str_detect(Replicate, "_6") ~ "6",
    str_detect(Replicate, "_7") ~ "7",
    str_detect(Replicate, "_8") ~ "8",
    str_detect(Replicate, "_9") ~ "9",
    str_detect(Replicate, "_10") ~ "10",
    str_detect(Replicate, "_19") ~ "19",
    str_detect(Replicate, "_A") ~ "A",
    str_detect(Replicate, "_B") ~ "B",
    str_detect(Replicate, "_C") ~ "C",
    str_detect(Replicate, "_a") ~ "A",
    str_detect(Replicate, "_b") ~ "B",
    str_detect(Replicate, "_c") ~ "C",
    str_detect(Replicate, "SipA") ~ "A",
    str_detect(Replicate, "SipB") ~ "B",
    str_detect(Replicate, "SipC") ~ "C",
    str_detect(Replicate, "sipA") ~ "A",
    str_detect(Replicate, "sipB") ~ "B",
    str_detect(Replicate, "sipC") ~ "C",
    str_detect(Replicate, "flux1") ~ "1",
    str_detect(Replicate, "flux2") ~ "2",
    str_detect(Replicate, "flux3") ~ "3",
    str_detect(Replicate, "flux4") ~ "4",
    str_detect(Replicate, "flux5") ~ "5",
    str_detect(Replicate, "_T1") ~ "1",
    str_detect(Replicate, "_T2") ~ "2",
    str_detect(Replicate, "_T3") ~ "3",
    str_detect(Replicate, "_T4") ~ "4",
    str_detect(Replicate, "_T5") ~ "5",
    str_detect(Replicate, "_T6") ~ "6",
    str_detect(Replicate, "_T7") ~ "7",
    str_detect(Replicate, "_T8") ~ "8",
    str_detect(Replicate, "COL1") ~ "1",
    str_detect(Replicate, "COL2") ~ "2",
    str_detect(Replicate, "COL3") ~ "3",
    str_detect(Replicate, "COL4") ~ "4",
    str_detect(Replicate, "COL5") ~ "5",
    str_detect(Replicate, "COL-1") ~ "1",
    str_detect(Replicate, "COL-2") ~ "2",
    str_detect(Replicate, "COL-3") ~ "3",
    str_detect(Replicate, "COL-4") ~ "4",
    str_detect(Replicate, "COL-5") ~ "5",
    TRUE ~ Replicate))

head(alldat)

##Make Plot ID to match flux data: GCW_TR_1_202606
alldat <- alldat %>% 
  mutate(Plot = paste(Site, Zone, Replicate, Date, sep = "_"))

head(alldat)

#remove unneccessary columns
finaldat <- alldat[ , -c(4,19:25)]
head(finaldat)

finaldat_unique <- distinct(finaldat)


# output data to csv 

write.csv(finaldat_unique, "COMPASS_Synoptic_2026_ALL_SoilCond_Data.csv", row.names = FALSE)


