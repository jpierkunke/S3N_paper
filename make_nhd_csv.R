# make_nhd_csv.R -- builds input_data/NHDPlusV2/nhd.csv, a table of NHDPlusV2
# reach attributes by COMID for Region 05 (Ohio)
#
# Only StreamOrde is used in the paper (line widths in the species maps made by
# S3N_paper_species_plots.R); the other columns are kept so that this script
# reproduces the original nhd.csv
#
# Input: three attribute tables from the NHDPlusV2 Region 05 download
# (https://www.epa.gov/waterdata/get-nhdplus-national-hydrography-dataset-plus-data),
# copied into input_data/NHDPlusV2/:
#   - elevslope.dbf       (NHDPlusAttributes): elevations and slope
#   - PlusFlowlineVAA.dbf (NHDPlusAttributes): StreamOrde, Strahler stream order
#   - EROM_MA0001.DBF     (EROMExtension): Q0001C, mean annual flow

library(tidyverse)
library(shapefiles) # for read.dbf

nhd_path = "input_data/NHDPlusV2/"

elevslope = read.dbf(paste0(nhd_path, "elevslope.dbf"))$dbf %>%
  select(COMID, MAXELEVRAW:SLOPE) %>%
  mutate(across(where(is.numeric), ~na_if(., -9998))) # -9998 codes missing values
flowlinevaa = read.dbf(paste0(nhd_path, "PlusFlowlineVAA.dbf"))$dbf %>%
  rename(COMID = ComID) %>%
  select(COMID, StreamOrde)
erom = read.dbf(paste0(nhd_path, "EROM_MA0001.DBF"))$dbf %>%
  rename(COMID = ComID) %>%
  select(COMID, Q0001C)

nhd = elevslope %>%
  full_join(flowlinevaa, by = "COMID") %>%
  full_join(erom, by = "COMID")

write_csv(nhd, paste0(nhd_path, "nhd.csv"), na = "NA")
