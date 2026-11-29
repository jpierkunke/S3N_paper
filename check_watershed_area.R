# checking watershed area

library(sf) # for reading and possibly writing shapefiles
library(knitr) # for making tables
library(igraph) # for making the adjacency matrix
library(tictoc) # for benchmarking (timing to evaluate efficiency/runtime)
library(Matrix) # for efficient sparse adjacency matrix operations
library(tidyverse) # for efficient data manipulation
library(shapefiles) # for read.dbf
library(magrittr) # for the eager pipe
library(latex2exp) # for LaTeX formatting in plot labels
library(SSNbler) # to benchmark SSN preprocessing
library(SSN2) # to benchmark SSN distances and estimation
library(S3N) # S3N estimation and prediction

# assumes working directory is S3N_paper
source("S3N_functions.R")

# set filepaths
data_path = "input_data/"
covs_path = paste0(data_path, "envir_covs/") # environmental covariate data
streams_path = paste0(data_path, "flowlines/")  # flowline layer for Region 5
pred_path = paste0(data_path, "predpoints/") # prediction point layer for Region 5
comid_huc12_path = paste0(data_path, "match_COMID_to_HUC12/") # data matching COMIDs to HUC12s

# default location for where to save preprocessing output from this script
preproc_output = "pwdists/input/"
# where to save data to use as input in computing pairwise distances
pwdist_input_dir = "pwdists/input/"
# where to find the preds-obs pairwise distance results from the cluster
pwdist_predsobs_dir = "pwdists/output_predsobs/"
# where to find the obs-obs pairwise distance results from the cluster
pwdist_obsobs_dir = "pwdists/output_obsobs/"
bench_res_dir = "bench_results/"

load(paste0(bench_res_dir, "streams_region5_allvars.rda"))

# approach 1: 417,415 sq km
streams %>%
  st_drop_geometry() %>%
  summarize(
    n_reaches = n(),
    n_dups = sum(DUP_COMID == 1),
    total_km2_all = sum(AreaSqKM, na.rm = TRUE),
    total_km2_nodups = sum(AreaSqKM[DUP_COMID == 0], na.rm = TRUE),
    min_area = min(AreaSqKM, na.rm = TRUE)
  )
# # A tibble: 1 × 5
#   n_reaches n_dups total_km2_all total_km2_nodups min_area
#       <int>  <int>         <dbl>            <dbl>    <dbl>
# 1    169061    217       417415.          417415.        0

# approach 2: 421,966 sq km
library(nhdplusTools)
huc2 <- get_huc(id = "05", type = "huc02")
huc2 <- st_transform(huc2, st_crs(streams))
units::set_units(st_area(huc2), km^2) # 421966.1 [km^2]

