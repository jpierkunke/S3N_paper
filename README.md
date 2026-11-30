# How to use this code

## Setup

Install the S3N R package (it compiles C code, so you need a C compiler):

```r
# install.packages("remotes")
remotes::install_github("jpierkunke/S3N")
```

Other R packages used: SSN2, SSNbler, sf, igraph, Matrix, tidyverse, tictoc, shapefiles, magrittr, labelled, knitr, plyr, beepr, mapview, cowplot, latex2exp, egg, nhdplusTools, and (for the figures in `S3N_paper_species_plots.R` and `bench_and_validate.R`) the plotting packages loaded at the top of those scripts.

To create the folders the scripts write to (since git does not track empty folders):

```bash
mkdir -p R_outfiles std_outfiles stdout rout_S3N rout_SSN \
         bench_results lsn validateS3N Region5_results S3N_paper_species_plots \
         pwdists/input pwdists/output_obsobs pwdists/output_predsobs pwdists/std_outfiles \
         pwdists/Region5/input pwdists/Region5/output_obsobs pwdists/Region5/output_predsobs
```

The scripts in `pwdists/` take an optional dataset name (default `Region5`) and read and write only in `pwdists/<dataset>/`, using the input file `pwdists/<dataset>/input/preds_obs_pwdist_input_data_<dataset>.RData`. This keeps the Region 5 pairwise-distance files separate from the simulation files in `pwdists/`, so the simulations cannot overwrite them. To use them for another network, put its input file in `pwdists/<name>/input/` and pass `<name>` as the last argument to the scripts. (Note: The simulations do not use these scripts; they compute their pairwise distances within `2_bench_one_sim_S3N.R`.)

The slurm scripts (`*.sh`) contain account names, partitions, and environment setup (`source ~/.bashrc; mamba activate ...`) for our cluster; edit these for yours.

## Input data

Put the input data in `input_data/` with these subfolders:

- `flowlines/`: modified NHDPlusV2 flowlines for Region 5 built specifically for SSNs (`Flowline_MS05_NSI`), available from the [National Stream Internet](https://research.fs.usda.gov/rmrs/projects/national-stream-internet#download-data) (Nagel et al. 2017)
- `predpoints/`: prediction points for Region 5 (`PredictionPoints_MS05_NSI`) available from the [National Stream Internet](https://research.fs.usda.gov/rmrs/projects/national-stream-internet#download-data) (Nagel et al. 2017)
- `envir_covs/`: environmental covariates (see `combine_and_write_national_covariate_data()` in `S3N_functions.R` for the files expected)
    - `envir_covs/Hydrologic_alteration_McManamay2022/predicted_alteration_US_model.csv`: from `Hydrologic_alteration.zip` in McManamay et al. (2022), [doi:10.5281/zenodo.5839011](https://doi.org/10.5281/zenodo.5839011)
    - `envir_covs/Morrison2023_data/_IFI.stats.csv`: floodplain integrity index (`IFI_geomean`, per HUC12) from Morrison et al. (2023), [doi:10.5061/dryad.prr4xgxrk](https://doi.org/10.5061/dryad.prr4xgxrk)
    - All other covariate data are available from the [National Hydrography Dataset (NHD) Plus Version 2 Dataset](https://doi.org/10.5066/F7765D7V) (Wieczorek et al., 2018)
- `match_COMID_to_HUC12/`: `HUC12_PU_COMIDs_CONUS.csv`, downloaded originally as HUC12_PU_COMIDs_CONUS.dbf and converted to csv after adding a column for HUC 8. The same information is now publicly available under a different name and filetype: CrosswalkTable_NHDplus_HU12_CSV.7z, under Attached Files at (https://doi.org/10.5066/P9CFXHGT).
- `fish/`: `combined_fish_data_starting_1990.RData`, the combined fish survey data, available upon request (please email Julian Olden and Jess Kunke).
- `NHDPlusV2/nhd.csv`: NHDPlusV2 reach attributes for Region 05, used for stream order (line widths) in the species maps in `S3N_paper_species_plots.R`. Build it with `make_nhd_csv.R` from three tables in the [NHDPlusV2](https://www.epa.gov/waterdata/get-nhdplus-national-hydrography-dataset-plus-data) Region 05 download (`elevslope.dbf`, `PlusFlowlineVAA.dbf`, `EROM_MA0001.DBF`); see the comments in that script.

## Simulations

Since there are 950 simulations of both S3N and SSN, the code for the simulations is set up to use slurm. Clone this repo to your high-performance computing cluster.

To reproduce the simulations on a high-performance computing cluster using slurm:

1. Preprocess the initial streams data used for these simulations: `sbatch 0_bench_gen_streamsregion5.sh`
2. Generate the initial data files used for each simulation: `sbatch 1_bench_gen_initial_data.sh`
    - This runs one array task for each parameter combination (line) in `bench_params.txt`
3. Run the simulations: `./bench_allsims.sh`
    - This generates a slurm array job with 50 replicates (tasks) for each parameter combination in `bench_params.txt`
4. Compute the fixed-effect standard errors used for the coverage results: `sbatch compute_S3N_SE.sh` and `sbatch compute_SSN_SE.sh`
5. Compile the results and generate plots and summary statistics: Either download the results to your computer and run `bench_and_validate.R` locally, or run this R script on the cluster

## Region 5

To reproduce the Region 5 results,

1. Run `Region5.R`, using `Region5cluster.R` at the appropriate time (see comments in `Region5.R`) to generate the pairwise distances on a cluster
    - Computing pairwise distances with S3N will be updated soon to work efficiently on a laptop.
    - The section "sensitivity check: all weights set to 1" is not used in the paper and is off by default (`run_weights_1_check = FALSE`).
2. Render `Region5_diagnostics.qmd` to obtain the additional diagnostics on the results.
3. Run `S3N_paper_species_plots.R` for the species maps and bootstrap summaries in the paper.
