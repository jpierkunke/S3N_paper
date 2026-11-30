#!/bin/bash
#SBATCH --job-name all_obsobs
#SBATCH --partition short
#SBATCH --cpus-per-task 4
#SBATCH --mem 20G
#SBATCH --nodes 1
#SBATCH --output std_outfiles/all_obsobs_%j.out

# usage: ./scripts/all_obsobs.sh [dataset] (dataset defaults to Region5)
nneighbors=10
dataset=${1:-Region5}

echo dataset $dataset

Rscript code/all_obsobs.R $nneighbors $dataset


