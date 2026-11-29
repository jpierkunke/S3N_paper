#!/bin/bash
#SBATCH --job-name=ssn_se
#SBATCH --account=priority-jesskunke
#SBATCH --partition=priority
#SBATCH --exclude=epyc017
#SBATCH --cpus-per-task=4
#SBATCH --mem=24G
#SBATCH --time=12:00:00
#SBATCH --output=ssn_se_%j.out

source ~/.bashrc
mamba activate r4.5.1.S3N
export OMP_NUM_THREADS=1
cd $SLURM_SUBMIT_DIR
Rscript compute_SSN_SE.R "$@"
