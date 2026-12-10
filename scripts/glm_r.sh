#!/bin/bash

#SBATCH --job-name=glm_r       
#SBATCH --account=rudman            # generally, set to either class, project, or your PIs last name
#SBATCH --partition=kamiak          # can use cas if that partition is available to you
#SBATCH --mail-user='$EMAIL'       
#SBATCH --mail-type=END,FAIL       # options include BEGIN,END,FAIL many people remove END to reduce emails
#SBATCH --nodes=1
#SBATCH --ntasks-per-node=36
#SBATCH --cpus-per-task=1
#SBATCH --mem=32G
#SBATCH --time=1-12:00:00          # since previous 1 shot efforts took 3+ hours, I wanted to give enough time to run these
#SBATCH --output=%x.o%j            # standard output file formatted: [jobname].o[jobid]
#SBATCH --error=%x.e%j             # error output file formatted: [jobname].e[jobid]
   

# Rscript file to run glm on E100 cages across 4 timepoints and founder; will use the output to test
# for candidate gene frequency vs background matched set in another script


# --- Step 1: load modules ---
# loads latest r version by default
module load r

# --- Step 2: Run R script

Rscript --vanilla glm_new.R

echo "GLM R script completed"
