# Project directory for the Drosophila melanogaster food choice and overwintering project
Repository contains scripts and information for the project including phenotypic and genomic analyses

## Purpose
Using genomic data of fruit fly populations, I test if candidate genes related to sensory detection of nutrients and behavioral choice are associated with late season generations such that we see strong allele frequency differences between early and late season time points. Ultimately, we wish to use this data as further evidence for one aspect of overwintering evolution in Drosophila melanogaster.
This project tests how nutritional environment and behavioral choice affect overwintering success.

This repository contains the scripts needed to run the analysis as well as directories of output files from the analysis. Input files are located outside the repository due to their large size.

## Setup: List any prerequisites, install steps, and/or configuration steps (modules to load)

Required modules: You will need to load the latest version of R found on the hpc: 4.5.3
``` module load r/4.5.3 ```

Within each R script, you will need to install and load the following packages:

``` "reshape2", "devtools", "stats", "datasets", "magrittr", "tidyr", "dplyr", "glmmTMB", "lme4","emmeans", "forcats", "outliers", "EnvStats", "data.table", "matrixStats","Rcpp", "stringi", "foreach", "rstatix" ```

OR alternatively, you can use the Kamiak Desktop On Demand and input:
``` conda-env/micro.r45 ```
in the Custom modules setting to have all packages available for use in the R script.

## Input: Describe the starting input files
The input files include:
1. glm outputs for SNPs across the whole genome from multiple populations at multiple time points
2. A list of candidate genes that we hypothesize are changing at greater frequency than background genes
3. A variant effect predictor file (VEP) containing detailed information relating SNPs to known genic loci in the D. melanogaster genome
4. A .bed file providing additional genic information such as gene id 

## Usage: Include example commands and/or screenshots showing how the scripts are meant to be used and in what order. 


### Running each R script

To run the R script, run it on the terminal after loading the r module using:
``` Rscript --vanilla ~/"Rscript.r" ```
OR
Use RStudio with OnDemand
OR 
create a simple bash script file with the module load and rscript within it and run it through the SLURM scheduler using:
``` sbatch ~/"Rscript.sh" ```


## Output: Describe the final output files.
