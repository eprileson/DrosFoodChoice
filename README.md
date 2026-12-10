# Project directory for the Drosophila melanogaster food choice and overwintering project
This repository contains scripts and information for the project including phenotypic and genomic analyses.

## Purpose
In this project, we tested for phenotypic evolution across winter for fruit flies under two pairwise treatments: populations assigned one of two food types or allowed to choose their food type. (*Note: these phenotypic analyses are unrelated to the BIO 589 comptoolkit project*).
Given our findings of overwintering evolution, I also tested if candidate genes (potentially underlying overwinter adaptation), related to sensory detection of nutrients and behavioral choice, are associated with late season generations such that we see strong allele frequency differences between early and late season time points. Ultimately, we wish to use this data as further evidence for one aspect of overwintering evolution in *Drosophila melanogaster*.
Overall, the project tests how nutritional environment and behavioral choice affect overwintering success and investigates the genetic basis of this change.

This repository contains the scripts needed to run both the phenotypic analyses as well as the directories of output files from the analysis. Complete input files are located outside the repository due to their large size. Instead, truncated input files to accommodate local and repo storage are included here.

## Repository directory ('what's in here')
The `scripts` folder contains the code scripts as well as sample data files.
The `results` folder contains the output files from running each analysis.

## Setup (the setup below is just for the candidate gene analysis)

Required modules: You will need to load the latest version of R found on the hpc: 4.5.3
``` module load r/4.5.3 ```

Within each R script, you will need to install and load the following R packages:

``` "reshape2", "devtools", "stats", "datasets", "magrittr", "tidyr", "dplyr", "glmmTMB", "lme4","emmeans", "forcats", "outliers", "EnvStats", "data.table", "matrixStats","Rcpp", "stringi", "foreach", "rstatix" ```

OR alternatively, you can use the Kamiak Desktop On Demand and input:
``` conda-env/micro.r45 ```
in the Custom modules setting to have these packages available from the BIO589 CompToolkit Course modules available for use in the R script.

## Input: The input files are located within the `/scripts` directory
    - Note: each of these files are a subset of the full file; they should still run correctly with the script. 
        
#### The input files to run the glm test for each snp across timepoints for all populations you will need:
| File name | Brief description |
|---|---|
| 1. ```/GHE.meta.csv ``` | A metadata file with information about each population, replicate, and timepoint
| 2. ``` /af_table.csv``` | The allele frequency table imputed from a previous analysis
| 3. ``` /read_depth.txt ``` | Coverage information from genomic sequencing (i.e., read depth)


#### The input files to run the candidate gene analysis
| File name | Brief description |
|---|---|
| 1. ```glm.tpt.txt``` | Glm outputs from the first script
| 2. ```cand_gene.txt``` | A list of candidate genes that we hypothesize are changing at greater frequency than background genes
| 3. ``` vep_file.tsv ``` | A variant effect predictor file (VEP) containing detailed information relating SNPs to known genic loci in the D. melanogaster genome
| 4. ```snp.gff.overlap.csv``` | A gff file providing additional genic information such as gene id
| 5. ```/GHE.meta.csv ``` | A metadata file with information about each population, replicate, and timepoint
| 6. ```/af_table.csv``` | The allele frequency table imputed from a previous analysis

## Usage: Include example commands and/or screenshots showing how the scripts are meant to be used and in what order. 

### Running each R script
The scripts are located in the ```/scripts``` directory
You will need to run the glm script first to generate the glm output file (or statistical output for each snp between populations at each timepoint). Then, you can run the candidate gene analysis r script.
#### Three ways to run the R scripts
1. To run each R script, run it on the terminal after loading the r module using:
``` Rscript --vanilla ~/"glm_new.r" ```
``` Rscript --vanilla ~/"cand_gene_analysis.r"```


2. Use RStudio with OnDemand

 

3. Use the simple bash script and run it through the SLURM scheduler using:
- For the glm script:
``` sbatch ~/"glm_r.sh" ```

- For the candidate gene analysis script:
``` sbatch ~/"cand_gene_r.sh ```


## Output: 

### GLM script output
The glm script outputs one file, the glm contrast table ```results/"glm_tpt.txt" ```
- This is a txt file (contrasts of allele frequencies between timepoints for all populations)

### Candidate gene script output
The candidate gene script outputs multiple results files from the hypergeometric overlap test and the wilcoxon rank sum tests.
These results files include:
#### Hypergeometric overlap tests for contrasts for candidate genes and all genes
| File | Description
|---|---|
|```rudflies_2025.phyper_allSNPs_foodCand_FDR05.txt``` | FDR corrected p-values < 0.05 hypergeometric tests food choice candidate genes
|```rudflies_2025.phyper_allSNPs_foodCand_FDR01.txt``` | FDR corrected p-values < 0.01 hypergeometric tests food choice candidate genes
|```rudflies_2025.phyper_missenseSNPs_foodCand_FDR05.txt``` | FDR corrected p-values < 0.05 hypergeometric tests food choice candidate, missense variants
|```rudflies_2025.phyper_missenseSNPs_foodCand_FDR01.txt``` | FDR corrected p-values < 0.01 hypergeometric tests food choice candidate, missense variants
#### Wilcoxon rank sum test output files: mean, median, and percent significant p-values
| File | Description
|---|---|
|```rudflies_2025.glm.tpt.wilcox.p.means.txt``` | Wilcoxon rank sum tests mean p-value output per timepoint contrast
|```rudflies_2025.glm.tpt.wilcox.p.medians.txt``` | Wilcoxon rank sum tests median p-value output per timepoint contrast
|```rudflies_2025.glm.tpt.wilcox.p.percsig.txt``` | Wilcoxon rank sum tests total percent significant p-values per timepoint contrast
    - table output of minimum p-values for each timepoint contrast for candidate and all genes

### Contributors
Eric Prileson, Josh Faber-Hammond, Lana Daniels, Brynne Ruotsalainen, Seth Rudman
