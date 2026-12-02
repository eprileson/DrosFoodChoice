
## Loading packages
packages <- c("future.apply", "readr", "purrr", "tibble", "stringr", "data.table", "stats", 
              "datasets", "magrittr", "tidyr", "dplyr", 
              "ggplot2", "lme4", "nlme",
             "emmeans", "forcats",
              "outliers", "EnvStats", "data.table", "matrixStats","Rcpp", "stringi", "foreach",
               "stats", "RColorBrewer", "R.utils")

installed_packages <- packages %in% rownames(installed.packages())

if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages], repos='http://cran.us.r-project.org', lib = "/home/eric.prileson/R/lib")
}
#load packages:
invisible(lapply(packages, library, character.only = TRUE))

##setwd 
# setwd('C:/Users/prile/Documents/WSU_PhD/RudmanLab/Projects/FoodChoice/FoodChoice/r')


## ------------ Data Prep & Filtering -------------- ##


## Loading meta data
meta <- read.csv("GHE_meta.csv")

## Loading allele frequency table 
freq <- read.csv("rudflies_2025_hafpipe.csv.gz")

## using fread from {data.table}
#freq <- fread("rudflies_2025_hafpipe.csv.gz", nrows = 250)
#head(freq)
#str(freq)

## Formatting column names
names(freq) <- gsub("[.]af","",names(freq))
names(freq) <- gsub("X","",names(freq))
names(freq)[1]="CHROM"
names(freq)[2]="POS"


## Loading coverage information
coverage <- read.table("read_depth_25.txt", header = TRUE, sep = "\t", check.names = FALSE)

## Extracting position information
cov_loci <- coverage[, 1:2]

## Removing samples from other experiments
freq <- freq[, 1:74] #removes Storage Effect and Spino experiments
freq <- freq[, -c(3:5, 11:26, 30:34, 63:65)] #removes Greenhouse treatments

#remove SE, Spino, and GH experiments from metadata file
meta <- meta[1:69, ]
meta <- meta[-c(6:29),]

## Extracting sample IDs from AF table
af_samples <- colnames(freq)[-(1:2)]

## Retain only those IDs in coverage matrix
coverage <- coverage[, c("CHROM", "POS", af_samples)]

## Filtering out rare alleles
threshold <- 0.05

freq <- freq[
  apply(freq[,3:ncol(freq)], 1, function(x) all(x >= threshold)),
]

loci.info <- freq[,1:2] ## Extracting position information


## Adding treatment column to meta data
#meta <- meta %>%
 # dplyr::mutate(treat = case_when(
  #  str_detect(Cage, "GH") ~ "GH",
   # str_detect(Cage, "Founder") ~ "Founder",
    #TRUE ~ "OUT"
#  ))


## Reordering ghe_dat and ghe_cov columns to match metadata row order
# freq_1 <- freq[, meta$Well_plate_ID]
# print(freq_1)
# coverage <- coverage[, meta$Well_plate_ID]

## Building a per-replicate range matrix to filter for frequency shifts
rep_ranges <- sapply(unique(meta$Cage), function(r) {    ## function is applied to each unique cage replicate which will get a column in the end
  rep_cols <- meta$Well_plate_ID[meta$Cage == r]  ## extracts all well-plate IDs that belong to a given cage
  rep_cols <- rep_cols[rep_cols %in% colnames(freq)]  ## makes sure that the IDs also exist in allele frequency table
  apply(freq[, rep_cols], 1, function(x) max(x) - min(x)) ### for each SNP for each sample, what is the max-min?
})


## Keeping SNP if ANY replicate shows >2% change over its own timepoints
max_rep_range <- apply(rep_ranges, 1, max)  ## for each SNP, what is the maximum range across replicates?

keep <- max_rep_range >0.02

freq <- freq[keep, ] ## keep SNPs for which the max range is >0.02


## Extracting position information
loci.info_filtered <- loci.info[keep, ]


## Ensuring sites in allele frequency table match over in coverage matrix
coverage <- cbind(cov_loci, coverage) ##reattaching site info

freq_id <- paste(loci.info_filtered$CHROM, loci.info_filtered$POS) ##ID list for AF

cov_id <- paste(coverage$CHROM, coverage$POS) ## ID list for COV

keep_both <- freq_id %in% cov_id ## extracting sites of af table also in cov table

freq <- freq[keep_both, ] ## filtering af for only those sites

loci.info_filtered <- loci.info_filtered[keep_both, ]

freq_id <- freq_id[keep_both] ##redefining key

idx <- match(freq_id, cov_id) ## which sites match in both keys

unmatched <- is.na(match(freq_id, cov_id))

print(sum(unmatched)) #0

coverage_filtered <- coverage[idx, ]  ##filtering coverage for matched sites

coverage_filtered <- coverage_filtered[, -c(1:2)] ## removing position info again


write.table(loci.info_filtered, file="full_filtered_loci_GHE.txt", sep="\t", quote=FALSE, row.names=FALSE)



## Pre-loop setup: building founder-only metadata
founders <- c("1_A1", "1_A2", "1_A3", "1_A4", "1_A5")

founder_meta <- meta[meta$Well_plate_ID %in% founders, ]

## Creating OUT and GH founder sets (but no psuedoreplication)
#founder_meta_tpt <- do.call(rbind, lapply(treat_levels, function(tl) {
 # fm <- founder_meta
  #fm$treat <- tl
  #fm
#}))

## Combine: experimental samples + founders-as-T0 (for timepoint contrasts only)
meta_tpt <- rbind(founder_meta, meta)

## Time as factor again
meta_tpt$Time.Point <- factor(meta_tpt$Time.Point)
levels(meta_tpt$Time.Point)


## EFFECTIVE COVERAGE MATRIX BASED ON RUDMAN ET AL., 2022
coverage_filtered <- data.frame(lapply(coverage_filtered, as.numeric))
colnames(coverage_filtered) <- gsub("^X", "", colnames(coverage_filtered))

# number of diploid individuals in the pool
n <- 120

# effective sample size matrix
min_cov <- 1  # removing sites with 0 coverage

coverage_filtered[coverage_filtered < min_cov] <- NA
N_eff <- (2*n * coverage_filtered - 1) / (2*n + coverage_filtered)
N_eff[N_eff <= 0] <- NA

##checks
print(nrow(freq))
print(nrow(N_eff))
print(identical(rownames(freq), rownames(N_eff)))



## ------------ GLM Loop -------------- ##
options(future.globals.maxSize = Inf)
plan(multicore, workers = 20)   ## parallelizing for faster runtime

results <- future_lapply(
  seq_len(nrow(freq)),
  function(g) {
    tryCatch({
      af <- as.numeric(freq[g, ]) ## extracting frequencies for this allele
      Ne <- as.numeric(N_eff[g, ]) ## extracting Ne for this allele
      
      ## --- Timepoint model (founders included as real T0 replicates) ---
      snp_tpt <- meta_tpt
      idx_tpt <- match(snp_tpt$Well_plate_ID, colnames(freq))  # match well-plate ID in meta to column name in af table
      af_tpt <- af[idx_tpt]; Ne_tpt <- Ne[idx_tpt]
      snp_tpt$alt <- round(af_tpt * Ne_tpt)  ## alternate af = af * Ne
      snp_tpt$ref <- round(Ne_tpt - snp_tpt$alt) ## reference af = total ind - alt individuals
      snp_tpt <- snp_tpt[!is.na(snp_tpt$alt) & !is.na(snp_tpt$ref), ] ##removing NAs
      
      # check that every Time.Point x treat cell still has at least 1 observation
      #cell_counts <- table(snp_tpt$Time.Point, snp_tpt$treat)
      #if (any(cell_counts == 0)) {
      #  stop("empty Time.Point x treat cell after coverage filtering")
     # }
      
      fit_tpt <- glm(cbind(alt, ref) ~ Time.Point,
                     family = quasibinomial, data = snp_tpt)
      if (!fit_tpt$converged) stop("tpt model did not converge")
      
      tpt <- as.data.frame(
        emmeans(fit_tpt, pairwise ~ Time.Point)$contrasts
      )$p.value
      #if (length(tpt) != 12) stop("tpt contrast length mismatch")
      
      list(tpt = tpt)
      
    }) 
    #error = function(e) {
  #    list(tpt = rep(NA, 6))
  },
  future.seed = TRUE
)



#extracting results
tpt <- do.call(
  rbind,
  lapply(results, function(x) x$tpt)
)

print(sum(sapply(results, function(x) all(is.na(x$tpt)))))
print(warnings())

tptcontrast.GHE <- cbind(loci.info_filtered, tpt)

write.table(tptcontrast.GHE, file="rudflies_2025_E_tpt.wLoci.GLMcontrast.txt", sep="\t", quote=FALSE, row.names=FALSE)
