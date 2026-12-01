#########################################################################################
############# Candidate Gene / Food Choice / Cleaning and Plotting Script ############################
################### Testing between timepoints w/ 2025 Allele frequencies of candidate genes ##########
########################################################################################################################

### In R ###
##packages and libraries
packages <- c("lubridate", "pwr", "pwrss", "reshape2", "devtools", "stats", "TMB", 
              "MARSS", "datasets", "magrittr", "tidyr", "dplyr", "forecast", 
              "ggplot2", "viridis", "MASS", "AICcmodavg", "glmmTMB", "lme4", "nlme",
              "ggeffects", "emmeans", "DHARMa", "car", "boot", "geepack", "cowplot", "forcats", "visreg",
              "outliers", "EnvStats", "data.table", "matrixStats","Rcpp", "stringi", "foreach",
              "ggpubr", "stats", "ggfortify", "zoo", "rstatix", 'slider', "RColorBrewer")
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}
#load packages:
invisible(lapply(packages, library, character.only = TRUE))

##setwd 
setwd('/data/lab/rudman/Eric/Food_choice/')

###
### Read in raw min p_vals from candidates
### 
raw_p.cand <- read.table("results/rudflies_2025.glm.tpt.minpval.food.txt", header = TRUE)
head(raw_p.cand)

#remove founder comparisons:
raw_p.cand <- raw_p.cand[,-c(2:5)]
head(raw_p.cand)

#pivot to long form:
raw_p.cand.long <- raw_p.cand %>%
  pivot_longer(cols = c("T1.T2.pval", "T1.T3.pval", "T1.T4.pval", "T2.T3.pval", "T2.T4.pval",
                                  "T3.T4.pval"),
               names_to = "Timepoint", values_to = "P_val") %>%
  as.data.frame()

head(raw_p.cand.long)

#change timepoint to facftor:
raw_p.cand.long$Timepoint <- as.factor(raw_p.cand.long$Timepoint)
levels(raw_p.cand.long$Timepoint)

#change p.val to -log10:
raw_p.cand.long$log10_p <- -1*(log10(raw_p.cand.long$P_val))
head(raw_p.cand.long)


#basic plot:
ggplot(data = raw_p.cand.long, aes(x = Timepoint, y = log10_p, color = Timepoint))+
  geom_boxplot()+
  #scale_y_log10()+
  scale_color_viridis_d()+
  guides(color = "none")+
  labs(x = "Timepoint contrast", y = "P_value (- log 10)")+
  theme_classic()+
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 16))




###
### Read in PHYPER datasets
###


###
### Read in total fdr min vals (from all genes)
###
p.vals_total <- read.table("results/rudflies_2025.glm.tpt.minpval.txt", header = TRUE)
head(p.vals_total)

#remove founder comparisons:
p.vals_total <- p.vals_total[,-c(2:5)]
head(p.vals_total)

#change col names:
colnames(p.vals_total) <- c("Gene", "T1-T2", "T1-T3", "T1-T4", "T2-T3", "T2-T4", "T3-T4")
head(p.vals_total)

str(p.vals_total)


#pivot to long: timepoint contrast, pvalue
p.vals_total.long <- p.vals_total %>%
  pivot_longer(cols = c("T1-T2", "T1-T3", "T1-T4", "T2-T3", "T2-T4",
  "T3-T4"), names_to = c("Timepoint_contrast"),
               values_to = "P_value") %>%
  as.data.frame()

head(p.vals_total.long, n = 10)

#change t-point contrast to discrete var
p.vals_total.long$Timepoint_contrast <- as.factor(p.vals_total.long$Timepoint_contrast)
levels(p.vals_total.long$Timepoint_contrast)

#change pvalue to -log10;
p.vals_total.long$log10.P_value <- -log10(p.vals_total.long$P_value)
head(p.vals_total.long)

#basic plot:
ggplot(data = p.vals_total.long, aes(x = Timepoint_contrast, y = log10.P_value, color = Timepoint_contrast))+
  geom_boxplot()+
  ylim(0,5)+
  scale_color_viridis_d()+
  guides(color = "none")+
  labs(x = "Timepoint contrast", y = expression(paste(Delta, " P (-log 10)")))+
  theme_classic()+
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 16))


## run statistical tests:



#####
#### Now repeat with food min fdr pvalues
######
p.vals_food <- read.table("results/rudflies_2025.glm.tpt.minpval.food.txt", header = TRUE)
head(p.vals_food)

#remove founder comparisons:
p.vals_food <- p.vals_food[,-c(2:5)]
head(p.vals_food)

#change col names:
colnames(p.vals_food) <- c("Gene", "T1-T2", "T1-T3", "T1-T4", "T2-T3", "T2-T4", "T3-T4")
head(p.vals_food)

str(p.vals_food)


#pivot to long: timepoint contrast, pvalue
p.vals_food.long <- p.vals_food %>%
  pivot_longer(cols = c("T1-T2", "T1-T3", "T1-T4", "T2-T3", "T2-T4",
                        "T3-T4"), names_to = c("Timepoint_contrast"),
               values_to = "P_value") %>%
  as.data.frame()

head(p.vals_food.long, n = 10)

#change t-point contrast to discrete var
p.vals_food.long$Timepoint_contrast <- as.factor(p.vals_food.long$Timepoint_contrast)
levels(p.vals_food.long$Timepoint_contrast)

#change pvalue to -log10;
p.vals_food.long$log10.P_value <- -log10(p.vals_food.long$P_value)
head(p.vals_food.long)

#basic plot:
ggplot(data = p.vals_food.long, aes(x = Timepoint_contrast, y = log10.P_value, color = Timepoint_contrast))+
  geom_boxplot()+
  ylim(0,5)+
  scale_color_viridis_d()+
  guides(color = "none")+
  labs(x = "Timepoint contrast", y = expression(paste(Delta, " P (-log 10)")))+
  theme_classic()+
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 16))


## combined plot with food and all genes:
ggplot(data = p.vals_total.long, aes(x = Timepoint_contrast, y = log10.P_value, color = Timepoint_contrast))+
  geom_boxplot()+
  geom_point(data = p.vals_food.long, aes(x = Timepoint_contrast, y = log10.P_value, color = Timepoint_contrast), inherit.aes = FALSE, stat = "summary", fun = "mean")+
  geom_errorbar(data = p.vals_food.long, aes(x = Timepoint_contrast, y = log10.P_value, color = Timepoint_contrast), inherit.aes = FALSE, stat = "summary", fun.data = "mean_se")+
  ylim(0,5)+
  scale_color_viridis_d()+
  guides(color = "none")+
  labs(x = "Timepoint contrast", y = expression(paste(Delta, " P (-log 10)")))+
  theme_classic()+
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 16))




## run statistical tests:






