# =============================================================================
# Replication script for Lépissier, A., Mildenberger, M., Harrison, K., Boutron, C. and
# Lachapelle, E. (2026). "Partisanship and perceived costs predict carbon pricing opposition
# better than objective costs." Climatic Change 179:195.
#
# This is the posted script R/02_pca.R, complete and in its original order, with only the
# changes listed below, made so that it runs on any computer. No model, sample, survey wave,
# tree size, variable definition or plotted quantity has been changed. Each change is tagged
# "# [fix N]" beside the changed line, with the posted line quoted.
#   [fix 1]  The setup script is sourced from data_dir (default: this script's folder) under its new name.
#   [fix 2]  Added lines report each file written and print main-text results the script computes.
#
# It produces Figure 1 (output/figures/biplot_oppose_12.png), biplot_support_12.png and
# output/tables/pca_variance_explained.txt. Needs data/derived/panel_imputed.rds from J47_01.
#
# The set: six scripts, run in this order, each with Rscript, from the same folder:
#   J47_00_setup.R  J47_01_impute.R  J47_02_pca.R  J47_03_regressions.R  J47_04_trees.R  J47_05_robustness.R
# J47_00_setup.R is also sourced by each of the other five (as the posted 00_setup.R was); later
# scripts read what earlier ones saved in data/derived/ (panel_imputed.rds from 01, models.rds from 03).
#
# To run: put the six scripts in the top folder of the posted replication package, the folder
# holding the posted data/ folder (panel_vars.rds and codebook.csv), and run, for example,
#   Rscript J47_01_impute.R   (from that folder, or from anywhere with the script's full path).
# Outputs go to output/tables/, output/figures/ and data/derived/ under that folder, which the
# scripts create (the posted run_all.R created them; it ran the posted scripts from their R/
# folder and logged to output/run_log.txt, and is not needed with this set).
#
# What the set does not do. As the posted ReadMe states, the raw survey exports are not part of
# the package, so panel_vars.rds cannot be rebuilt: supplementary/DataPreparation.R will not run
# without the raw files and is not part of this set. The figures use Google fonts when they can
# be downloaded and otherwise the default sans-serif font ("Values are unaffected", ReadMe).
# Exploratory plots that the posted scripts draw without saving (the imputation chart, extra
# biplots, the dendrogram) go to the null device the posted 00_setup.R opens, as posted; they
# are not article figures. All random steps use set.seed(1509) as posted, so results do not
# vary between runs.
#
# Checked with R 4.5.1 and caret 7.0.1, dendextend 1.19.1, ggbiplot 0.55, kableExtra 1.4.0,
# lmtest 0.9.40, maptree 1.4.9, margins 0.3.28, naniar 1.1.0, randomForest 4.7.1.2, regclass 1.7,
# relaimpo 2.2.7, reshape2 1.4.4, rpart 4.1.24, rpart.plot 3.1.3, sandwich 3.1.1, showtext 0.9.7,
# stargazer 5.2.3, sysfonts 0.8.9, tidyverse 2.0.0 (ggplot2 4.0.1, dplyr 1.1.4), tree 1.0.45,
# here 1.0.2, on 7 December 2026.
# =============================================================================

# 02_pca.R
# Step 2: Principal Component Analysis and biplots (main text Figure 1).
# Input : data/derived/panel_imputed.rds
# Output: output/figures/biplot_oppose_12.png (Figure 1), biplot_support_12.png,
#         output/tables/pca_variance_explained.txt

# [fix 1] where the posted files are: the folder holding this script, found from the
# Rscript command line (or from source()); otherwise the working folder.
data_dir <- local({   # [fix 1]
  a <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  f <- if (length(a)) sub("^--file=", "", a[1]) else tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(f) && nzchar(f)) dirname(normalizePath(f)) else getwd()
})
source(file.path(data_dir, "J47_00_setup.R"))   # [fix 1] posted script: source(here::here("R", "00_setup.R"))

# PCA                       ####
## ## ## ## ## ## ## ## ## ## ##

panel <- readRDS(here("data", "derived", "panel_imputed.rds"))


# .. Select features ####
miss <- panel %>%
  miss_var_summary() %>%
  arrange(desc(pct_miss))

miss7 <- panel %>%
  filter(wave == "wave7") %>%
  miss_var_summary() %>%
  arrange(desc(pct_miss))

table(panel$bill_heatingoil_num, panel$wave, useNA = "ifany")
panel %>%
  select(bill_heatingoil_num) %>%
  drop_na %>%
  nrow
# 20
# Can't use the heating oil variables

table(panel$km_driven_23, panel$wave, useNA = "ifany")
panel %>%
  select(km_driven_23) %>%
  drop_na %>%
  nrow
# 469
panel %>%
  select(km_driven_23, wave) %>%
  drop_na %>%
  group_by(wave) %>%
  tally
# This is all wave 7

table(panel$familiar_bills_3, panel$wave, useNA = "ifany")
# No missing, all wave 7

table(panel$bill_diesel_13, panel$wave, useNA = "ifany")
# No missing, all wave 1

panel %>%
  select(bill_diesel_num, wave) %>%
  drop_na %>%
  group_by(wave) %>%
  tally
# wave      n
# <fct> <int>
# 1 wave6   915
# 2 wave7   930

table(panel$inc_heat_perceived_6, panel$wave, useNA = "ifany")
# No missing, data for waves 1, 4, 6, and 7

panel %>%
  select(inc_heat_perceived_num, wave) %>%
  drop_na %>%
  group_by(wave) %>%
  tally
# <fct> <int>
# 1 wave6   915
# 2 wave7   576

select_features <- c(
  "conservative",
  "liberal",
  "female",
  "french",
  "bachelors",
  "income_num_mid",
  "rural",
  "owner",
  # "home_size_num",
  "vehicle_num",
  "drive",
  # "km_driven_num",
  "left_right_num",
  "inc_heat_perceived_num",
  "inc_gas_perceived_num",
  "inc_overall_perceived_num",
  "gasprice_change_perceived_num",
  # "gasprice_change_jan_perceived_num",
  "fossil_home",
  # "renewable_home",
  # "fossil_water",
  # "renewable_water",
  # "fossil_stove",
  # "renewable_stove"
  # "bill_elec_winter_num_mid",
  # "bill_elec_summer_num_mid",
  "bill_elec_num",
  # "bill_natgas_winter_num_mid",
  # "bill_natgas_summer_num_mid",
  # "bill_natgas_num",
  # "bill_heatingoil_winter_num_mid",
  # "bill_heatingoil_num",
  # "bill_diesel_num_mid",
  "bill_diesel_num"
)

select_labels <- c("cp_support",
                   "cp_oppose",
                   "cp_strongsupport",
                   "cp_strongoppose",
                   "party_9")

sample_pca <- panel %>%
  select(all_of(c(select_features, select_labels))) %>%
  mutate_at(vars(c(select_features)), ~bin_to_num(.)) %>%
  drop_na()


# .. Estimate principal components ####
pca <- prcomp(sample_pca[, !names(sample_pca) %in% select_labels], 
              scale = TRUE, center = TRUE)
summary(pca)
capture.output(summary(pca), file = here("output", "tables", "pca_variance_explained.txt"))  # share of variance per PC (Figure 1 axis labels)
cat("PCA variance shares (Figure 1 axis labels) written: output/tables/pca_variance_explained.txt\n")   # [fix 2]

# Extract loadings from PC1
PC1 <- pca$rotation[, 1]
sort(PC1, decreasing = T)

# Extract loadings from PC2
PC2 <- pca$rotation[, 2]
sort(PC2, decreasing = T)


# .. Biplots ####
g <- ggbiplot(pca,
              groups = sample_pca$cp_support,
              ellipse = TRUE,
              alpha = 0.3,
              varname.size = 8) +
  scale_color_manual(name = "Carbon pricing",
                     labels = c("Oppose",
                                "Support"),
                     values = c("#00B0F6", "#FFD84D")) +
  labs(title = "Principal components of support for carbon pricing") +
  theme(legend.text = element_text(size = 20))
g
ggsave(g,
       file = here("output", "figures", "biplot_support_12.png"),
       width = 6, height = 4, units = "in")
cat("Biplot by support written: output/figures/biplot_support_12.png\n")   # [fix 2]

g <- ggbiplot(pca,
              groups = sample_pca$cp_oppose,
              ellipse = TRUE,
              alpha = 0.3,
              varname.size = 8) +
  scale_color_manual(name = "Survey respondent who:",
                     labels = c("(strongly) supports carbon pricing",
                                "(strongly) opposes carbon pricing"),
                     values = c("#FFD84D", "#00B0F6")) +
  labs(title = "Predictors of opposition to carbon pricing") +
  xlab("PC #1 (explains 15.1% of variation)") +
  ylab("PC #2 (explains 9.2% of variation)") +
  theme(legend.text = element_text(size = 20),
        legend.position = "bottom") +
  guides(color = guide_legend(ncol = 1, 
                              override.aes = list(linetype = 0)))
g
ggsave(g,
       file = here("output", "figures", "biplot_oppose_12.png"),
       width = 7, height = 5, units = "in")
cat("Figure 1 written: output/figures/biplot_oppose_12.png\n")   # [fix 2]

ggbiplot(pca,
         groups = sample_pca$cp_strongsupport,
         ellipse = TRUE,
         alpha = 0.3)
ggbiplot(pca,
         groups = sample_pca$cp_strongoppose,
         ellipse = TRUE,
         alpha = 0.3)
ggbiplot(pca,
         groups = sample_pca$party_9,
         ellipse = TRUE,
         alpha = 0.3)

# Plot other PCs
ggbiplot(pca,
         choices = c(1, 3),
         groups = sample_pca$cp_oppose,
         ellipse = TRUE,
         alpha = 0.3)
ggbiplot(pca,
         choices = c(3, 4),
         groups = sample_pca$cp_oppose,
         ellipse = TRUE,
         alpha = 0.3)


# .. Hierarchical clustering ####
# Compute Euclidean distance matrix
dist2 <- dist(sample_pca[, !names(sample_pca) %in% select_labels], method = "euclidean")

# Perform hierarchical clustering with complete linkage
set.seed(1509)
hclust <- hclust(dist2, method = "complete")

# Plot dendogram colored by 2 clusters
dend1 <- as.dendrogram(hclust)
dend1 <- color_branches(dend1, k = 2)
dend1 <- color_labels(dend1, k = 2)
dend1 <- set(dend1, "labels_cex", 0.5)
dend1 <- set_labels(dend1, 
                    labels = sample_pca$cp_oppose[order.dendrogram(dend1)])
plot(dend1)
rm(dend1, hclust, dist2)




