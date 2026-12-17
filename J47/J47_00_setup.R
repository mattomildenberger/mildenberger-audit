# =============================================================================
# Replication script for Lépissier, A., Mildenberger, M., Harrison, K., Boutron, C. and
# Lachapelle, E. (2026). "Partisanship and perceived costs predict carbon pricing opposition
# better than objective costs." Climatic Change 179:195.
#
# This is the posted script R/00_setup.R, complete and in its original order, with only the
# changes listed below, made so that it runs on any computer. No model, sample, survey wave,
# tree size, variable definition or plotted quantity has been changed. Each change is tagged
# "# [fix N]" beside the changed line, with the posted line quoted.
#   [fix 1]  here::i_am() worked only with R's working folder set to the package folder; paths are now
#            built from data_dir (default: the calling script's folder) by a here() of the same form.
#   [fix 2]  The output folders are created here (the posted run_all.R created them).
#   [fix 3]  An added line reports which font the figures use.
#
# This script loads the packages, sets the paths, the seed and the plot theme; it writes no
# file of its own. Run on its own it only checks that every package loads.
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

# 00_setup.R
# Shared preamble: packages, helper function, graphical parameters.
# Sourced by every numbered script. Paths are resolved with the `here` package
# relative to the replication folder (marked by the empty `.here` file).

suppressPackageStartupMessages({
  library(caret)        # varImp() for random forests
  library(dendextend)
  library(ggbiplot)     # PCA biplots (GitHub: vqv/ggbiplot, commit 7325e88)
  library(kableExtra)   # codebook table for the SI
  library(lmtest)       # coeftest() for clustered standard errors
  library(maptree)      # draw.tree()
  library(margins)      # average marginal effects for the logit comparison
  library(naniar)       # missingness summaries
  library(randomForest)
  library(regclass)
  library(relaimpo)     # Shapley (LMG) variance decomposition
  library(reshape2)
  library(rpart)
  library(rpart.plot)
  library(sandwich)     # vcovCL() for clustered standard errors
  library(showtext)
  library(stargazer)    # regression tables
  library(sysfonts)
  library(tidyverse)
  library(tree)         # classification trees
  library(here)         # attach last to avoid conflicts
})

# here::i_am("R/00_setup.R")   # [fix 1] posted script: here::i_am("R/00_setup.R")
if (!exists("data_dir")) data_dir <- local({   # [fix 1] folder of the script run with Rscript
  a <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  f <- if (length(a)) sub("^--file=", "", a[1]) else tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(f) && nzchar(f)) dirname(normalizePath(f)) else getwd()
})
here <- function(...) file.path(data_dir, ...)   # [fix 1] here("data", ...) now resolves under data_dir
for (d in c("data/derived", "output/figures", "output/tables"))   # [fix 2]
  dir.create(file.path(data_dir, d), recursive = TRUE, showWarnings = FALSE)   # [fix 2]
set.seed(1509)

# Send plots that the working script drew to the screen to a null device
if (!interactive()) pdf(NULL)

# Helper: coerce a 0/1 factor to numeric 0/1
bin_to_num <- function(x) {
  return(as.numeric(as.character(x)))
}

# Graphical parameters. The Google fonts need an internet connection; if they
# cannot be downloaded the figures fall back to the default sans-serif font.
theme_set(theme_minimal())
fonts_ok <- tryCatch({
  font_add_google("Montserrat", "montserrat")
  font_add_google("Lato", "lato")
  TRUE
}, error = function(e) {
  message("Google fonts unavailable (", conditionMessage(e), "); using default font.")
  FALSE
})
plot_family <- if (fonts_ok) "montserrat" else "sans"
if (fonts_ok) {
  showtext_auto()
  showtext_opts(dpi = 96)
}
theme_update(text = element_text(size = 20, family = plot_family),
             legend.spacing.x = unit("0.2", "cm"),
             title = element_text(size = 30))
my_theme <- theme(text = element_text(size = 20, family = plot_family),
                  legend.spacing.x = unit("0.2", "cm"),
                  legend.spacing.y = unit("0.2", "cm"),
                  title = element_text(size = 30))
cat("Setup loaded. Plot font:", plot_family, "\n")   # [fix 3]
