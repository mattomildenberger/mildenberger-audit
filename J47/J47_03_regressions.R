# =============================================================================
# Replication script for Lépissier, A., Mildenberger, M., Harrison, K., Boutron, C. and
# Lachapelle, E. (2026). "Partisanship and perceived costs predict carbon pricing opposition
# better than objective costs." Climatic Change 179:195.
#
# This is the posted script R/03_regressions.R, complete and in its original order, with only the
# changes listed below, made so that it runs on any computer. No model, sample, survey wave,
# tree size, variable definition or plotted quantity has been changed. Each change is tagged
# "# [fix N]" beside the changed line, with the posted line quoted.
#   [fix 1]  The setup script is sourced from data_dir (default: this script's folder) under its new name.
#   [fix 2]  Added lines report each file written and print main-text results the script computes.
#
# It produces Table 1 (output/tables/Table1_full_model.tex, pricing_full_model.txt), SI Tables
# S1 to S3 and the intermediate model tables in output/tables/, prints the nested-model tests and
# the logit marginal effects, and saves data/derived/models.rds for J47_05. Needs J47_01 first.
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

# 03_regressions.R
# Step 3: linear probability models of carbon-pricing opposition (Table 1 and
# SI tables), logit comparison, models of perceived costs, nested-model F-tests.
# Input : data/derived/panel_imputed.rds
# Output: output/tables/Table1_full_model.tex, pricing_*.txt,
#         SI_baseline_support_vs_oppose.tex, SI_logit_AME.csv,
#         SI_cost_perceptions.tex, perceived_*.txt; F-test output is in the run log.
#         Fitted models are saved to data/derived/models.rds for 05_robustness.R.

# [fix 1] where the posted files are: the folder holding this script, found from the
# Rscript command line (or from source()); otherwise the working folder.
data_dir <- local({   # [fix 1]
  a <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  f <- if (length(a)) sub("^--file=", "", a[1]) else tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(f) && nzchar(f)) dirname(normalizePath(f)) else getwd()
})
source(file.path(data_dir, "J47_00_setup.R"))   # [fix 1] posted script: source(here::here("R", "00_setup.R"))

# REGRESSIONS               ####
## ## ## ## ## ## ## ## ## ## ##

panel <- readRDS(here("data", "derived", "panel_imputed.rds"))

wave7IDs <- panel %>% filter(wave == "wave7") %>% pull(responseid)

sample <- panel %>% 
  filter(responseid %in% wave7IDs)


# .. Baseline model of support for carbon pricing ####
fit0a <- lm(bin_to_num(cp_oppose) ~ edu_5 + income_6 + rural +
              left_right_num + conservative, 
            data = sample)
summary(fit0a)
nobs(fit0a)

fit0b <- lm(bin_to_num(cp_support) ~ edu_5 + income_6 + rural +
              left_right_num + liberal, 
            data = sample)
summary(fit0b)
nobs(fit0b)

stargazer(fit0a, fit0b, type = "text",
          out = here("output", "tables", "pricing_base.txt"))
cat("Table written: output/tables/pricing_base.txt\n")   # [fix 2]

fit0a$AIC <- AIC(fit0a)
fit0b$AIC <- AIC(fit0b)
attr(fit0a$AIC, "names") <- "Aikake Inf. Crit."
attr(fit0b$AIC, "names") <- "Aikake Inf. Crit."

stargazer(fit0a, 
          fit0b, 
          type = "latex", style = "ajps",
          title = "Determinants of support for or opposition to carbon pricing",
          dep.var.labels = c("Oppose", "Support"),
          covariate.labels = c("Education: High school", "Education: Some college", "Education: College", "Education: Graduate or prof. degree",
                               "Income: 20,000-40,000", "Income: 40,000-60,000", "Income: 60,000-80,000", "Income: 80,000-100,000", "Income: 100,000 and over",
                               "Rural (dummy)",
                               "Left-right: 0-1 (1 is far right)",
                               "Conservative (dummy)",
                               "Liberal (dummy)"),
          model.numbers = FALSE,
          keep.stat = c("n", "adj.rsq", "f", "AIC"),
          out = here("output", "tables", "SI_baseline_support_vs_oppose.tex"))  # SI Appendix C table
cat("SI Table S2 written: output/tables/SI_baseline_support_vs_oppose.tex\n")   # [fix 2]
# Choose fit0a - work with cp_oppose


# .. As a robustness check, fit base model with logit instead

fit0a_logit <- glm(bin_to_num(cp_oppose) ~ edu_5 + income_6 + rural +
                     left_right_num + conservative, 
                   data = sample,
                   family = binomial(link = "logit"))

# View results
summary(fit0a_logit)
nobs(fit0a_logit)

# Get AMEs to compare against LPM coefficients
library(margins)

# Get average marginal effects (AME) - comparable to LPM coefficients
ame_logit <- summary(margins(fit0a_logit))
print(ame_logit)
write.csv(ame_logit, here("output", "tables", "SI_logit_AME.csv"), row.names = FALSE)  # SI Appendix D, logit column
cat("SI Table S3 logit AMEs written: output/tables/SI_logit_AME.csv\n")   # [fix 2]

# .. Regress support for carbon pricing on perceived costs ####
fit1a <- lm(bin_to_num(cp_oppose) ~ edu_5 + income_6 + rural + 
              left_right_num + conservative +
              # familiar_bills_3 +
              inc_heat_perceived_num + inc_gas_perceived_num + inc_overall_perceived_num + 
              gasprice_change_perceived_num,
            data = sample)
summary(fit1a)
nobs(fit1a)
VIF(fit1a)

fit1b <- lm(bin_to_num(cp_oppose) ~ edu_5 + income_6 + rural +
              left_right_num + conservative +
              # familiar_bills_3 +
              inc_heat_perceived_6 + inc_gas_perceived_6 + inc_overall_perceived_num + 
              gasprice_change_perceived_num,
            data = sample)
summary(fit1b)
nobs(fit1b)
VIF(fit1b)

fit1c <- lm(bin_to_num(cp_oppose) ~ edu_5 + income_6 + rural +
              left_right_num + conservative +
              # familiar_bills_3 +
              inc_heat_perceived_4 + inc_gas_perceived_4 + inc_overall_perceived_num + 
              gasprice_change_perceived_num,
            data = sample)
summary(fit1c)
nobs(fit1c)
VIF(fit1c)

stargazer(fit1a, fit1b, fit1c,
          type = "text",
          out = here("output", "tables", "pricing_perceived.txt"))
cat("Table written: output/tables/pricing_perceived.txt\n")   # [fix 2]
AIC(fit1b,
    fit1c)
BIC(fit1b,
    fit1c)
# Choose model where inc_heat_perceived_* are inc_gas_perceived_*
# are factors instead of numeric.
# Choose model where factor are collapsed from 6 to 4.
# Choose fit1c


# .. Regress support for carbon pricing on actual costs ####
fit2a <- lm(bin_to_num(cp_oppose) ~ edu_5 + income_6 + rural +
              left_right_num + conservative +
              owner + home_size_num +
              fossil_home + fossil_water + fossil_stove,
            data = sample)
summary(fit2a)
nobs(fit2a)
VIF(fit2a)

fit2b <- lm(bin_to_num(cp_oppose) ~ edu_5 + income_6 + rural +
              left_right_num + conservative +
              owner + home_size_num +
              fossil_home + fossil_water + fossil_stove +
              drive + vehicle_num + km_driven_num,
            data = sample)
summary(fit2b)
nobs(fit2b)

fit2c <- lm(bin_to_num(cp_oppose) ~ edu_5 + income_6 + rural +
              left_right_num + conservative +
              # owner + home_size_num +
              # fossil_home + fossil_water + fossil_stove +
              drive + vehicle_num + km_driven_num +
              bill_elec_num + bill_diesel_num,
            data = sample)
summary(fit2c)
nobs(fit2c)

fit2d <- lm(bin_to_num(cp_oppose) ~ edu_5 + income_6 + rural +
              left_right_num + conservative +
              owner + home_size_num +
              fossil_home + fossil_water + fossil_stove +
              drive + vehicle_num + km_driven_num +
              bill_elec_num + bill_diesel_num,
           data = sample)
summary(fit2d)
nobs(fit2d)

stargazer(fit2a, fit2b, fit2c, fit2d, 
          type = "text",
          out = here("output", "tables", "pricing_actual.txt"))
cat("Table written: output/tables/pricing_actual.txt\n")   # [fix 2]
# Choose fit2d but report all models in appendix


# .. Add interaction terms for actual costs ####
fit3a <- lm(bin_to_num(cp_oppose) ~ edu_5 + income_6 + rural +
              left_right_num + conservative +
              owner + home_size_num +
              fossil_home + fossil_water + fossil_stove +
              home_size_num * fossil_home +
              bill_elec_num + bill_diesel_num +
              drive + vehicle_num + km_driven_num +
              drive * km_driven_num,
            data = sample)
summary(fit3a)
nobs(fit3a)

stargazer(fit2d, fit3a, 
          type = "text",
          out = here("output", "tables", "pricing_actual_interactions.txt"))
cat("Table written: output/tables/pricing_actual_interactions.txt\n")   # [fix 2]
AIC(fit2d,
    fit3a)
# fit3a performs marginally better
# But only interaction between drive and km_driven_num is significant


# .. Regress carbon pricing support on a model of perceived and actual costs ####
# Include perceived and actual costs in the model
fit4a <- lm(bin_to_num(cp_oppose) ~ edu_5 + income_6 + rural +
              left_right_num + conservative +
              inc_heat_perceived_4 + inc_gas_perceived_4 + inc_overall_perceived_num +
              gasprice_change_perceived_num +
              owner + home_size_num +
              fossil_home + fossil_water + fossil_stove +
              home_size_num * fossil_home +
              bill_elec_num + bill_diesel_num +
              drive + vehicle_num + km_driven_num +
              drive * km_driven_num,
            data = sample)
summary(fit4a)
nobs(fit4a)

stargazer(fit0a,
          fit1c,
          fit3a,
          fit4a,
          type = "text",
          no.space = TRUE,
          out = here("output", "tables", "pricing_full_model.txt"))
cat("Table 1 (text) written: output/tables/pricing_full_model.txt\n")   # [fix 2]
# fit4a performs better

stargazer(fit0a,
          fit1c,
          fit3a,
          fit4a,
          type = "latex", style = "ajps",
          title = "Determinants of opposition to carbon pricing as a function of costs",
          dep.var.labels = c("Opposition to carbon pricing"),
          covariate.labels = c("Education: High school", "Education: Some college", "Education: College", "Education: Graduate",
                               "Income: 20,000-40,000", "Income: 40,000-60,000", "Income: 60,000-80,000", "Income: 80,000-100,000", "Income: 100,000 and over",
                               "Rural (dummy)",
                               "Left-right: 0-1 (1 is far right)",
                               "Conservative (dummy)",
                               "Perceived inc. heating: 1-50 per month", "Perceived inc. heating: 50-99 per month", "Perceived inc. heating: 100 or more per month",
                               "Perceived inc. gas: 1-50 per month", "Perceived inc. gas: 50-99 per month", "Perceived inc. gas: 100 or more per month",
                               "Perceived increase in overall costs (due to CP)",
                               "Perceived increase in gas prices (cents/liter)",
                               "Home owner (dummy)",
                               "Home size (square ft.)",
                               "Home heating is fossil fuels (dummy)",
                               "Water heating is fossil fuels (dummy)",
                               "Fossil fuel stove (dummy)",
                               "Monthly electricity bill",
                               "Monthly gasoline/diesel bill",
                               "Drives to work (dummy)",
                               "Number of vehicles owned",
                               "Yearly kilometers driven",
                               "Home size * fossil home",
                               "Drives to work * Kilometers driven"),
          # model.numbers = FALSE,
          single.row = TRUE,
          se = NULL,
          keep.stat = c("n", "adj.rsq"),
          out = here("output", "tables", "Table1_full_model.tex"))  # main text Table 1
cat("Table 1 (LaTeX) written: output/tables/Table1_full_model.tex\n")   # [fix 2]


# .. Compare nested models ####
# Variables used in the full model
vars <- c("cp_oppose",
          "edu_5",
          "income_6",
          "rural",
          "left_right_num",
          "conservative",
          "inc_heat_perceived_4",
          "inc_gas_perceived_4",
          "inc_overall_perceived_num",
          "gasprice_change_perceived_num",
          "owner",
          "home_size_num",
          "fossil_home",
          "fossil_water",
          "fossil_stove",
          "bill_elec_num",
          "bill_diesel_num",
          "drive",
          "vehicle_num",
          "km_driven_num")

# Subset data to obtain complete cases for the variables in the full model
sample_complete <- sample %>%
  select(all_of(vars)) %>%
  drop_na

# Perform F-test to compare nested models
fit0a_complete <- update(fit0a, data = sample_complete)
anova(fit0a_complete, fit4a)
# Reject the null hypothesis that the full model fit4a can be reduced 
# to the baseline model fit0a_complete

fit1c_complete <- update(fit1c, data = sample_complete)
anova(fit1c_complete, fit4a)
# Fail to reject the null hypothesis that the full model fit4a can be reduced 
# to the perceived costs model fit1c_complete

fit2d_complete <- update(fit2d, data = sample_complete)
anova(fit2d_complete, fit4a)
# Reject the null hypothesis that the full model fit4a can be reduced 
# to the actual costs model fit2d_complete

fit3a_complete <- update(fit3a, data = sample_complete)
anova(fit3a_complete, fit4a)
# Reject the null hypothesis that the full model fit4a can be reduced 
# to the actual costs model with interactions fit3a_complete





# PERCEPTIONS OF COSTS      ####
## ## ## ## ## ## ## ## ## ## ##

sample <- panel %>% 
  filter(responseid %in% wave7IDs)


# .. Model perceptions of carbon pricing on gasoline costs ####
fit5a <- lm(inc_gas_perceived_num ~ conservative + 
              income_num_mid +
              rural +
              familiar_bills_3 +
              vehicle_num + drive + km_driven_num +
              gasprice_change_perceived_num, 
            data = sample)
summary(fit5a)
nobs(fit5a)

fit5b <- lm(inc_gas_perceived_num ~ conservative + 
              income_num_mid +
              rural +
              familiar_bills_3 +
              vehicle_num + drive + km_driven_num +
              bill_diesel_num +
              gasprice_change_perceived_num, 
            data = sample)
summary(fit5b)
nobs(fit5b)

# With interactions
fit5c <- lm(inc_gas_perceived_num ~ conservative + 
              rural +
              income_num_mid +
              familiar_bills_3 +
              vehicle_num + drive + km_driven_num +
              drive * km_driven_num +
              bill_diesel_num +
              gasprice_change_perceived_num, 
            data = sample)
summary(fit5c)
nobs(fit5c)

fit5d <- lm(inc_gas_perceived_num ~ conservative + 
              rural +
              income_num_mid +
              familiar_bills_3 +
              vehicle_num + drive + km_driven_num +
              bill_diesel_num +
              conservative * bill_diesel_num +
              gasprice_change_perceived_num, 
            data = sample)
summary(fit5d)
nobs(fit5d)

stargazer(fit5a, fit5b, fit5c, fit5d, 
          type = "text",
          out = here("output", "tables", "perceived_gas_costs.txt"))
cat("Table written: output/tables/perceived_gas_costs.txt\n")   # [fix 2]
AIC(fit5a, fit5b, fit5c, fit5d)
# fit5d is marginally better

sample_complete <- sample %>%
  select(c(inc_gas_perceived_num,
           conservative,
           rural,
           income_num_mid,
           familiar_bills_3,
           vehicle_num,
           drive,
           km_driven_num,
           bill_diesel_num,
           gasprice_change_perceived_num)) %>%
  drop_na

# Perform F-test to compare nested models
fit5a_complete <- update(fit5a, data = sample_complete)
anova(fit5a_complete, fit5d)
# Reject the null hypothesis that the model can be reduced to fit5a


# .. Model perceptions of carbon pricing on heating costs ####
fit6a <- lm(inc_heat_perceived_num ~ conservative + 
              income_num_mid +
              familiar_bills_3 +
              owner + home_size_num +
              fossil_home +
              bill_elec_num, 
            data = sample)
summary(fit6a)
nobs(fit6a)

# With interactions
fit6b <- lm(inc_heat_perceived_num ~ conservative + 
              income_num_mid +
              familiar_bills_3 +
              owner + home_size_num +
              fossil_home +
              home_size_num * fossil_home +
              bill_elec_num, 
            data = sample)
summary(fit6b)
nobs(fit6b)

AIC(fit6a, fit6b)
# fit6a is marginally better
anova(fit6a, fit6b)
# Fail to reject the null hypothesis that the full model can be reduced to fit6a

stargazer(fit6a, fit6b, 
          type = "text",
          out = here("output", "tables", "perceived_heating_costs.txt"))
cat("Table written: output/tables/perceived_heating_costs.txt\n")   # [fix 2]


# .. Model perceptions of carbon pricing on overall costs ####
fit7a <- lm(inc_overall_perceived_num ~ conservative +
              income_num_mid +
              familiar_bills_3 +
              vehicle_num + drive + km_driven_num +
              rural +
              bill_diesel_num +
              gasprice_change_perceived_num +
              owner + home_size_num +
              fossil_home +
              bill_elec_num, 
            data = sample)
summary(fit7a)
nobs(fit7a)

# With interactions
fit7b <- lm(inc_overall_perceived_num ~ conservative +
              income_num_mid +
              familiar_bills_3 +
              vehicle_num + drive + km_driven_num +
              drive * km_driven_num +
              rural +
              bill_diesel_num +
              gasprice_change_perceived_num +
              owner + home_size_num +
              fossil_home +
              home_size_num * fossil_home +
              bill_elec_num, 
            data = sample)
summary(fit7b)
nobs(fit7b)

AIC(fit7a, fit7b)
# fit7a is marginally better
anova(fit7a, fit7b)
# Fail to reject the null hypothesis that the model can be reduced to fit6a

stargazer(fit5d, fit6a, fit7a,
          type = "text",
          out = here("output", "tables", "perceived_overall_costs.txt"))
cat("Table written: output/tables/perceived_overall_costs.txt\n")   # [fix 2]

stargazer(fit5d,
          fit6a,
          fit7a,
          type = "latex", style = "ajps",
          title = "Determinants of the perceptions of the costs of carbon pricing",
          dep.var.labels = c("Gasoline costs", "Heating costs", "Overall costs"),
          covariate.labels = c("Conservative (dummy)",
                               "Rural (dummy)",
                               "Household income",
                               "Household bills: Somewhat familiar", "Household bills: Very familiar",
                               "Number of vehicles owned",
                               "Drives to work (dummy)",
                               "Yearly kilometers driven",
                               "Monthly gasoline/diesel bill",
                               "Perceived inc. in gas prices (cents/liter)",
                               "Conservative * Monthly diesel bill",
                               "Home owner (dummy)",
                               "Home size (square ft.)",
                               "Home heating is fossil fuels (dummy)",
                               "Monthly electricity bill"),
                               # model.numbers = FALSE,
          # multicolumn = FALSE,
          keep.stat = c("n", "adj.rsq"),
          out = here("output", "tables", "SI_cost_perceptions.tex"))  # SI Appendix B table
cat("SI Table S1 written: output/tables/SI_cost_perceptions.tex\n")   # [fix 2]





# Save the fitted models and the analysis sample for the robustness script
saveRDS(list(fit0a = fit0a, fit1c = fit1c, fit3a = fit3a, fit4a = fit4a,
             sample = sample, wave7IDs = wave7IDs),
        file = here("data", "derived", "models.rds"))
cat("Fitted models written: data/derived/models.rds\n")   # [fix 2]
