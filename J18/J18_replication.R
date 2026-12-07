# =============================================================================
# Replication script for Mildenberger, M., Howe, P. D. and Miljanich, C. (2019).
# "Households with solar installations are ideologically diverse and more
# politically active than their neighbours." Nature Energy 4: 1033-1039.
#
# This is the posted R replication script, solar_replication.R, complete and in its
# original order, with only the changes listed below, made so that it runs from start
# to finish on any computer. No model, sample, variable definition or plotted quantity
# has been changed. Each change is tagged "# [fix N]" beside the changed line, with the
# posted line quoted.
#   [fix 1]  The two data files, named in comments only in the posted script, are loaded from data_dir (default: this script's folder).
#   [fix 2]  quartz() exists only on a Mac; a stand-in opens an off-screen device of the same size.
#   [fix 3]  Figures were drawn on screen only; each is also written to figures/, named by its figure number.
#   [fix 4]  stargazer 5.2.3 stops ("the condition has length > 1") when given a long subsetting expression;
#            each descriptive subset is assigned to an object first and the same call is made on it.
#   [fix 5]  t.test(y ~ type, paired = TRUE) is refused by R 4.4 and later; paired_t() makes the pairing
#            the formula method made (control and solar values matched by row order) and runs t.test(x, y, paired = TRUE).
#   [fix 6]  library(MuMIn) is switched off: no line uses it, and the script stops where it is not installed.
#   [fix 7]  The posted script defines type.num on hhdata and fits the model on hhdata.matches, where it does
#            not exist; the same definition is added for hhdata.matches. The model line itself is unchanged.
#   [fix 8]  Added lines report each figure written and print the tests and figure estimates the script computes.
#
# To run: put this script in a folder holding the posted files hhdata.Rda and
# hhdata.matches.Rda, then run   Rscript J18_replication.R   (from that folder, or from
# anywhere with the script's full path). It prints Table 1 descriptives (LaTeX), the
# paired t-tests and KS test, and the estimates behind Figures 2b, 4, 5 and 6, and writes
# Figures 2a, 2b, 4, 5 and 6 (.pdf) to figures/, which it creates.
#
# What it does not produce. As the posted ReadMe states, addresses, census tract, ZIP code
# and county were removed, so Figures 1 and 3 cannot be produced. The posted files do not
# include the county identifier that the paper's Table 2 uses, so the regression block's
# output (state fixed effects, as posted) is not Table 2.
#
# Checked with R 4.5.1 and data.table 1.17.8, ggplot2 4.0.1, stargazer 5.2.3 and
# arm 1.14.4, on 7 December 2026.
# =============================================================================

# [fix 1] where the posted files are: the folder holding this script, found from
# the Rscript command line (or from source()); otherwise the working folder.
data_dir <- local({
  a <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  f <- if (length(a)) sub("^--file=", "", a[1]) else tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(f) && nzchar(f)) dirname(normalizePath(f)) else getwd()
})
fig_dir <- file.path(data_dir, "figures")   # [fix 3] where the figures are written
dir.create(fig_dir, showWarnings = FALSE)

# [fix 2] portable stand-in for the Mac-only graphics window: an off-screen
# device of the requested size that keeps a record of what is drawn.
quartz <- function(width = 7, height = 7, ...) {
  grDevices::pdf(file = NULL, width = width, height = height)
  grDevices::dev.control("enable")
}

# [fix 3] copy the current figure to a pdf in fig_dir, at the size of the window it was drawn in.
save_copy <- function(file) {
  from <- grDevices::dev.cur()
  dn <- grDevices::dev.size("in")
  grDevices::dev.copy(device = grDevices::pdf, file = file.path(fig_dir, file), width = dn[1], height = dn[2])
  grDevices::dev.off()
  grDevices::dev.set(from)
  cat(file, "written\n")   # [fix 8]
  invisible(NULL)
}

# [fix 5] the pairing t.test(y ~ type, paired = TRUE) made before R 4.4: values of y for
# the first level of type (control) and the second (solar), matched by row order.
paired_t <- function(y, data) {
  g <- levels(data$type)
  x1 <- data[[y]][data$type == g[1]]
  x2 <- data[[y]][data$type == g[2]]
  r <- t.test(x1, x2, paired = TRUE)
  r$data.name <- paste0(y, ": ", g[1], " minus ", g[2], ", paired by row order")
  r
}

####
# Replication code for "Households with solar installations are ideologically diverse and more politically active than their neighbors"
# Mildenberger, Matto; Howe, Peter D.; Miljanich, Chris
# Accepted October 2019, Nature Energy
#### 

library(data.table)
library(ggplot2)
library(stargazer)

# Load "hhdata.Rda" (file contains all solar and control households, including those with missing targetsmart data)
# Load "hhdata.matches.Rda" (file contains only matched pairs of households where both have targetsmart data)
load(file.path(data_dir, "hhdata.Rda"))           # [fix 1] added: the posted script names this file in a comment only
load(file.path(data_dir, "hhdata.matches.Rda"))   # [fix 1] added: the posted script names this file in a comment only

#descriptives for all adopters
desc.all.solar <- hhdata[hhdata$type=="solar",c(4,7,8,21,17,18,19,24,20,9,10,11,12,16,15)]   # [fix 4] added
cat("\nTable 1 descriptives, all solar households (hhdata)\n")   # [fix 8]
stargazer(desc.all.solar, summary.stat=c("n", "mean", "sd", "min", "max"), type="latex", header=FALSE)   # [fix 4] posted script: stargazer(hhdata[hhdata$type=="solar",c(4,7,8,21,17,18,19,24,20,9,10,11,12,16,15)], summary.stat=c("n", "mean", "sd", "min", "max"), type="latex", header=FALSE)
#descriptives for all matched controls
desc.all.control <- hhdata[hhdata$type=="control",c(4,7,8,21,17,18,19,24,20,9,10,11,12,16,15)]   # [fix 4] added
cat("\nTable 1 descriptives, all control households (hhdata)\n")   # [fix 8]
stargazer(desc.all.control, summary.stat=c("n", "mean", "sd", "min", "max"), type="latex", header=FALSE)   # [fix 4] posted script: stargazer(hhdata[hhdata$type=="control",c(4,7,8,21,17,18,19,24,20,9,10,11,12,16,15)], summary.stat=c("n", "mean", "sd", "min", "max"), type="latex", header=FALSE)

#descriptives by quintile
scores.bystrat.type <- hhdata[ , .(.N, mean(tsmart_partisan_score_hhmean, na.rm=TRUE), mean(dem.prop, na.rm=TRUE), mean(rep.prop, na.rm=TRUE), mean(voteg.prop, na.rm=TRUE), mean(votep.prop, na.rm=TRUE)),keyby=.(strat, type)]
names(scores.bystrat.type) <- c("Solar density quintile", "Type", "N", "Partisan score mean", "Prop. Dem.", "Prop. Rep.", "Vote general", "Vote primary")
cat("\nDescriptives by solar density quintile and household type\n")   # [fix 8]
stargazer(scores.bystrat.type, summary=FALSE, header=FALSE,type="latex")

#number of individuals in each group
cat("\nNumber of individuals, solar and control households (hhdata.matches)\n")   # [fix 8]
sum(hhdata.matches$n.hh[hhdata.matches$type=="solar"])
sum(hhdata.matches$n.hh[hhdata.matches$type=="control"])

## Descriptives for matched file
#descriptives for adopters
desc.matched.solar <- hhdata.matches[hhdata.matches$type=="solar",c(4,7,8,21,17,18,19,24,20,9,10,11,12,16,15)]   # [fix 4] added
cat("\nTable 1 descriptives, matched solar households (hhdata.matches)\n")   # [fix 8]
stargazer(desc.matched.solar, summary.stat=c("n", "mean", "sd", "min", "max"), type="latex", header=FALSE)   # [fix 4] posted script: stargazer(hhdata.matches[hhdata.matches$type=="solar",c(4,7,8,21,17,18,19,24,20,9,10,11,12,16,15)], summary.stat=c("n", "mean", "sd", "min", "max"), type="latex", header=FALSE)
#descriptives for matched controls
desc.matched.control <- hhdata.matches[hhdata.matches$type=="control",c(4,7,8,21,17,18,19,24,20,9,10,11,12,16,15)]   # [fix 4] added
cat("\nTable 1 descriptives, matched control households (hhdata.matches)\n")   # [fix 8]
stargazer(desc.matched.control, summary.stat=c("n", "mean", "sd", "min", "max"), type="latex", header=FALSE)   # [fix 4] posted script: stargazer(hhdata.matches[hhdata.matches$type=="control",c(4,7,8,21,17,18,19,24,20,9,10,11,12,16,15)], summary.stat=c("n", "mean", "sd", "min", "max"), type="latex", header=FALSE)

###
# Created separate paired dataset with only pairs where party registration data are available for both
###
list.s <- hhdata.matches$matchid[is.na(hhdata.matches$dem.prop)==FALSE & hhdata.matches$type=="solar"]
list.c <- hhdata.matches$matchid[is.na(hhdata.matches$dem.prop)==FALSE & hhdata.matches$type=="control"]
hhdata.matches.party <- hhdata.matches[hhdata.matches$matchid %in% list.s,]
hhdata.matches.party <- hhdata.matches.party[hhdata.matches.party$matchid %in% list.c,]

#### 
#tests and figures
####

### Figure 2a in paper
quartz(width=4, height=4) 
p <- ggplot(data=hhdata.matches, aes(x=tsmart_partisan_score_hhmean)) + geom_line(stat="density",aes(color=type)) + theme_bw() + scale_color_brewer(palette="Dark2", name="Household\ntype") + xlab("Partisan score") + scale_x_continuous(breaks=c(0,30,70,100), labels=c("Strong\nRep.", "Lean\nRep.", "Lean\nDem.", "Strong\nDem.")) + theme(panel.grid=element_blank(), legend.position="bottom")
p
save_copy("Figure2a.pdf")   # [fix 3] added: the posted script drew this figure on screen only

ks <- ks.test(hhdata.matches$tsmart_partisan_score_hhmean[hhdata.matches$type=="solar"], hhdata.matches$tsmart_partisan_score_hhmean[hhdata.matches$type=="control"])
cat("\nFigure 2a: KS test and paired t-test, partisan score\n")   # [fix 8]
print(ks)   # [fix 8]
tt <- paired_t("tsmart_partisan_score_hhmean", data=hhdata.matches)   # [fix 5] posted script: tt <- t.test(tsmart_partisan_score_hhmean ~ type, na.rm=TRUE, data=hhdata.matches, paired=TRUE)
print(tt)   # [fix 8]



### Figure 2b in paper (party reg)
## combined party registration
temp <- hhdata.matches.party[,.(mean(rep.prop, na.rm=TRUE), sd(rep.prop, na.rm=TRUE)/sqrt(.N), mean(rep.prop, na.rm=TRUE)-2*(sd(rep.prop, na.rm=TRUE)/sqrt(.N)), mean(rep.prop, na.rm=TRUE)+2*(sd(rep.prop, na.rm=TRUE)/sqrt(.N))), by=.(type)]
names(temp) <- c("type", "mean", "se", "lower", "upper")
temp$party <- "Republican"
temp2 <- hhdata.matches.party[,.(mean(dem.prop, na.rm=TRUE), sd(dem.prop, na.rm=TRUE)/sqrt(.N), mean(dem.prop, na.rm=TRUE)-2*(sd(dem.prop, na.rm=TRUE)/sqrt(.N)), mean(dem.prop, na.rm=TRUE)+2*(sd(dem.prop, na.rm=TRUE)/sqrt(.N))), by=.(type)]
names(temp2) <- c("type", "mean", "se", "lower", "upper")
temp2$party <- "Democratic"
temp3 <- hhdata.matches.party[,.(mean(unaff.prop, na.rm=TRUE), sd(unaff.prop, na.rm=TRUE)/sqrt(.N), mean(unaff.prop, na.rm=TRUE)-2*(sd(unaff.prop, na.rm=TRUE)/sqrt(.N)), mean(unaff.prop, na.rm=TRUE)+2*(sd(unaff.prop, na.rm=TRUE)/sqrt(.N))), by=.(type)]
names(temp3) <- c("type", "mean", "se", "lower", "upper")
temp3$party <- "Unaffiliated/\nno party"
temp <- rbind(temp,temp2,temp3)
cat("\nFigure 2b estimates: mean, SE and mean +/- 2 SE by household type\n")   # [fix 8]
print(temp)   # [fix 8]

quartz(width=5, height=3)
p <- ggplot(data=temp, aes(y=mean, x=type)) + geom_point(aes(color=type)) + theme_bw() + geom_errorbar(aes(ymax=upper, ymin=lower, color=type), width=.2, size=.2) + scale_color_brewer(palette="Dark2", name="Household\ntype") + ylab("Proportion \nby party registration") + facet_wrap(~party) + ylim(0,.48) + xlab("Household type") + theme(panel.grid=element_blank())
p
save_copy("Figure2b.pdf")   # [fix 3] added: the posted script drew this figure on screen only



### Figure 5, party registration by solar density stratum
temp <- hhdata.matches.party[,.(mean(rep.prop, na.rm=TRUE), sd(rep.prop, na.rm=TRUE)/sqrt(.N), mean(rep.prop, na.rm=TRUE)-2*(sd(rep.prop, na.rm=TRUE)/sqrt(.N)), mean(rep.prop, na.rm=TRUE)+2*(sd(rep.prop, na.rm=TRUE)/sqrt(.N))), by=.(type, strat)]
names(temp) <- c("type", "strat", "mean", "se", "lower", "upper")
temp$party <- "Republican"
temp2 <- hhdata.matches.party[,.(mean(dem.prop, na.rm=TRUE), sd(dem.prop, na.rm=TRUE)/sqrt(.N), mean(dem.prop, na.rm=TRUE)-2*(sd(dem.prop, na.rm=TRUE)/sqrt(.N)), mean(dem.prop, na.rm=TRUE)+2*(sd(dem.prop, na.rm=TRUE)/sqrt(.N))), by=.(type, strat)]
names(temp2) <- c("type", "strat","mean", "se", "lower", "upper")
temp2$party <- "Democratic"
temp3 <- hhdata.matches.party[,.(mean(unaff.prop, na.rm=TRUE), sd(unaff.prop, na.rm=TRUE)/sqrt(.N), mean(unaff.prop, na.rm=TRUE)-2*(sd(unaff.prop, na.rm=TRUE)/sqrt(.N)), mean(unaff.prop, na.rm=TRUE)+2*(sd(unaff.prop, na.rm=TRUE)/sqrt(.N))), by=.(type, strat)]
names(temp3) <- c("type", "strat", "mean", "se", "lower", "upper")
temp3$party <- "Unaffiliated/\nno party"
temp <- rbind(temp,temp2,temp3)
cat("\nFigure 5 estimates: mean, SE and mean +/- 2 SE by household type and quintile\n")   # [fix 8]
print(temp)   # [fix 8]

quartz(width=6, height=3)
p <- ggplot(data=temp, aes(y=mean, x=strat, group=type)) + geom_point(aes(color=type), position=position_dodge(width=0.5)) + theme_bw() + geom_errorbar(aes(ymax=upper, ymin=lower, color=type), width=.2, size=.2, position=position_dodge(width=0.5)) + scale_color_brewer(palette="Dark2", name="Household\ntype") + ylab("Proportion \nby party registration") + facet_wrap(~party) + ylim(0,.75) + xlab("Quintile of census tracts by density of solar installations") + theme(panel.grid=element_blank())
p
save_copy("Figure5.pdf")   # [fix 3] added: the posted script drew this figure on screen only



### Figure 4 in paper (voting behavior)
#voting history (combined)
temp <- hhdata.matches[,.(mean(voteg.prop, na.rm=TRUE), sd(voteg.prop, na.rm=TRUE)/sqrt(.N), mean(voteg.prop, na.rm=TRUE)-2*(sd(voteg.prop, na.rm=TRUE)/sqrt(.N)), mean(voteg.prop, na.rm=TRUE)+2*(sd(voteg.prop, na.rm=TRUE)/sqrt(.N))), by=.(type)]
names(temp) <- c("type", "mean", "se", "lower", "upper")
temp$election <- "General"
temp2 <- hhdata.matches[,.(mean(votep.prop, na.rm=TRUE), sd(votep.prop, na.rm=TRUE)/sqrt(.N), mean(votep.prop, na.rm=TRUE)-2*(sd(votep.prop, na.rm=TRUE)/sqrt(.N)), mean(votep.prop, na.rm=TRUE)+2*(sd(votep.prop, na.rm=TRUE)/sqrt(.N))), by=.(type)]
names(temp2) <- c("type", "mean", "se", "lower", "upper")
temp2$election <- "Primary"
temp3 <- hhdata.matches[,.(mean(votem.prop, na.rm=TRUE), sd(votem.prop, na.rm=TRUE)/sqrt(.N), mean(votem.prop, na.rm=TRUE)-2*(sd(votem.prop, na.rm=TRUE)/sqrt(.N)), mean(votem.prop, na.rm=TRUE)+2*(sd(votem.prop, na.rm=TRUE)/sqrt(.N))), by=.(type)]
names(temp3) <- c("type", "mean", "se", "lower", "upper")
temp3$election <- "Municipal"
temp <- rbind(temp,temp2,temp3)
cat("\nFigure 4 estimates: mean, SE and mean +/- 2 SE by household type\n")   # [fix 8]
print(temp)   # [fix 8]

quartz(width=5, height=3)
p <- ggplot(data=temp, aes(y=mean, x=type)) + geom_point(aes(color=type)) + theme_bw() + geom_errorbar(aes(ymax=upper, ymin=lower, color=type), width=.2, size=.2) + scale_color_brewer(palette="Dark2", name="Household\ntype") + ylab("Proportion voted\nin any election (2008-2017)") + facet_wrap(~election) + ylim(0,max(temp$upper)+.025) + xlab("Household type") + theme(panel.grid=element_blank())
p
save_copy("Figure4.pdf")   # [fix 3] added: the posted script drew this figure on screen only

#voting behavior tests
cat("\nFigure 4: paired t-tests, voting in general, primary and municipal elections\n")   # [fix 8]
paired_t("voteg.prop", data=hhdata.matches)   # [fix 5] posted script: t.test(voteg.prop ~ type, na.rm=TRUE, data=hhdata.matches, paired=TRUE)
paired_t("votep.prop", data=hhdata.matches)   # [fix 5] posted script: t.test(votep.prop ~ type, na.rm=TRUE, data=hhdata.matches, paired=TRUE)
paired_t("votem.prop", data=hhdata.matches)   # [fix 5] posted script: t.test(votem.prop ~ type, na.rm=TRUE, data=hhdata.matches, paired=TRUE)



### Figure 6 in paper (voting history by stratum)
temp <- hhdata.matches[,.(mean(voteg.prop, na.rm=TRUE), sd(voteg.prop, na.rm=TRUE)/sqrt(.N), mean(voteg.prop, na.rm=TRUE)-2*(sd(voteg.prop, na.rm=TRUE)/sqrt(.N)), mean(voteg.prop, na.rm=TRUE)+2*(sd(voteg.prop, na.rm=TRUE)/sqrt(.N))), by=.(type, strat)]
names(temp) <- c("type", "strat", "mean", "se", "lower", "upper")
temp$election <- "General"
temp2 <- hhdata.matches[,.(mean(votep.prop, na.rm=TRUE), sd(votep.prop, na.rm=TRUE)/sqrt(.N), mean(votep.prop, na.rm=TRUE)-2*(sd(votep.prop, na.rm=TRUE)/sqrt(.N)), mean(votep.prop, na.rm=TRUE)+2*(sd(votep.prop, na.rm=TRUE)/sqrt(.N))), by=.(type, strat)]
names(temp2) <- c("type", "strat", "mean", "se", "lower", "upper")
temp2$election <- "Primary"
temp3 <- hhdata.matches[,.(mean(votem.prop, na.rm=TRUE), sd(votem.prop, na.rm=TRUE)/sqrt(.N), mean(votem.prop, na.rm=TRUE)-2*(sd(votem.prop, na.rm=TRUE)/sqrt(.N)), mean(votem.prop, na.rm=TRUE)+2*(sd(votem.prop, na.rm=TRUE)/sqrt(.N))), by=.(type, strat)]
names(temp3) <- c("type", "strat","mean", "se", "lower", "upper")
temp3$election <- "Municipal"
temp <- rbind(temp,temp2,temp3)
cat("\nFigure 6 estimates: mean, SE and mean +/- 2 SE by household type and quintile\n")   # [fix 8]
print(temp)   # [fix 8]

quartz(width=6, height=3)
p <- ggplot(data=temp, aes(y=mean, x=strat, group=type)) + geom_point(aes(color=type), position=position_dodge(width=0.5)) + theme_bw() + geom_errorbar(aes(ymax=upper, ymin=lower, color=type), width=.2, size=.2, position=position_dodge(width=0.5)) + scale_color_brewer(palette="Dark2", name="Household\ntype") + ylab("Proportion voted\n (2008-2017)") + facet_wrap(~election) + ylim(0,.9) + xlab("Quintile of census tracts by density of solar installations") + theme(panel.grid=element_blank())
p
save_copy("Figure6.pdf")   # [fix 3] added: the posted script drew this figure on screen only

###


####
# Regressions 
####
# library(MuMIn)   # [fix 6] posted script: library(MuMIn)
library(arm)

## Linear probability model with state fixed effects
hhdata$type.num <- as.numeric(hhdata$type)-1
hhdata.matches$type.num <- as.numeric(hhdata.matches$type)-1   # [fix 7] added: the same definition, for the data the model is fitted on
m.linear <- lm(type.num ~ white.prop + fem.prop + bach.prop + homeown.prop + income_log_hhmean + reg.prop + tsmart_partisan_score_hhmean + voteg.prop + votep.prop + State_name, data=hhdata.matches) #***

cat("\nLinear probability model as posted (state fixed effects, hhdata.matches); not Table 2, which uses county fixed effects\n")   # [fix 8]
stargazer(m.linear, type="text", style="apsr", covariate.labels=c("Prop. White, non-Hispanic", "Prop. female", "Prop. bachelors or higher", "Own home", "Mean HH income (log)", "Prop. registered to vote", "Mean partisan model score", "Prop. voted general election", "Prop. voted primary election"), header=FALSE, dep.var.labels="Household type: solar", star.cutoffs = c(.05, .01, .001),keep=c(1:9))



