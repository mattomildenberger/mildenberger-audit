# =============================================================================
# Replication script for Hertel-Fernandez, A., Mildenberger, M. and Stokes, L. C.
# (2019). "Legislative staff and representation in Congress." American Political
# Science Review 113(1).
#
# This is the posted R replication script, complete and in its original order,
# with only the changes listed below, made so that it runs from start to finish
# on any computer. No model, sample, variable definition or plotted quantity has
# been changed. Each change is tagged "# [fix N]" beside the changed line, with
# the posted line quoted.
#   [fix 1]  Files are read from data_dir (default: this script's folder), not from R's working folder.
#   [fix 2]  The survey file is loaded under its posted name, .RData; the posted script asked for .Rda.
#   [fix 3]  The posted file holds the object "survey"; the line copying it from "survey2" is switched off.
#   [fix 4]  quartz() exists only on a Mac; a stand-in opens an off-screen device of the same size.
#   [fix 5]  dev.copy2eps()/dev.copy2pdf() need a screen; save_copy() writes the same file names to APSRFigures/.
#   [fix 6]  Appendix figures were shown on screen only; each is now also saved, named by its number.
#   [fix 7]  The legend line before Appendix Figure 11 read a plot whose legend had been removed and stopped;
#            it now reads that plot with its legend shown, the party legend Figure 3 uses.
#   [fix 8]  Added lines report each file written and print the Figure 2 and Figure 6 summaries.
#
# To run: put this script in a folder holding the posted files replication_anonymized.RData
# and stackedreplicationdata.dta, then run   Rscript J15_replication.R   (from that folder,
# or from anywhere with the script's full path; use Rscript, not source(), because the
# figures are drawn by printing). It writes Figures 2 to 7 (.eps and .pdf) and Appendix
# Figures 1-6 and 9-11 (.pdf) to APSRFigures/, which it creates.
#
# What it does not do. As the posted ReadMe states, some variables in the posted data are
# not identical to those used for the paper, so some values will differ slightly from the
# printed ones. Figure 1 and Appendix Table 1 cannot be produced from the posted files. The
# two survey experiments, the appendix tables and Appendix Figures 7 and 8 are estimated in
# the Stata files posted alongside, which this script does not replace.
#
# Checked with R 4.5.1 and foreign 0.8.90, readstata13 0.11.0, plyr 1.8.9, ggplot2 4.0.1,
# grid and gridExtra 2.3, on 7 December 2026.
# =============================================================================

# [fix 1] where the posted files are: the folder holding this script, found from
# the Rscript command line (or from source()); otherwise the working folder.
data_dir <- local({
  a <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  f <- if (length(a)) sub("^--file=", "", a[1]) else tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(f) && nzchar(f)) dirname(normalizePath(f)) else getwd()
})
fig_dir <- file.path(data_dir, "APSRFigures")   # [fix 5] where the figures are written
dir.create(fig_dir, showWarnings = FALSE)

# [fix 4] portable stand-in for the Mac-only graphics window: an off-screen
# device of the requested size that keeps a record of what is drawn, so that
# save_copy() can copy it to a file.
quartz <- function(width = 7, height = 7, ...) {
  grDevices::pdf(file = NULL, width = width, height = height)
  grDevices::dev.control("enable")
}

# [fix 5] [fix 6] copy the current figure to a file in fig_dir, at the size of
# the window it was drawn in, the way dev.copy2eps() and dev.copy2pdf() do.
save_copy <- function(file) {
  from <- grDevices::dev.cur()
  dn <- grDevices::dev.size("in")
  if (grepl("\\.eps$", file)) {
    grDevices::dev.copy(device = grDevices::postscript, file = file.path(fig_dir, file),
                        width = dn[1], height = dn[2], onefile = FALSE,
                        horizontal = FALSE, paper = "special")
  } else {
    grDevices::dev.copy(device = grDevices::pdf, file = file.path(fig_dir, file),
                        width = dn[1], height = dn[2])
  }
  grDevices::dev.off()
  grDevices::dev.set(from)
  cat(file, "written\n")   # [fix 8]
  invisible(NULL)
}

# load data

library(foreign)
library(readstata13)
library(plyr)
library(ggplot2)
library(grid)
library(gridExtra)


load(file.path(data_dir, "replication_anonymized.RData"))   # [fix 1] [fix 2] posted script: load("replication_anonymized.Rda")
# survey <- survey2   # [fix 3] posted script: survey <- survey2

#### SUPPORT FUNCTIONS ####

## Summary Function for Figures ##

summarySE <- function(data=NULL, measurevar, groupvars=NULL, na.rm=FALSE,
                      conf.interval=.95, .drop=TRUE) {
  require(plyr)
  
  # New version of length which can handle NA's: if na.rm==T, don't count them
  length2 <- function (x, na.rm=FALSE) {
    if (na.rm) sum(!is.na(x))
    else       length(x)
  }
  
  # This does the summary. For each group's data frame, return a vector with
  # N, mean, and sd
  datac <- ddply(data, groupvars, .drop=.drop,
                 .fun = function(xx, col) {
                   c(N    = length2(xx[[col]], na.rm=na.rm),
                     mean = mean   (xx[[col]], na.rm=na.rm),
                     sd   = sd     (xx[[col]], na.rm=na.rm)
                   )
                 },
                 measurevar
  )
  
  # Rename the "mean" column    
  datac <- plyr::rename(datac, c("mean" = measurevar))
  
  datac$se <- datac$sd / sqrt(datac$N)  # Calculate standard error of the mean
  
  # Confidence interval multiplier for standard error
  # Calculate t-statistic for confidence interval: 
  # e.g., if conf.interval is .95, use .975 (above/below), and use df=N-1
  ciMult <- qt(conf.interval/2 + .5, datac$N-1)
  datac$ci <- datac$se * ciMult
  
  return(datac)
}

## Legend Extract Function for Figures ##

g_legend<-function(a.gplot){
  tmp <- ggplot_gtable(ggplot_build(a.gplot))
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box")
  legend <- tmp$grobs[[leg]]
  return(legend)}


binconvert <- function(data, varnames, varlabel){
  for(i in 1:length(varnames)){
    temp.summary <- summarySE(data, measurevar=varnames[i], groupvars=c("party.f"), na.rm=TRUE)[1:2, 1:3]
    temp.summary$Source <- varlabel[i]
    names(temp.summary)[names(temp.summary)==varnames[i]] <- "groupingvariable"
    bin_add <- join(bin_add, temp.summary, type="full") 
    remove(temp.summary)
  }
  return(bin_add)
}



#### FIGURE 1. ####
# Balance Between Survey Respondents and Overall Population of Staffers (with 95% Confidence Intervals).

# Replication code given in supplemental STATA script "Figure1.do".


#### FIGURE 2. ####
#Considerations Staffers Reported as Extremely or Very Important in Shaping Ad- vice to Their Members, by Staffer Party.

influence.vector <- c("influence_gao_bin", "influence_crs_bin", "influence_consts_bin", "influence_wholecon_bin",
                      "influence_partylead_bin","influence_biz_bin","influence_unions_bin","influence_thinktank_bin",
                      "influence_primaryopp_bin","influence_reelect_bin","influence_commconst_bin")
influence.label <- c("GAO", "CRS", "Public opinion of constituents", "Public opinion of country",
                     "Party leaders","Businesses","Unions","Think tanks",
                     "Concerns about primary opponents","Concerns about re-election","Communication from constituents")



cbo_bin <- summarySE(survey, measurevar=c("influence_cbo_bin"), groupvars=c("party.f"), na.rm=TRUE)[1:2, 1:3]
cbo_bin$Source <- "CBO"
names(cbo_bin)[names(cbo_bin)=="influence_cbo_bin"] <- "groupingvariable"
bin_add <- cbo_bin

influence_summary <- binconvert(data=survey, varnames=influence.vector, varlabel=influence.label)

quartz(width=7, height=5.5)

ggplot(data=influence_summary, aes(x=reorder(Source, groupingvariable), y=groupingvariable, width=0.60))+
  geom_bar(stat="identity", position="dodge", aes(fill=party.f))+
  scale_fill_manual(values=c("#F75D59", "#5CB3FF"),guide = guide_legend(reverse=TRUE)) +
  theme_bw()+
  theme(panel.border = element_blank())+
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  xlab("") +
  ylab("% staffers reporting item as important consideration") + 
  coord_flip () + # note this means xlab and ylab are also flipped 
  scale_y_continuous(expand = c(0,0),  limits=c(0, 0.90), breaks=c(0, 0.25, 0.5, 0.75),
                     labels=c("0", "25", "50", "75"))

save_copy("Figure2.eps")   # [fix 5] posted script: dev.copy2eps(file="APSRFigures/Figure2.eps")
save_copy("Figure2.pdf")   # [fix 5] posted script: dev.copy2pdf(file="APSRFigures/Figure2.pdf")
cat("\nFigure 2: share of staffers rating each consideration important, by party\n")   # [fix 8]
print(influence_summary)   # [fix 8]


#### FIGURE 3. ####
#Comparing Staffer Perceptions of Constituent Preferences to True District-Level Preferences, by Issue Area.
co2compare.loess <- ggplot(survey, aes(districtrep_co2, co2limits, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("CARBON REG.") +
  xlab("") +
  ylab("")+
  theme_bw()+
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="loess", se=FALSE, size=0.50)+
  geom_smooth(method="loess", se=FALSE, inherit.aes=F, aes(districtrep_co2, co2limits), color="black", size=0.50) + 
  #theme(legend.position="none") + 
  geom_abline(intercept = 0, slope = 1, linetype="dashed")+
  coord_cartesian(ylim = c(0,100))+
  scale_x_continuous(expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0))+
  theme(aspect.ratio=1)


ACAcompare.loess <- ggplot(survey, aes(districtrep_repealaca, repealaca, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("REPEAL ACA") +
  xlab("") +
  ylab("")+
  theme_bw()+
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="loess", se=FALSE, size=0.50)+
  geom_smooth(method="loess", se=FALSE, inherit.aes=F, aes(districtrep_repealaca, repealaca), color="black", size=0.50) + 
  theme(legend.position="none") +
  geom_abline(intercept = 0, slope = 1, linetype="dashed")+
  coord_cartesian(ylim = c(0,100)) +
  scale_x_continuous(expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0))+
  theme(aspect.ratio=1)


guncompare.loess <- ggplot(survey, aes(districtrep_gunreg, gunchecks, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("GUN SALES CHECK") +
  xlab("") +
  ylab("")+
  theme_bw()+
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="loess", se=FALSE, size=0.50)+
  geom_smooth(method="loess", se=FALSE, inherit.aes=F, aes(districtrep_gunreg, gunchecks), color="black", size=0.50) + 
  theme(legend.position="none") +
  geom_abline(intercept = 0, slope = 1, linetype="dashed")+
  coord_cartesian(ylim = c(0,100)) +
  scale_x_continuous(expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0))+
  theme(aspect.ratio=1)

minwagecompare.loess <- ggplot(survey, aes(districtrep_minwage12, minwage, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("$12 MINWAGE") +
  xlab("") +
  ylab("")+
  theme_bw()+
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="loess", se=FALSE, size=0.50)+
  geom_smooth(method="loess", se=FALSE, inherit.aes=F, aes(districtrep_minwage12, minwage), color="black", size=0.50) + 
  theme(legend.position="none") +
  geom_abline(intercept = 0, slope = 1, linetype="dashed")+
  coord_cartesian(ylim = c(0,100)) +
  scale_x_continuous(expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0))+
  theme(aspect.ratio=1)


infracompare.loess <- ggplot(survey, aes(districtrep_infra, infra, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("INFRASTRUCTURE") +
  xlab("") +
  ylab("")+
  theme_bw()+
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="loess", se=FALSE, size=0.50)+
  geom_smooth(method="loess", se=FALSE, inherit.aes=F, aes(districtrep_infra, infra), color="black", size=0.50) + 
  theme(legend.position="none") +
  geom_abline(intercept = 0, slope = 1, linetype="dashed")+
  coord_cartesian(ylim = c(0,100)) +
  scale_x_continuous(expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0))+
  theme(aspect.ratio=1)

partylegend <- g_legend(co2compare.loess)
co2compare.loess <- co2compare.loess + theme(legend.position="none")

quartz(width=8.25, height=6.5)

grid.arrange(arrangeGrob(co2compare.loess, ACAcompare.loess, guncompare.loess, 
                         minwagecompare.loess, infracompare.loess, nrow=2),
             left=textGrob("True district support", rot = 90, vjust = 1),
             bottom=textGrob("Staffer estimates", vjust = 1),partylegend,heights=c(20, 1))

save_copy("Figure3.eps")   # [fix 5] posted script: dev.copy2eps(file="APSRFigures/Figure3.eps")
save_copy("Figure3.pdf")   # [fix 5] posted script: dev.copy2pdf(file="APSRFigures/Figure3.pdf")


#### FIGURE 4. ####
#Staffer Perceptions of Constituent Preferences Against Distribution of Co-Partisan Constituent Preferences.

quartz(width=7, height=5.5)


ggplot(survey, aes(districtrep_co2, partisanvotes, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("CARBON REG.") +
  xlab("Staffer Estimates of District Opinion") +
  ylab("Partisan Voter Beliefs in Staffers' State or District")+
  theme_bw()+
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="loess", se=FALSE, size=0.50)+
  geom_smooth(method="loess", se=FALSE, inherit.aes=F, aes(districtrep_co2, co2limits), color="black", size=0.50) + 
  #theme(legend.position="none") + 
  geom_abline(intercept = 0, slope = 1, linetype="dashed")+
  coord_cartesian(ylim = c(0,100))+
  scale_x_continuous(expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0))+
  theme(aspect.ratio=1)+theme(plot.title = element_text(hjust = 0.5))

save_copy("Figure4.eps")   # [fix 5] posted script: dev.copy2eps(file="APSRFigures/Figure4.eps")
save_copy("Figure4.pdf")   # [fix 5] posted script: dev.copy2pdf(file="APSRFigures/Figure4.pdf")

#### FIGURE 5. ####
# Staffer Misperceptions of Constituent Preferences and Estimated Margin of Victory in Next Election, by Issue Area.
electoralCO2 <- ggplot(survey, aes(marginreelect_r,co2_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("CARBON REG.") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0,100) +
  geom_smooth(method="lm", se=FALSE, size=0.50) +
  theme(legend.position="none") 

electoralACA <- ggplot(survey, aes(marginreelect_r,aca_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("REPEAL ACA") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0,100) +
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

electoralGUN <- ggplot(survey, aes(marginreelect_r,gun_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("GUN SALES CHECK") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0,100) +
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

electoralMINWAGE <- ggplot(survey, aes(marginreelect_r,minwage_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("$12 MIN WAGE") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0,100) +
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

electoralINFRA <- ggplot(survey, aes(marginreelect_r,infra_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("INFRASTRUCTURE") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0,100) +
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

quartz(width=8.25, height=7)

grid.arrange(arrangeGrob(electoralACA,electoralCO2,  electoralGUN, electoralMINWAGE, electoralINFRA, nrow=2), partylegend,heights=c(10, 1),
             left=textGrob("Staffer estimates - true support", rot = 90, vjust = 1),
             bottom=textGrob("Estimated re-election margin"))


save_copy("Figure5.eps")   # [fix 5] posted script: dev.copy2eps(file="APSRFigures/Figure5.eps")
save_copy("Figure5.pdf")   # [fix 5] posted script: dev.copy2pdf(file="APSRFigures/Figure5.pdf")


#### FIGURE 6. ####
# Staffer Misperceptions of Constituent Preferences and Staffer Personal Opinions, by Issue Area. Lines indicate 95% confidence intervals.
aca_mismatch_sum <- summarySE(data=survey, measurevar=c("aca_mismatch"), groupvars=c("personal_repealaca"), na.rm=TRUE)
aca_mismatch_sum <- aca_mismatch_sum[-3,]
aca_mismatch_sum$personal_repealaca <- as.factor(aca_mismatch_sum$personal_repealaca)
aca_mismatch_sum$personal_repealaca <- revalue(aca_mismatch_sum$personal_repealaca, c("0"="Disagree", "1"="Agree"))

co2_mismatch_sum <- summarySE(data=survey, measurevar=c("co2_mismatch"), groupvars=c("personal_co2"), na.rm=TRUE)
co2_mismatch_sum <- co2_mismatch_sum[-3,]
co2_mismatch_sum$personal_co2 <- as.factor(co2_mismatch_sum$personal_co2)
co2_mismatch_sum$personal_co2 <- revalue(co2_mismatch_sum$personal_co2, c("0"="Disagree", "1"="Agree"))

gun_mismatch_sum <- summarySE(data=survey, measurevar=c("gun_mismatch"), groupvars=c("personal_gunreg"), na.rm=TRUE)
gun_mismatch_sum <- gun_mismatch_sum[-3,]
gun_mismatch_sum$personal_gunreg <- as.factor(gun_mismatch_sum$personal_gunreg)
gun_mismatch_sum$personal_gunreg <- revalue(gun_mismatch_sum$personal_gunreg, c("0"="Disagree", "1"="Agree"))

minwage_mismatch_sum <- summarySE(data=survey, measurevar=c("minwage_mismatch"), groupvars=c("personal_minwage12"), na.rm=TRUE)
minwage_mismatch_sum <- minwage_mismatch_sum[-3,]
minwage_mismatch_sum$personal_minwage12 <- as.factor(minwage_mismatch_sum$personal_minwage12)
minwage_mismatch_sum$personal_minwage12 <- revalue(minwage_mismatch_sum$personal_minwage12, c("0"="Disagree", "1"="Agree"))

infra_mismatch_sum <- summarySE(data=survey, measurevar=c("infra_mismatch"), groupvars=c("personal_infra"), na.rm=TRUE)
infra_mismatch_sum <- infra_mismatch_sum[-3,]
infra_mismatch_sum$personal_infra <- as.factor(infra_mismatch_sum$personal_infra)
infra_mismatch_sum$personal_infra <- revalue(infra_mismatch_sum$personal_infra, c("0"="Disagree", "1"="Agree"))


mismatchACA <- ggplot(aca_mismatch_sum, aes(x=personal_repealaca, y=aca_mismatch)) + 
  #  geom_abline(intercept=mean_happening*100, slope=0)  Do we have true national level from ANES?
  geom_point()+
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  scale_y_continuous(limits=c(-75,25)) +
  ggtitle("ACA REPEAL")+
  ylab("") +
  xlab("") +
  theme_bw()+
  geom_errorbar(aes(ymin=aca_mismatch-ci, ymax=aca_mismatch+ci),
                width=.1,                  
                position=position_dodge(.9))


mismatchGUN <- ggplot(gun_mismatch_sum, aes(x=personal_gunreg, y=gun_mismatch)) + 
  #  geom_abline(intercept=mean_happening*100, slope=0)  Do we have true national level from ANES?
  geom_point()+
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  scale_y_continuous(limits=c(-75,25)) +
  ggtitle("GUN SALES CHECK")+
  ylab("") +
  xlab("") +
  theme_bw()+
  geom_errorbar(aes(ymin=gun_mismatch-ci, ymax=gun_mismatch+ci),
                width=.1,                  
                position=position_dodge(.9))

mismatchCO2 <- ggplot(co2_mismatch_sum, aes(x=personal_co2, y=co2_mismatch)) + 
  #  geom_abline(intercept=mean_happening*100, slope=0)  Do we have true national level from ANES?
  geom_point()+
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  scale_y_continuous(limits=c(-75,25)) +
  ggtitle("CARBON REG.")+
  ylab("") +
  xlab("") +
  theme_bw()+
  geom_errorbar(aes(ymin=co2_mismatch-ci, ymax=co2_mismatch+ci),
                width=.1,                  
                position=position_dodge(.9))

mismatchMINWAGE <- ggplot(minwage_mismatch_sum, aes(x=personal_minwage12, y=minwage_mismatch)) + 
  #  geom_abline(intercept=mean_happening*100, slope=0)  Do we have true national level from ANES?
  geom_point()+
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  scale_y_continuous(limits=c(-75,25)) +
  ggtitle("$12 MIN WAGE")+
  ylab("") +
  xlab("") +
  theme_bw()+
  geom_errorbar(aes(ymin=minwage_mismatch-ci, ymax=minwage_mismatch+ci),
                width=.1,                  
                position=position_dodge(.9))

mismatchINFRA <- ggplot(infra_mismatch_sum, aes(x=personal_infra, y=infra_mismatch)) + 
  #  geom_abline(intercept=mean_happening*100, slope=0)  Do we have true national level from ANES?
  geom_point()+
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  scale_y_continuous(limits=c(-75,25)) +
  ggtitle("INFRASTRUCTURE")+
  ylab("") +
  xlab("") +
  theme_bw()+
  geom_errorbar(aes(ymin=infra_mismatch-ci, ymax=infra_mismatch+ci),
                width=.1,                  
                position=position_dodge(.9))

quartz(width=7.5, height=5)

grid.arrange(arrangeGrob(mismatchCO2,mismatchACA, mismatchGUN,
                         mismatchMINWAGE, mismatchINFRA, nrow=2),
             left=textGrob("Staffer estimates - true support", rot = 90, vjust = 1),
             bottom=textGrob("Staffer Personal Belief"))

save_copy("Figure6.eps")   # [fix 5] posted script: dev.copy2eps(file="APSRFigures/Figure6.eps")
save_copy("Figure6.pdf")   # [fix 5] posted script: dev.copy2pdf(file="APSRFigures/Figure6.pdf")
cat("\nFigure 6: mean staffer estimate minus true support, by staffer personal belief\n")   # [fix 8]
print(co2_mismatch_sum); print(aca_mismatch_sum); print(gun_mismatch_sum)   # [fix 8]
print(minwage_mismatch_sum); print(infra_mismatch_sum)   # [fix 8]

#### FIGURE 7. ####
# Staffer Misperceptions of Constituent Preferences and Interest Group Contact (Self- Reported Reliance on Mass versus Corporate Groups in Top Left Plot; Corporate Campaign Contributions to Staffer’s Member in Top Right Plot; Labor Union Membership in Bottom Left Plot).
survey.stacked <- read.dta13(file.path(data_dir, "stackedreplicationdata.dta"), generate.factors=T)   # [fix 1] posted script: survey.stacked <- read.dta13("stackedreplicationdata.dta", generate.factors=T)

groupNET <- ggplot(survey.stacked, aes(netmasscorp,abs_mismatch_pooled)) + geom_point() +
  ggtitle("") +
  xlab("Mass Group - Corporate Group Contact") +
  ylab("") +
  theme_bw()+
  ylim(0,60) +
  xlim(-4,4) +
  geom_smooth(method="lm", se=FALSE, size=0.50) +
  theme(legend.position="none") 

groupCONTRIBUTIONS <- ggplot(survey.stacked, aes(contribs_pooled,abs_mismatch_pooled)) + geom_point() +
  ggtitle("") +
  xlab("Corporate Contribution Share by Issue") +
  ylab("") +
  theme_bw()+
  ylim(0,60) +
  xlim(-2,6) +
  geom_smooth(method="lm", se=FALSE, size=0.50) +
  theme(legend.position="none") 

groupLABOR<- ggplot(survey.stacked, aes(lm_uniondens,abs_mismatch_pooled)) + geom_point() +
  ggtitle("") +
  xlab("District or State-Level Union Density") +
  ylab("") +
  theme_bw()+
  ylim(0,60) +
  xlim(0,40) +
  geom_smooth(method="lm", se=FALSE, size=0.50) +
  theme(legend.position="none") 

quartz(width=7, height=3)

grid.arrange(arrangeGrob(groupNET, groupCONTRIBUTIONS, ncol=2), 
             left=textGrob("Absolute Staffer-Constituent Mismatch", rot = 90, vjust = 1))

save_copy("Figure7-top.eps")   # [fix 5] posted script: dev.copy2eps(file="APSRFigures/Figure7-top.eps")
save_copy("Figure7-top.pdf")   # [fix 5] posted script: dev.copy2pdf(file="APSRFigures/Figure7-top.pdf")

quartz(width=7, height=3)

grid.arrange(arrangeGrob(groupLABOR, ncol=2), 
             left=textGrob("Absolute Staffer-Constituent Mismatch", rot = 90, vjust = 1))

save_copy("Figure7-bottom.eps")   # [fix 5] posted script: dev.copy2eps(file="APSRFigures/Figure7-bottom.eps")
save_copy("Figure7-bottom.pdf")   # [fix 5] posted script: dev.copy2pdf(file="APSRFigures/Figure7-bottom.pdf")

#### LIST EXPERIMENT RESULTS

# provided in file replicationanalysis.do

#### COMMUNICATION EXPERIMENTAL RESULTS

# provided in file replicationanalysis.do

#### TABLE 1: Staffer Survey Balance Statistics ####

# provided in file replicationanalysis.do


#### FROM THIS POINT, REPLICATION CODE GIVES REPLICATION FOR SUPPLEMENTARY MATERIALS ####

#### APPENDIX FIGURE 1 (APPENDIX D) ####
#  Information Sources Staffers Reported that Other Offices Used to Persuade Own Office, by Party.
### Other Office Persuasion Descriptive Figure
persuasion.vector <- c("persuaded_partyleaders","persuaded_unions","persuaded_biz","persuaded_thinktanks",
                       "persuaded_othermemconst","persuaded_primaryopp","persuaded_reelect","persuaded_wholecont")
persuasion.label <- c("Party leaders","Unions","Businesses","Think tanks",
                      "Other members' constituents","Concerns about primary opponents",
                      "Concerns about re-election","Public opinion of country")

cbo_bin <- summarySE(survey, measurevar=c("persuaded_cbo"), groupvars=c("party.f"), na.rm=TRUE)[1:2, 1:3]
cbo_bin$Source <- "CBO"
names(cbo_bin)[names(cbo_bin)=="persuaded_cbo"] <- "groupingvariable"
bin_add <- cbo_bin

persuasion_summary <- binconvert(data=survey, varnames=persuasion.vector, varlabel=persuasion.label)

quartz(width=7, height=5.5)

ggplot(data=persuasion_summary, aes(x=reorder(Source, groupingvariable), y=groupingvariable,width=0.60,fill=party.f))+
  geom_bar(stat="identity", position="dodge")+
  scale_fill_manual(values=c("#F75D59", "#5CB3FF"), guide = guide_legend(reverse=TRUE)) +
  theme_bw()+
  theme(panel.border = element_blank())+
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  xlab("") +
  ylab("% staffers reporting that other offices mentioned consideration") + 
  coord_flip () + # note this means xlab and ylab are also flipped
  scale_y_continuous(expand = c(0,0),  limits=c(0, 0.90), breaks=c(0, 0.25, 0.5, 0.75),
                     labels=c("0", "25", "50", "75"))
save_copy("AppendixFigure1.pdf")   # [fix 6] added: the posted script drew this figure on screen only


#### APPENDIX FIGURE 2 (APPENDIX G). ####
# Staffer Estimates of National Public Opinion against Personal Support, by Policy Item. Horizontal dashed lines give the nationally representative estimate of the US public’s opinion preferences.
aca_national <- summarySE(data=survey, measurevar=c("nationalrep_repealaca"), groupvars=c("personal_repealaca"), na.rm=TRUE)
aca_national <- aca_national[-3,]
aca_national$personal_repealaca <- as.factor(aca_national$personal_repealaca)
aca_national$personal_repealaca <- revalue(aca_national$personal_repealaca, c("0"="Disagree", "1"="Agree"))

infra_national <- summarySE(data=survey, measurevar=c("nationalrep_infra"), groupvars=c("personal_infra"), na.rm=TRUE)
infra_national <- infra_national[-3,]
infra_national$personal_infra <- as.factor(infra_national$personal_infra)
infra_national$personal_infra <- revalue(infra_national$personal_infra, c("0"="Disagree", "1"="Agree"))


minwage12_national <- summarySE(data=survey, measurevar=c("nationalrep_minwage12"), groupvars=c("personal_minwage12"), na.rm=TRUE)
minwage12_national <- minwage12_national[-3,]
minwage12_national$personal_minwage12 <- as.factor(minwage12_national$personal_minwage12)
minwage12_national$personal_minwage12 <- revalue(minwage12_national$personal_minwage12, c("0"="Disagree", "1"="Agree"))


co2_national <- summarySE(data=survey, measurevar=c("nationalrep_co2"), groupvars=c("personal_co2"), na.rm=TRUE)
co2_national <- co2_national[-3,]
co2_national$personal_co2 <- as.factor(co2_national$personal_co2)
co2_national$personal_co2 <- revalue(co2_national$personal_co2, c("0"="Disagree", "1"="Agree"))


gunreg_national <- summarySE(data=survey, measurevar=c("nationalrep_gunreg"), groupvars=c("personal_gunreg"), na.rm=TRUE)
gunreg_national <- gunreg_national[-3,]
gunreg_national$personal_gunreg <- as.factor(gunreg_national$personal_gunreg)
gunreg_national$personal_gunreg <- revalue(gunreg_national$personal_gunreg, c("0"="Disagree", "1"="Agree"))


natACA <- ggplot(aca_national, aes(x=personal_repealaca, y=nationalrep_repealaca)) + 
  geom_point()+
  scale_y_continuous(limits=c(25,90)) +
  ggtitle("ACA REPEAL")+
  geom_hline(yintercept = 56, linetype="dashed") +
  ylab("") +
  xlab("") +
  theme_bw()+
  geom_errorbar(aes(ymin=nationalrep_repealaca-ci, ymax=nationalrep_repealaca+ci),
                width=.1,                  
                position=position_dodge(.9))

natInfra <- ggplot(infra_national, aes(x=personal_infra, y=nationalrep_infra)) + 
  geom_point()+
  scale_y_continuous(limits=c(25,90)) +
  geom_hline(yintercept = 83, linetype="dashed") +
  ggtitle("INFRASTRUCTURE")+
  ylab("") +
  xlab("") +
  theme_bw()+
  geom_errorbar(aes(ymin=nationalrep_infra-ci, ymax=nationalrep_infra+ci),
                width=.1,                  
                position=position_dodge(.9))

natMinwage <- ggplot(minwage12_national, aes(x=personal_minwage12, y=nationalrep_minwage12)) + 
  geom_point()+
  scale_y_continuous(limits=c(25,90)) +
  ggtitle("$12 MINWAGE")+
  geom_hline(yintercept = 70, linetype="dashed") +
  ylab("") +
  xlab("") +
  theme_bw()+
  geom_errorbar(aes(ymin=nationalrep_minwage12-ci, ymax=nationalrep_minwage12+ci),
                width=.1,                  
                position=position_dodge(.9))

natCO2 <- ggplot(co2_national, aes(x=personal_co2, y=nationalrep_co2)) + 
  geom_point()+
  scale_y_continuous(limits=c(25,90)) +
  ggtitle("CARBON REG.")+
  geom_hline(yintercept = 63, linetype="dashed") +
  ylab("") +
  xlab("") +
  theme_bw()+
  geom_errorbar(aes(ymin=nationalrep_co2-ci, ymax=nationalrep_co2+ci),
                width=.1,                  
                position=position_dodge(.9))




natGunreg <- ggplot(gunreg_national, aes(x=personal_gunreg, y=nationalrep_gunreg)) + 
  geom_point()+
  scale_y_continuous(limits=c(25,90)) +
  ggtitle("GUN SALES CHECK")+
  geom_hline(yintercept = 87, linetype="dashed") +
  ylab("") +
  xlab("") +
  theme_bw()+
  geom_errorbar(aes(ymin=nationalrep_gunreg-ci, ymax=nationalrep_gunreg+ci),
                width=.1,                  
                position=position_dodge(.9))


quartz(width=7.5, height=5)

grid.arrange(arrangeGrob(natCO2, natACA, natGunreg, natInfra, natMinwage, nrow=2),
             left=textGrob("Staffer Est. National Support", rot = 90, vjust = 1),
             bottom=textGrob("Staffer Personal Support",vjust = 1))
save_copy("AppendixFigure2.pdf")   # [fix 6] added: the posted script drew this figure on screen only




#### APPENDIX FIGURE 3 (APPENDIX G). ####
#  Correlation between Staffer Misperceptions of National-Level Public Opinion and District- or State-Level Public Opinion.
natACA.contrast <- ggplot(survey, aes(x=aca_mismatch, y=aca_nationalmismatch)) + 
  geom_point()+
  ggtitle("ACA REPEAL")+
  scale_y_continuous(limits=c(-50, 50))+
  scale_x_continuous(limits=c(-100, 50))+
  ylab("") +
  xlab("") +
  theme_bw()

natCO2.contrast <- ggplot(survey, aes(x=co2_mismatch, y=co2_nationalmismatch)) + 
  geom_point()+
  ggtitle("CARBON REG.")+
  scale_y_continuous(limits=c(-50, 50))+
  scale_x_continuous(limits=c(-100, 50))+
  ylab("") +
  xlab("") +
  theme_bw()

natGUN.contrast <- ggplot(survey, aes(x=gun_mismatch, y=gunreg_nationalmismatch)) + 
  geom_point()+
  ggtitle("GUN SALES CHECK")+
  scale_y_continuous(limits=c(-50, 50))+
  scale_x_continuous(limits=c(-100, 50))+
  ylab("") +
  xlab("") +
  theme_bw()

natINFRA.contrast <- ggplot(survey, aes(x=infra_mismatch, y=infra_nationalmismatch)) + 
  geom_point()+
  ggtitle("INFRASTRUCTURE")+
  scale_y_continuous(limits=c(-50, 50))+
  scale_x_continuous(limits=c(-100, 50))+
  ylab("") +
  xlab("") +
  theme_bw()

natMINWAGE12.contrast <- ggplot(survey, aes(x=minwage_mismatch, y=minwage12_nationalmismatch)) + 
  geom_point()+
  ggtitle("MIN WAGE 12")+
  scale_y_continuous(limits=c(-50, 50))+
  scale_x_continuous(limits=c(-100, 50))+
  ylab("") +
  xlab("") +
  theme_bw()

quartz(width=7.5, height=5)

grid.arrange(arrangeGrob(natCO2.contrast, natACA.contrast, natGUN.contrast, 
                         natINFRA.contrast, natMINWAGE12.contrast, nrow=2),
             left=textGrob("National-Level Misperceptions", rot = 90, vjust = 1),
             bottom=textGrob("District-Level Misperceptions",just="bottom"))
save_copy("AppendixFigure3.pdf")   # [fix 6] added: the posted script drew this figure on screen only


#### TABLE 2. ####
#Bivariate Correlations between Staffer Estimates of Member Reelection Margin and Absolute Staffer Mismatch by Issue and Party. Top value is correlation coefficient, bottom value in parentheses is standard error for the correlation coefficient. Standard errors clustered by office.

# provided in file replicationanalysis.do

#### APPENDIX FIGURE 4 (APPENDIX H). ####
#Staffer Misperceptions of Constituent Preferences and Member’s Vote Share in Last Election, by Issue Area
electoralCO2.last <- ggplot(survey, aes(genvoteshare,co2_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("CARBON REG.") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(49,100) +
  geom_smooth(method="lm", se=FALSE, size=0.50) +
  theme(legend.position="none") 

electoralACA.last <- ggplot(survey, aes(genvoteshare,aca_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("REPEAL ACA") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(49,100) +
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

electoralGUN.last <- ggplot(survey, aes(genvoteshare,gun_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("GUN SALES CHECK") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(49,100) +
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

electoralMINWAGE.last <- ggplot(survey, aes(genvoteshare,minwage_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("$12 MIN WAGE") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(49,100) +
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

electoralINFRA.last <- ggplot(survey, aes(genvoteshare,infra_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("INFRASTRUCTURE") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(49,100) +
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

quartz(width=8.25, height=7)

grid.arrange(arrangeGrob(electoralCO2.last, electoralACA.last, electoralGUN.last, 
                         electoralMINWAGE.last, electoralINFRA.last,nrow=2), partylegend,heights=c(10, 1),
             left=textGrob("Staffer estimates - true support", rot = 90, vjust = 1),
             bottom=textGrob("Member voteshare"))
save_copy("AppendixFigure4.pdf")   # [fix 6] added: the posted script drew this figure on screen only




#### APPENDIX FIGURE 5 (APPENDIX I). ####
#Staffer Misperceptions of Constituent Preferences and Years Employed in Current Office, by Issue Area.
electoralCO2.office <- ggplot(survey, aes(yearsinoff,co2_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("CARBON REG.") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0, 20) +
  geom_smooth(method="lm", se=FALSE, size=0.50) +
  theme(legend.position="none") 

electoralACA.office <- ggplot(survey, aes(yearsinoff,aca_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("REPEAL ACA") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0, 20) +
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

electoralGUN.office <- ggplot(survey, aes(yearsinoff,gun_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("GUN SALES CHECK") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0, 20) +
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

electoralMINWAGE.office <- ggplot(survey, aes(yearsinoff,minwage_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("$12 MIN WAGE") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0, 20) +
  geom_smooth(method="lm", se=FALSE, size=0.50) +
  theme(legend.position="none") 

electoralINFRA.office <- ggplot(survey, aes(yearsinoff,infra_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("INFRASTRUCTURE") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0, 20) +
  geom_smooth(method="lm", se=FALSE, size=0.50) +
  theme(legend.position="none") 

quartz(width=8.25, height=7)

grid.arrange(arrangeGrob(electoralCO2.office, electoralACA.office, electoralGUN.office, 
                         electoralMINWAGE.office, electoralINFRA.office,nrow=2), partylegend,heights=c(10, 1),
             left=textGrob("Staffer estimates - true support", rot = 90, vjust = 1),
             bottom=textGrob("Years in office"))
save_copy("AppendixFigure5.pdf")   # [fix 6] added: the posted script drew this figure on screen only


#### TABLE 3. ####
# Bivariate Correlations between Staffer Tenure and Absolute Staffer Mismatch by Issue and Party. Top value is correlation coefficient, bottom value in parentheses is standard error for the correlation coefficient. Standard errors clustered by office.

# provided in file replicationanalysis.do

#### APPENDIX FIGURE 6 (APPENDIX I). ####
#Staffer Misperceptions of Constituent Preferences and Years Worked on Hill, by Issue Area.

electoralCO2.hill <- ggplot(survey, aes(yearsonhill,co2_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("CARBON REG.") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0, 40) +
  geom_smooth(method="lm", se=FALSE, size=0.50) +
  theme(legend.position="none") 

electoralACA.hill <- ggplot(survey, aes(yearsonhill,aca_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("REPEAL ACA") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0, 40) +
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

electoralGUN.hill <- ggplot(survey, aes(yearsonhill,gun_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("GUN SALES CHECK") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0, 40) +
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

electoralMINWAGE.hill <- ggplot(survey, aes(yearsonhill,minwage_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("$12 MIN WAGE") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0, 40) +
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

electoralINFRA.hill <- ggplot(survey, aes(yearsonhill,infra_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("INFRASTRUCTURE") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0, 40) +
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

quartz(width=8.25, height=7)

grid.arrange(arrangeGrob(electoralCO2.hill, electoralACA.hill, electoralGUN.hill, 
                         electoralMINWAGE.hill, electoralINFRA.hill, nrow=2), partylegend,heights=c(10, 1),
             left=textGrob("Staffer estimates - true support", rot = 90, vjust = 1),
             bottom=textGrob("Years on Hill"))
save_copy("AppendixFigure6.pdf")   # [fix 6] added: the posted script drew this figure on screen only


#### APPENDIX FIGURE 7 (APPENDIX J). ####
#Staffer Misperceptions of Constituent Preferences and Net Business and Labor Campaign Contributions
#

#### APPENDIX FIGURE 8 (APPENDIX J). ####
# Staffer Misperceptions of Constituent Preferences on CO2 Limits and Net Envi- ronmental and Extractive Industry Campaign Contributions.

#### TABLE 4 #### 
#Testing Explanations of Average Absolute Staffer Mismatches. OLS regression mod- els. Statistical significance * p <0.10, ** p <0.05, *** p <0.01, two-tailed tests. Standard errors clustered by office. Unit of analysis is the staffer, averaging absolute mismatches across the five policy issues. The three models test the three different operationalizations of staffer inter- est group contact. 

#### TABLE 5 ####
#Testing Explanations of Absolute Staffer Mismatches, by Issue. OLS regression models. Statistical significance * p <0.10, ** p <0.05, *** p <0.01, two-tailed tests. Standard errors clustered by office. Unit of analysis is the staffer.

#### APPENDIX FIGURE 9 (APPENDIX M) ####
#Staffer Misperceptions of Constituent Preferences and Member DW-NOMINATE Scores (First Dimension).
co2compare.dw <- ggplot(survey, aes(dwnom1, co2_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("CARBON REG.")+
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(-1,1) +
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50)+
  #geom_smooth(method="lm", se=FALSE, inherit.aes=F, aes(dwnom1, co2_mismatch), color="black", size=0.50) + 
  theme(legend.position="none") + 
  theme(aspect.ratio=1)

ACAcompare.dw <- ggplot(survey, aes(dwnom1, aca_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("ACA REPEAL") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(-1,1) +
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50)+
  #geom_smooth(method="lm", se=FALSE, inherit.aes=F, aes(dwnom1, aca_mismatch), color="black", size=0.50) + 
  theme(legend.position="none") + 
  theme(aspect.ratio=1)

guncompare.dw <- ggplot(survey, aes(dwnom1, gun_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("GUN SALES CHECK") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(-1,1) +
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50)+
  #geom_smooth(method="lm", se=FALSE, inherit.aes=F, aes(dwnom1, gun_mismatch), color="black", size=0.50) + 
  theme(legend.position="none") + 
  theme(aspect.ratio=1)

minwagecompare.dw <- ggplot(survey, aes(dwnom1, minwage_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("$12 MIN WAGE") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(-1,1) +
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50)+
  #geom_smooth(method="lm", se=FALSE, inherit.aes=F, aes(dwnom1, gun_mismatch), color="black", size=0.50) + 
  theme(legend.position="none") + 
  theme(aspect.ratio=1)

infracompare.dw <- ggplot(survey, aes(dwnom1, infra_mismatch, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("INFRASTRUCTURE") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(-1,1) +
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50)+
  #geom_smooth(method="lm", se=FALSE, inherit.aes=F, aes(dwnom1, gun_mismatch), color="black", size=0.50) + 
  theme(legend.position="none") + 
  theme(aspect.ratio=1)

quartz(width=8.25, height=7)

grid.arrange(arrangeGrob(co2compare.dw, ACAcompare.dw, guncompare.dw, minwagecompare.dw, infracompare.dw, nrow=2), partylegend,heights=c(10, 1),
             left=textGrob("Staffer estimates - true support", rot = 90, vjust = 1),
             bottom=textGrob("DW-Nom. 1st Dimension", vjust = 1))
save_copy("AppendixFigure9.pdf")   # [fix 6] added: the posted script drew this figure on screen only




#### APPENDIX FIGURE 10 (APPENDIX M) ####
#Staffer Misperceptions of Constituent Preferences and Member Cook Partisan Vote Index (PVI - Absolute Value).

cookCO2 <- ggplot(survey, aes(abs_pvi_cont,co2_mismatch)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("CARBON REG.") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0,50) +
  geom_smooth(method="lm", se=FALSE, size=0.50) +
  theme(legend.position="none") 

cookACA <- ggplot(survey, aes(abs_pvi_cont,aca_mismatch)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("REPEAL ACA") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0,50) +
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

cookGUN <- ggplot(survey, aes(abs_pvi_cont,gun_mismatch)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("GUN SALES CHECK") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0,50) +
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

cookMINWAGE <- ggplot(survey, aes(abs_pvi_cont,minwage_mismatch)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("$12 MIN WAGE") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0,50) +
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 
#fill=party.f, color=party.f
cookINFRA <- ggplot(survey, aes(abs_pvi_cont,infra_mismatch)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("INFRASTRUCTURE") +
  xlab("") +
  ylab("") +
  theme_bw()+
  ylim(-50,50) +
  xlim(0,50) +
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="lm", se=FALSE, size=0.50) + 
  theme(legend.position="none") 

quartz(width=8.25, height=7)

grid.arrange(arrangeGrob(cookACA,cookCO2, cookGUN, cookMINWAGE, cookINFRA, nrow=2),heights=c(10, 1),
             left=textGrob("Staffer estimates - true support", rot = 90, vjust = 1),
             bottom=textGrob("Absolute Value Cook Partisan Vote Index (PVI)"))
save_copy("AppendixFigure10.pdf")   # [fix 6] added: the posted script drew this figure on screen only
#### TABLE 6 ####
#District or State Unemployment Rate and Staffer Responsiveness to Employee Letter Condition. OLS regression models. Statistical significance * p <0.10, ** p <0.05, *** p <0.01, two-tailed tests. Outcomes measured on 1-4 scale. Unemployment data from 2011-15.

#### APPENDIX FIGURE 11 (APPENDIX Q) ####
# Comparing Staffer Perceptions of Constituent Preferences to True District-Level Preferences, by Issue Area, Among Staffers who Estimated that Less than 90% and over 10% of Constituents Supported a Given Policy.
surveyrobustCO2 <- survey[which(survey$districtrep_co2<90&survey$districtrep_co2>10),]

co2compare.loess.ROB <- ggplot(surveyrobustCO2, aes(districtrep_co2, co2limits, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("CARBON REG.") +
  xlab("") +
  ylab("")+
  theme_bw()+
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="loess", se=FALSE, size=0.50)+
  geom_smooth(method="loess", se=FALSE, inherit.aes=F, aes(districtrep_co2, co2limits), color="black", size=0.50) + 
  theme(legend.position="none") + 
  geom_abline(intercept = 0, slope = 1, linetype="dashed")+
  coord_cartesian(ylim = c(0,100))+
  scale_x_continuous(expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0))+
  theme(aspect.ratio=1)

surveyrobustACA <- survey[which(survey$districtrep_repealaca<90&survey$districtrep_repealaca>10),]

ACAcompare.loess.ROB <- ggplot(surveyrobustACA, aes(districtrep_repealaca, repealaca, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("REPEAL ACA") +
  xlab("") +
  ylab("")+
  theme_bw()+
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="loess", se=FALSE, size=0.50)+
  geom_smooth(method="loess", se=FALSE, inherit.aes=F, aes(districtrep_repealaca, repealaca), color="black", size=0.50) + 
  theme(legend.position="none") +
  geom_abline(intercept = 0, slope = 1, linetype="dashed")+
  coord_cartesian(ylim = c(0,100)) +
  scale_x_continuous(expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0))+
  theme(aspect.ratio=1)

surveyrobustGUN <- survey[which(survey$districtrep_gunreg<90&survey$districtrep_gunreg>10),]

guncompare.loess.ROB <- ggplot(surveyrobustGUN, aes(districtrep_gunreg, gunchecks, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("GUN SALES CHECK") +
  xlab("") +
  ylab("")+
  theme_bw()+
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="loess", se=FALSE, size=0.50)+
  geom_smooth(method="loess", se=FALSE, inherit.aes=F, aes(districtrep_gunreg, gunchecks), color="black", size=0.50) + 
  theme(legend.position="none") +
  geom_abline(intercept = 0, slope = 1, linetype="dashed")+
  coord_cartesian(ylim = c(0,100)) +
  scale_x_continuous(expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0))+
  theme(aspect.ratio=1)

surveyrobustMINWAGE <- survey[which(survey$districtrep_minwage12<90&survey$districtrep_minwage12>10),]

minwagecompare.loess.ROB <- ggplot(surveyrobustMINWAGE, aes(districtrep_minwage12, minwage, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("$12 MINWAGE") +
  xlab("") +
  ylab("")+
  theme_bw()+
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="loess", se=FALSE, size=0.50)+
  geom_smooth(method="loess", se=FALSE, inherit.aes=F, aes(districtrep_minwage12, minwage), color="black", size=0.50) + 
  theme(legend.position="none") +
  geom_abline(intercept = 0, slope = 1, linetype="dashed")+
  coord_cartesian(ylim = c(0,100)) +
  scale_x_continuous(expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0))+
  theme(aspect.ratio=1)

surveyrobustINFRA <- survey[which(survey$districtrep_infra<90&survey$districtrep_infra>10),]


infracompare.loess.ROB <- ggplot(surveyrobustINFRA, aes(districtrep_infra, infra, fill=party.f, color=party.f)) + geom_point() +
  scale_color_manual(values=c("#F75D59", "#5CB3FF")) +
  ggtitle("INFRASTRUCTURE") +
  xlab("") +
  ylab("")+
  theme_bw()+
  theme(legend.position="bottom")+
  theme(legend.key = element_blank())+
  theme(legend.title=element_blank())+
  geom_smooth(method="loess", se=FALSE, size=0.50)+
  geom_smooth(method="loess", se=FALSE, inherit.aes=F, aes(districtrep_infra, infra), color="black", size=0.50) + 
  theme(legend.position="none") +
  geom_abline(intercept = 0, slope = 1, linetype="dashed")+
  coord_cartesian(ylim = c(0,100)) +
  scale_x_continuous(expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0))+
  theme(aspect.ratio=1)

partylegend <- g_legend(co2compare.loess + theme(legend.position="bottom"))   # [fix 7] posted script: partylegend <- g_legend(co2compare.loess)
co2compare.loess <- co2compare.loess + theme(legend.position="none")

quartz(width=8.25, height=6.5)

grid.arrange(arrangeGrob(co2compare.loess.ROB, ACAcompare.loess.ROB, guncompare.loess.ROB, 
                         minwagecompare.loess.ROB, infracompare.loess.ROB, nrow=2),
             left=textGrob("True district support", rot = 90, vjust = 1),
             bottom=textGrob("Staffer estimates", vjust = 1),partylegend,heights=c(20, 1))
save_copy("AppendixFigure11.pdf")   # [fix 6] added: the posted script drew this figure on screen only



graphics.off()   # [fix 4] close the off-screen devices
cat("\nScript finished.\n")   # [fix 8]
