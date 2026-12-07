# =============================================================================
# Replication script for:
#   Fremstad, A., Mildenberger, M., Paul, M. and Stadelmann-Steffen, I. (2022).
#   "The role of rebates in public support for carbon taxes."
#   Environmental Research Letters 17: 084040. doi:10.1088/1748-9326/ac8607
#
# This is the posted replication script with the changes needed for it to run
# on any computer. No analysis has been changed. Every change is marked in the
# file with a tag of the form "# [fix N]":
#
#   [fix 1]  The two survey files and three small input lists are read from a
#            folder named data/ beside this script. The posted script pointed
#            to folders that exist only on the computer it was written on.
#   [fix 2]  Figures are written to a folder named figures/ beside this script.
#   [fix 3]  The posted script opened a graphics window that exists only on a
#            Mac (quartz). A stand-in of the same name, defined below, opens an
#            off-screen page of the same size so the figures save on any system.
#   [fix 4]  One typo ("wiss$" for "swiss$") stopped the posted script before it
#            produced any result.
#   [fix 5]  One figure (support by income group) failed under current versions
#            of dplyr, because two tables with differently ordered labels could
#            not be stacked. No reported number depended on it.
#
# One sentence in the published text does not match the results this script
# computes. In the Results, the sentence on income quintiles in the United
# States should read "Q1 treatment effect = 0.239, SE = 0.061; Q2 treatment
# effect = 0.271, SE = 0.086". Figure 3, which this script draws, is correct as
# published.
#
# HOW TO RUN
#   1. Put these five files in a folder named data/ beside this script:
#        survey_feb2021_incl_weights.csv         (United States survey)
#        VoteJune21_17.+Juni+2021_10.17.csv      (Swiss survey)
#        variables_5dvquintiles.csv              (labels for a figure)
#        variables_partisan_split_us.csv         (labels for a figure)
#        variables_partisan_split_swiss.csv      (labels for a figure)
#   2. From this folder, run:   Rscript J33_replication.R
#      Run it this way, not with source(): the figures are drawn by printing,
#      which Rscript does and source() does not.
#   3. Test results are printed as the script runs. Six figures are saved in
#      figures/.
#
# NEEDS  R with the packages plyr, dplyr, ggplot2, gridExtra and RColorBrewer.
#        Checked with R 4.5.1 on 4 December 2026.
# =============================================================================

data_dir <- "data"       # [fix 1] where the input files are
fig_dir  <- "figures"    # [fix 2] where the figures are written
dir.create(fig_dir, showWarnings = FALSE)

# [fix 3] portable stand-in for the Mac-only graphics window
quartz <- function(width = 7, height = 7, ...) {
  grDevices::pdf(NULL, width = width, height = height)
  grDevices::dev.control(displaylist = "enable")
}

# ----------------------- the posted script follows ---------------------------

library(foreign)
library(plyr)
library(gridExtra)
library(dplyr)
library(ggplot2)
library(RColorBrewer)

##### FUNCTION TO MORE EASILY SUMMARIZE DATA

summarySE <- function(data=NULL, measurevar, groupvars=NULL, na.rm=FALSE,
                      conf.interval=.95, .drop=TRUE) {
  require(plyr)
  
  # New version of length which can handle NA’s: if na.rm==T, don’t count them
  length2 <- function (x, na.rm=FALSE) {
    if (na.rm) sum(!is.na(x))
    else       length(x)
  }
  
  # This does the summary. For each group’s data frame, return a vector with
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

##### READ AND PROCESS SURVEYS

usaraw <- read.csv(file.path(data_dir, "survey_feb2021_incl_weights.csv"), header=TRUE)  # [fix 1]

usaraw$treatment <- NA
usaraw$treatment[which(usaraw$highlow=="lowtax"&usaraw$rebatecondition=="no"&usaraw$partisantreat=="no")] <- "lowtaxbaseline"
usaraw$treatment[which(usaraw$highlow=="hightax"&usaraw$rebatecondition=="no"&usaraw$partisantreat=="no")] <- "hightaxbaseline"
usaraw$treatment[which(usaraw$highlow=="lowtax"&usaraw$rebatecondition=="yes"&usaraw$partisantreat=="no")] <- "lowtaxrebatebaseline"
usaraw$treatment[which(usaraw$highlow=="hightax"&usaraw$rebatecondition=="yes"&usaraw$partisantreat=="no")] <- "hightaxrebatebaseline"
usaraw$treatment[which(usaraw$highlow=="lowtax"&usaraw$rebatecondition=="no"&usaraw$partisantreat=="yes")] <- "lowtaxpartisan"
usaraw$treatment[which(usaraw$highlow=="hightax"&usaraw$rebatecondition=="no"&usaraw$partisantreat=="yes")] <- "hightaxpartisan"
usaraw$treatment[which(usaraw$highlow=="lowtax"&usaraw$rebatecondition=="yes"&usaraw$partisantreat=="yes")] <- "lowtaxrebatepartisan"
usaraw$treatment[which(usaraw$highlow=="hightax"&usaraw$rebatecondition=="yes"&usaraw$partisantreat=="yes")] <- "hightaxrebatepartisan"

usa <- usaraw[-is.na(usaraw$treatment),] # only respondents randomized into an experimental condition kept in survey

swissraw <- read.csv(file.path(data_dir, "VoteJune21_17.+Juni+2021_10.17.csv"), header=TRUE)  # [fix 1]
swissraw <- swissraw[-c(1:2),]

swissraw$treatment <- NA
swissraw$treatment[which(swissraw$highlow=="lowtax"&swissraw$rebatecondition=="no"&swissraw$partisantreat=="no")] <- "lowtaxbaseline"
swissraw$treatment[which(swissraw$highlow=="hightax"&swissraw$rebatecondition=="no"&swissraw$partisantreat=="no")] <- "hightaxbaseline"
swissraw$treatment[which(swissraw$highlow=="lowtax"&swissraw$rebatecondition=="yes"&swissraw$partisantreat=="no")] <- "lowtaxrebatebaseline"
swissraw$treatment[which(swissraw$highlow=="hightax"&swissraw$rebatecondition=="yes"&swissraw$partisantreat=="no")] <- "hightaxrebatebaseline"
swissraw$treatment[which(swissraw$highlow=="lowtax"&swissraw$rebatecondition=="no"&swissraw$partisantreat=="yes")] <- "lowtaxpartisan"
swissraw$treatment[which(swissraw$highlow=="hightax"&swissraw$rebatecondition=="no"&swissraw$partisantreat=="yes")] <- "hightaxpartisan"
swissraw$treatment[which(swissraw$highlow=="lowtax"&swissraw$rebatecondition=="yes"&swissraw$partisantreat=="yes")] <- "lowtaxrebatepartisan"
swissraw$treatment[which(swissraw$highlow=="hightax"&swissraw$rebatecondition=="yes"&swissraw$partisantreat=="yes")] <- "hightaxrebatepartisan"

swiss <- swissraw  # all respondents here randomized into an experimental condition


## formatting key DVs in both surveys

usa$cpsupport <- NA
usa$cpsupport[which(usa$treatment=="lowtaxbaseline")] <- as.character(usa$Q134[which(usa$treatment=="lowtaxbaseline")])
usa$cpsupport[which(usa$treatment=="hightaxbaseline")] <- as.character(usa$Q133[which(usa$treatment=="hightaxbaseline")])
usa$cpsupport[which(usa$treatment=="lowtaxrebatebaseline")] <- as.character(usa$Q201[which(usa$treatment=="lowtaxrebatebaseline")])
usa$cpsupport[which(usa$treatment=="hightaxrebatebaseline")] <- as.character(usa$Q132[which(usa$treatment=="hightaxrebatebaseline")])
usa$cpsupport[which(usa$treatment=="lowtaxpartisan")] <- as.character(usa$Q131[which(usa$treatment=="lowtaxpartisan")])
usa$cpsupport[which(usa$treatment=="hightaxpartisan")] <- as.character(usa$Q130[which(usa$treatment=="hightaxpartisan")])
usa$cpsupport[which(usa$treatment=="lowtaxrebatepartisan")] <- as.character(usa$Q204[which(usa$treatment=="lowtaxrebatepartisan")])
usa$cpsupport[which(usa$treatment=="hightaxrebatepartisan")] <- as.character(usa$Q207[which(usa$treatment=="hightaxrebatepartisan")])

usa$cpsupportnum <- NA
usa$cpsupportnum[which(usa$cpsupport=="Strongly support")] <- 3
usa$cpsupportnum[which(usa$cpsupport=="Somewhat support")] <- 2
usa$cpsupportnum[which(usa$cpsupport=="Somewhat oppose")] <- 1
usa$cpsupportnum[which(usa$cpsupport=="Strongly oppose")] <- 0

usa$cpsupportbin <- NA
usa$cpsupportbin[which(usa$cpsupport=="Strongly support")] <- 1
usa$cpsupportbin[which(usa$cpsupport=="Somewhat support")] <- 1
usa$cpsupportbin[which(usa$cpsupport=="Somewhat oppose")] <- 0
usa$cpsupportbin[which(usa$cpsupport=="Strongly oppose")] <- 0
usa$cpsupportbin[which(usa$cpsupport=="Not sure")] <- 0


usa$householdbenefit <- NA
usa$householdbenefit[which(usa$treatment=="lowtaxbaseline")] <-as.character(usa$Q139_1[which(usa$treatment=="lowtaxbaseline")])
usa$householdbenefit[which(usa$treatment=="hightaxbaseline")] <- as.character(usa$Q140_1[which(usa$treatment=="hightaxbaseline")])
usa$householdbenefit[which(usa$treatment=="lowtaxrebatebaseline")] <- as.character(usa$Q202_1[which(usa$treatment=="lowtaxrebatebaseline")])
usa$householdbenefit[which(usa$treatment=="hightaxrebatebaseline")] <- as.character(usa$Q141_1[which(usa$treatment=="hightaxrebatebaseline")])
usa$householdbenefit[which(usa$treatment=="lowtaxpartisan")] <- as.character(usa$Q142_1[which(usa$treatment=="lowtaxpartisan")])
usa$householdbenefit[which(usa$treatment=="hightaxpartisan")] <- as.character(usa$Q143_1[which(usa$treatment=="hightaxpartisan")])
usa$householdbenefit[which(usa$treatment=="lowtaxrebatepartisan")] <- as.character(usa$Q205_1[which(usa$treatment=="lowtaxrebatepartisan")])
usa$householdbenefit[which(usa$treatment=="hightaxrebatepartisan")] <- as.character(usa$Q208_1[which(usa$treatment=="hightaxrebatepartisan")])

usa$householdbenefitBIN <- NA
usa$householdbenefitBIN[which(usa$householdbenefit=="Strongly agree")] <- 1
usa$householdbenefitBIN[which(usa$householdbenefit=="Somewhat agree")] <- 1
usa$householdbenefitBIN[which(usa$householdbenefit=="Somewhat disagree")] <- 0
usa$householdbenefitBIN[which(usa$householdbenefit=="Strongly disagree")] <- 0
usa$householdbenefitBIN[which(usa$householdbenefit=="Not sure")] <- 0


usa$reducepollution <- NA
usa$reducepollution[which(usa$treatment=="lowtaxbaseline")] <- as.character(usa$Q139_2[which(usa$treatment=="lowtaxbaseline")])
usa$reducepollution[which(usa$treatment=="hightaxbaseline")] <- as.character(usa$Q140_2[which(usa$treatment=="hightaxbaseline")])
usa$reducepollution[which(usa$treatment=="lowtaxrebatebaseline")] <- as.character(usa$Q202_2[which(usa$treatment=="lowtaxrebatebaseline")])
usa$reducepollution[which(usa$treatment=="hightaxrebatebaseline")] <- as.character(usa$Q141_2[which(usa$treatment=="hightaxrebatebaseline")])
usa$reducepollution[which(usa$treatment=="lowtaxpartisan")] <- as.character(usa$Q142_2[which(usa$treatment=="lowtaxpartisan")])
usa$reducepollution[which(usa$treatment=="hightaxpartisan")] <- as.character(usa$Q143_2[which(usa$treatment=="hightaxpartisan")])
usa$reducepollution[which(usa$treatment=="lowtaxrebatepartisan")] <- as.character(usa$Q205_2[which(usa$treatment=="lowtaxrebatepartisan")])
usa$reducepollution[which(usa$treatment=="hightaxrebatepartisan")] <- as.character(usa$Q208_2[which(usa$treatment=="hightaxrebatepartisan")])

usa$reducepollutionBIN <- NA
usa$reducepollutionBIN[which(usa$reducepollution=="Strongly agree")] <- 1
usa$reducepollutionBIN[which(usa$reducepollution=="Somewhat agree")] <- 1
usa$reducepollutionBIN[which(usa$reducepollution=="Somewhat disagree")] <- 0
usa$reducepollutionBIN[which(usa$reducepollution=="Strongly disagree")] <- 0
usa$reducepollutionBIN[which(usa$reducepollution=="Not sure")] <- 0


usa$fair <- NA
usa$fair[which(usa$treatment=="lowtaxbaseline")] <- as.character(usa$Q139_3[which(usa$treatment=="lowtaxbaseline")])
usa$fair[which(usa$treatment=="hightaxbaseline")] <- as.character(usa$Q140_3[which(usa$treatment=="hightaxbaseline")])
usa$fair[which(usa$treatment=="lowtaxrebatebaseline")] <- as.character(usa$Q202_3[which(usa$treatment=="lowtaxrebatebaseline")])
usa$fair[which(usa$treatment=="hightaxrebatebaseline")] <- as.character(usa$Q141_3[which(usa$treatment=="hightaxrebatebaseline")])
usa$fair[which(usa$treatment=="lowtaxpartisan")] <- as.character(usa$Q142_3[which(usa$treatment=="lowtaxpartisan")])
usa$fair[which(usa$treatment=="hightaxpartisan")] <- as.character(usa$Q143_3[which(usa$treatment=="hightaxpartisan")])
usa$fair[which(usa$treatment=="lowtaxrebatepartisan")] <- as.character(usa$Q205_3[which(usa$treatment=="lowtaxrebatepartisan")])
usa$fair[which(usa$treatment=="hightaxrebatepartisan")] <- as.character(usa$Q208_3[which(usa$treatment=="hightaxrebatepartisan")])


usa$fairBIN <- NA
usa$fairBIN[which(usa$fair=="Strongly agree")] <- 1
usa$fairBIN[which(usa$fair=="Somewhat agree")] <- 1
usa$fairBIN[which(usa$fair=="Somewhat disagree")] <- 0
usa$fairBIN[which(usa$fair=="Strongly disagree")] <- 0
usa$fairBIN[which(usa$fair=="Not sure")] <- 0


usa$typical <- NA
usa$typical[which(usa$treatment=="lowtaxbaseline")] <- as.character(usa$Q139_4[which(usa$treatment=="lowtaxbaseline")])
usa$typical[which(usa$treatment=="hightaxbaseline")] <- as.character(usa$Q140_4[which(usa$treatment=="hightaxbaseline")])
usa$typical[which(usa$treatment=="lowtaxrebatebaseline")] <- as.character(usa$Q202_4[which(usa$treatment=="lowtaxrebatebaseline")])
usa$typical[which(usa$treatment=="hightaxrebatebaseline")] <- as.character(usa$Q141_4[which(usa$treatment=="hightaxrebatebaseline")])
usa$typical[which(usa$treatment=="lowtaxpartisan")] <- as.character(usa$Q142_4[which(usa$treatment=="lowtaxpartisan")])
usa$typical[which(usa$treatment=="hightaxpartisan")] <- as.character(usa$Q143_4[which(usa$treatment=="hightaxpartisan")])
usa$typical[which(usa$treatment=="lowtaxrebatepartisan")] <- as.character(usa$Q205_4[which(usa$treatment=="lowtaxrebatepartisan")])
usa$typical[which(usa$treatment=="hightaxrebatepartisan")] <- as.character(usa$Q208_4[which(usa$treatment=="hightaxrebatepartisan")])

usa$typicalBIN <- NA
usa$typicalBIN[which(usa$typical=="Strongly agree")] <- 1
usa$typicalBIN[which(usa$typical=="Somewhat agree")] <- 1
usa$typicalBIN[which(usa$typical=="Somewhat disagree")] <- 0
usa$typicalBIN[which(usa$typical=="Strongly disagree")] <- 0
usa$typicalBIN[which(usa$typical=="Not sure")] <- 0



## now for Switzerland

swiss$cpsupport <- NA
swiss$cpsupport[which(swiss$treatment=="lowtaxbaseline")] <- as.character(swiss$QID125[which(swiss$treatment=="lowtaxbaseline")])
swiss$cpsupport[which(swiss$treatment=="hightaxbaseline")] <- as.character(swiss$QID128[which(swiss$treatment=="hightaxbaseline")])
swiss$cpsupport[which(swiss$treatment=="lowtaxrebatebaseline")] <- as.character(swiss$QID131[which(swiss$treatment=="lowtaxrebatebaseline")])
swiss$cpsupport[which(swiss$treatment=="hightaxrebatebaseline")] <- as.character(swiss$QID134[which(swiss$treatment=="hightaxrebatebaseline")])
swiss$cpsupport[which(swiss$treatment=="lowtaxpartisan")] <- as.character(swiss$QID137[which(swiss$treatment=="lowtaxpartisan")])
swiss$cpsupport[which(swiss$treatment=="hightaxpartisan")] <- as.character(swiss$QID140[which(swiss$treatment=="hightaxpartisan")])
swiss$cpsupport[which(swiss$treatment=="lowtaxrebatepartisan")] <- as.character(swiss$QID143[which(swiss$treatment=="lowtaxrebatepartisan")])
swiss$cpsupport[which(swiss$treatment=="hightaxrebatepartisan")] <- as.character(swiss$QID146[which(swiss$treatment=="hightaxrebatepartisan")])

swiss$cpsupportnum <- NA
swiss$cpsupportnum[which(swiss$cpsupport=="Stimme zu")] <- 3
swiss$cpsupportnum[which(swiss$cpsupport=="Stimme eher zu")] <- 2
swiss$cpsupportnum[which(swiss$cpsupport=="Stimme eher nicht zu")] <- 1
swiss$cpsupportnum[which(swiss$cpsupport=="Stimme nicht zu")] <- 0

swiss$cpsupportbin <- NA
swiss$cpsupportbin[which(swiss$cpsupport=="Stimme zu")] <- 1
swiss$cpsupportbin[which(swiss$cpsupport=="Stimme eher zu")] <- 1
swiss$cpsupportbin[which(swiss$cpsupport=="Stimme eher nicht zu")] <- 0
swiss$cpsupportbin[which(swiss$cpsupport=="Stimme nicht zu")] <- 0
swiss$cpsupportbin[which(swiss$cpsupport=="Weiss nicht / keine Antwort")] <- 0

swiss$householdbenefit <- NA
swiss$householdbenefit[which(swiss$treatment=="lowtaxbaseline")] <- as.character(swiss$QID126_1[which(swiss$treatment=="lowtaxbaseline")])
swiss$householdbenefit[which(swiss$treatment=="hightaxbaseline")] <- as.character(swiss$QID148_1[which(swiss$treatment=="hightaxbaseline")])
swiss$householdbenefit[which(swiss$treatment=="lowtaxrebatebaseline")] <- as.character(swiss$QID149_1[which(swiss$treatment=="lowtaxrebatebaseline")])
swiss$householdbenefit[which(swiss$treatment=="hightaxrebatebaseline")] <- as.character(swiss$QID150_1[which(swiss$treatment=="hightaxrebatebaseline")])
swiss$householdbenefit[which(swiss$treatment=="lowtaxpartisan")] <- as.character(swiss$QID151_1[which(swiss$treatment=="lowtaxpartisan")])
swiss$householdbenefit[which(swiss$treatment=="hightaxpartisan")] <- as.character(swiss$QID152_1[which(swiss$treatment=="hightaxpartisan")])
swiss$householdbenefit[which(swiss$treatment=="lowtaxrebatepartisan")] <- as.character(swiss$QID153_1[which(swiss$treatment=="lowtaxrebatepartisan")])  # [fix 4] was wiss$
swiss$householdbenefit[which(swiss$treatment=="hightaxrebatepartisan")] <- as.character(swiss$QID154_1[which(swiss$treatment=="hightaxrebatepartisan")])


swiss$householdbenefitBIN <- NA
swiss$householdbenefitBIN[which(swiss$householdbenefit=="Stimme zu")] <- 1
swiss$householdbenefitBIN[which(swiss$householdbenefit=="Stimme eher zu")] <- 1
swiss$householdbenefitBIN[which(swiss$householdbenefit=="Stimme eher nicht zu")] <- 0
swiss$householdbenefitBIN[which(swiss$householdbenefit=="Stimme nicht zu")] <- 0
swiss$householdbenefitBIN[which(swiss$householdbenefit=="Weiss nicht / keine Antwort")] <- 0

swiss$reducepollution <- NA
swiss$reducepollution[which(swiss$treatment=="lowtaxbaseline")] <- as.character(swiss$QID126_2[which(swiss$treatment=="lowtaxbaseline")])
swiss$reducepollution[which(swiss$treatment=="hightaxbaseline")] <- as.character(swiss$QID148_2[which(swiss$treatment=="hightaxbaseline")])
swiss$reducepollution[which(swiss$treatment=="lowtaxrebatebaseline")] <- as.character(swiss$QID149_2[which(swiss$treatment=="lowtaxrebatebaseline")])
swiss$reducepollution[which(swiss$treatment=="hightaxrebatebaseline")] <- as.character(swiss$QID150_2[which(swiss$treatment=="hightaxrebatebaseline")])
swiss$reducepollution[which(swiss$treatment=="lowtaxpartisan")] <- as.character(swiss$QID151_2[which(swiss$treatment=="lowtaxpartisan")])
swiss$reducepollution[which(swiss$treatment=="hightaxpartisan")] <- as.character(swiss$QID152_2[which(swiss$treatment=="hightaxpartisan")])
swiss$reducepollution[which(swiss$treatment=="lowtaxrebatepartisan")] <- as.character(swiss$QID153_2[which(swiss$treatment=="lowtaxrebatepartisan")])
swiss$reducepollution[which(swiss$treatment=="hightaxrebatepartisan")] <- as.character(swiss$QID154_2[which(swiss$treatment=="hightaxrebatepartisan")])


swiss$reducepollutionBIN <- NA
swiss$reducepollutionBIN[which(swiss$reducepollution=="Stimme zu")] <- 1
swiss$reducepollutionBIN[which(swiss$reducepollution=="Stimme eher zu")] <- 1
swiss$reducepollutionBIN[which(swiss$reducepollution=="Stimme eher nicht zu")] <- 0
swiss$reducepollutionBIN[which(swiss$reducepollution=="Stimme nicht zu")] <- 0
swiss$reducepollutionBIN[which(swiss$reducepollution=="Weiss nicht / keine Antwort")] <- 0


swiss$fair <- NA
swiss$fair[which(swiss$treatment=="lowtaxbaseline")] <- as.character(swiss$QID126_3[which(swiss$treatment=="lowtaxbaseline")])
swiss$fair[which(swiss$treatment=="hightaxbaseline")] <- as.character(swiss$QID148_3[which(swiss$treatment=="hightaxbaseline")])
swiss$fair[which(swiss$treatment=="lowtaxrebatebaseline")] <-as.character(swiss$QID149_3[which(swiss$treatment=="lowtaxrebatebaseline")])
swiss$fair[which(swiss$treatment=="hightaxrebatebaseline")] <- as.character(swiss$QID150_3[which(swiss$treatment=="hightaxrebatebaseline")])
swiss$fair[which(swiss$treatment=="lowtaxpartisan")] <- as.character(swiss$QID151_3[which(swiss$treatment=="lowtaxpartisan")])
swiss$fair[which(swiss$treatment=="hightaxpartisan")] <- as.character(swiss$QID152_3[which(swiss$treatment=="hightaxpartisan")])
swiss$fair[which(swiss$treatment=="lowtaxrebatepartisan")] <- as.character(swiss$QID153_3[which(swiss$treatment=="lowtaxrebatepartisan")])
swiss$fair[which(swiss$treatment=="hightaxrebatepartisan")] <- as.character(swiss$QID154_3[which(swiss$treatment=="hightaxrebatepartisan")])

swiss$fairBIN <- NA
swiss$fairBIN[which(swiss$fair=="Stimme zu")] <- 1
swiss$fairBIN[which(swiss$fair=="Stimme eher zu")] <- 1
swiss$fairBIN[which(swiss$fair=="Stimme eher nicht zu")] <- 0
swiss$fairBIN[which(swiss$fair=="Stimme nicht zu")] <- 0
swiss$fairBIN[which(swiss$fair=="Weiss nicht / keine Antwort")] <- 0

swiss$typical <- NA
swiss$typical[which(swiss$treatment=="lowtaxbaseline")] <-  as.character(swiss$QID126_4[which(swiss$treatment=="lowtaxbaseline")])
swiss$typical[which(swiss$treatment=="hightaxbaseline")] <-  as.character(swiss$QID148_4[which(swiss$treatment=="hightaxbaseline")])
swiss$typical[which(swiss$treatment=="lowtaxrebatebaseline")] <-  as.character(swiss$QID149_4[which(swiss$treatment=="lowtaxrebatebaseline")])
swiss$typical[which(swiss$treatment=="hightaxrebatebaseline")] <-  as.character(swiss$QID150_4[which(swiss$treatment=="hightaxrebatebaseline")])
swiss$typical[which(swiss$treatment=="lowtaxpartisan")] <-  as.character(swiss$QID151_4[which(swiss$treatment=="lowtaxpartisan")])
swiss$typical[which(swiss$treatment=="hightaxpartisan")] <-  as.character(swiss$QID152_4[which(swiss$treatment=="hightaxpartisan")])
swiss$typical[which(swiss$treatment=="lowtaxrebatepartisan")] <-  as.character(swiss$QID153_4[which(swiss$treatment=="lowtaxrebatepartisan")])
swiss$typical[which(swiss$treatment=="hightaxrebatepartisan")] <-  as.character(swiss$QID154_4[which(swiss$treatment=="hightaxrebatepartisan")])

swiss$typicalBIN <- NA
swiss$typicalBIN[which(swiss$typical=="Stimme zu")] <- 1
swiss$typicalBIN[which(swiss$typical=="Stimme eher zu")] <- 1
swiss$typicalBIN[which(swiss$typical=="Stimme eher nicht zu")] <- 0
swiss$typicalBIN[which(swiss$typical=="Stimme nicht zu")] <- 0
swiss$typicalBIN[which(swiss$typical=="Weiss nicht / keine Antwort")] <- 0


# different treatment definitions
usa$treatment_agg <- NA
usa$treatment_agg[which(usa$treatment=="lowtaxbaseline")] <- "lowtax"
usa$treatment_agg[which(usa$treatment=="hightaxbaseline")] <- "hightax"
usa$treatment_agg[which(usa$treatment=="lowtaxrebatebaseline")] <- "lowtaxrebate"
usa$treatment_agg[which(usa$treatment=="hightaxrebatebaseline")] <- "hightaxrebate"
usa$treatment_agg[which(usa$treatment=="lowtaxpartisan")] <- "lowtax"
usa$treatment_agg[which(usa$treatment=="hightaxpartisan")] <- "hightax"
usa$treatment_agg[which(usa$treatment=="lowtaxrebatepartisan")] <- "lowtaxrebate"
usa$treatment_agg[which(usa$treatment=="hightaxrebatepartisan")] <- "hightaxrebate"

usa$treatment_ABCD <- NA
usa$treatment_ABCD[which(usa$treatment=="lowtaxbaseline")] <- "lowtax"
usa$treatment_ABCD[which(usa$treatment=="hightaxbaseline")] <- "hightax"
usa$treatment_ABCD[which(usa$treatment=="lowtaxrebatebaseline")] <- "lowtaxrebate"
usa$treatment_ABCD[which(usa$treatment=="hightaxrebatebaseline")] <- "hightaxrebate"
usa$treatment_ABCD[which(usa$treatment=="lowtaxpartisan")] <- NA
usa$treatment_ABCD[which(usa$treatment=="hightaxpartisan")] <- NA
usa$treatment_ABCD[which(usa$treatment=="lowtaxrebatepartisan")] <- NA
usa$treatment_ABCD[which(usa$treatment=="hightaxrebatepartisan")] <- NA

usa$treatment_EFGH <- NA
usa$treatment_EFGH[which(usa$treatment=="lowtaxbaseline")] <- NA
usa$treatment_EFGH[which(usa$treatment=="hightaxbaseline")] <- NA
usa$treatment_EFGH[which(usa$treatment=="lowtaxrebatebaseline")] <- NA
usa$treatment_EFGH[which(usa$treatment=="hightaxrebatebaseline")] <- NA
usa$treatment_EFGH[which(usa$treatment=="lowtaxpartisan")] <- "lowtax"
usa$treatment_EFGH[which(usa$treatment=="hightaxpartisan")] <- "hightax"
usa$treatment_EFGH[which(usa$treatment=="lowtaxrebatepartisan")] <- "lowtaxrebate"
usa$treatment_EFGH[which(usa$treatment=="hightaxrebatepartisan")] <- "hightaxrebate"

usa$treatment_highlow <- NA
usa$treatment_highlow[which(usa$treatment=="lowtaxbaseline")] <- "low"
usa$treatment_highlow[which(usa$treatment=="hightaxbaseline")] <- "high"
usa$treatment_highlow[which(usa$treatment=="lowtaxrebatebaseline")] <- "low"
usa$treatment_highlow[which(usa$treatment=="hightaxrebatebaseline")] <- "high"
usa$treatment_highlow[which(usa$treatment=="lowtaxpartisan")] <- "low"
usa$treatment_highlow[which(usa$treatment=="hightaxpartisan")] <- "high"
usa$treatment_highlow[which(usa$treatment=="lowtaxrebatepartisan")] <-"low"
usa$treatment_highlow[which(usa$treatment=="hightaxrebatepartisan")] <- "high"


swiss$treatment_agg <- NA
swiss$treatment_agg[which(swiss$treatment=="lowtaxbaseline")] <- "lowtax"
swiss$treatment_agg[which(swiss$treatment=="hightaxbaseline")] <- "hightax"
swiss$treatment_agg[which(swiss$treatment=="lowtaxrebatebaseline")] <- "lowtaxrebate"
swiss$treatment_agg[which(swiss$treatment=="hightaxrebatebaseline")] <- "hightaxrebate"
swiss$treatment_agg[which(swiss$treatment=="lowtaxpartisan")] <- "lowtax"
swiss$treatment_agg[which(swiss$treatment=="hightaxpartisan")] <- "lowtax"
swiss$treatment_agg[which(swiss$treatment=="lowtaxrebatepartisan")] <- "lowtaxrebate"
swiss$treatment_agg[which(swiss$treatment=="hightaxrebatepartisan")] <- "hightaxrebate"

swiss$treatment_ABCD <- NA
swiss$treatment_ABCD[which(swiss$treatment=="lowtaxbaseline")] <- "lowtax"
swiss$treatment_ABCD[which(swiss$treatment=="hightaxbaseline")] <- "hightax"
swiss$treatment_ABCD[which(swiss$treatment=="lowtaxrebatebaseline")] <- "lowtaxrebate"
swiss$treatment_ABCD[which(swiss$treatment=="hightaxrebatebaseline")] <- "hightaxrebate"
swiss$treatment_ABCD[which(swiss$treatment=="lowtaxpartisan")] <- NA
swiss$treatment_ABCD[which(swiss$treatment=="hightaxpartisan")] <- NA
swiss$treatment_ABCD[which(swiss$treatment=="lowtaxrebatepartisan")] <- NA
swiss$treatment_ABCD[which(swiss$treatment=="hightaxrebatepartisan")] <- NA

swiss$treatment_EFGH <- NA
swiss$treatment_EFGH[which(swiss$treatment=="lowtaxbaseline")] <- NA
swiss$treatment_EFGH[which(swiss$treatment=="hightaxbaseline")] <- NA
swiss$treatment_EFGH[which(swiss$treatment=="lowtaxrebatebaseline")] <- NA
swiss$treatment_EFGH[which(swiss$treatment=="hightaxrebatebaseline")] <- NA
swiss$treatment_EFGH[which(swiss$treatment=="lowtaxpartisan")] <- "lowtax"
swiss$treatment_EFGH[which(swiss$treatment=="hightaxpartisan")] <- "hightax"
swiss$treatment_EFGH[which(swiss$treatment=="lowtaxrebatepartisan")] <- "lowtaxrebate"
swiss$treatment_EFGH[which(swiss$treatment=="hightaxrebatepartisan")] <- "hightaxrebate"

swiss$treatment_highlow <- NA
swiss$treatment_highlow[which(swiss$treatment=="lowtaxbaseline")] <- "low"
swiss$treatment_highlow[which(swiss$treatment=="hightaxbaseline")] <- "high"
swiss$treatment_highlow[which(swiss$treatment=="lowtaxrebatebaseline")] <- "low"
swiss$treatment_highlow[which(swiss$treatment=="hightaxrebatebaseline")] <- "high"
swiss$treatment_highlow[which(swiss$treatment=="lowtaxpartisan")] <-"low"
swiss$treatment_highlow[which(swiss$treatment=="hightaxpartisan")] <- "high"
swiss$treatment_highlow[which(swiss$treatment=="lowtaxrebatepartisan")] <- "low"
swiss$treatment_highlow[which(swiss$treatment=="hightaxrebatepartisan")] <- "high"

### order treatment for charts
usa$treatment_agg <- ordered(usa$treatment_agg, levels=c("lowtax", "hightax", "lowtaxrebate", "hightaxrebate"))
swiss$treatment_agg <- ordered(swiss$treatment_agg, levels=c("lowtax", "hightax", "lowtaxrebate", "hightaxrebate"))

usa$treatment_ABCD <- ordered(usa$treatment_ABCD, levels=c("lowtax", "hightax", "lowtaxrebate", "hightaxrebate"))
swiss$treatment_ABCD <- ordered(swiss$treatment_ABCD, levels=c("lowtax", "hightax", "lowtaxrebate", "hightaxrebate"))

usa$treatment_EFGH <- ordered(usa$treatment_EFGH, levels=c("lowtax", "hightax", "lowtaxrebate", "hightaxrebate"))
swiss$treatment_EFGH <- ordered(swiss$treatment_EFGH, levels=c("lowtax", "hightax", "lowtaxrebate", "hightaxrebate"))

usa$income <- ordered(usa$income, levels=c("Less than $40,000", "$40,000 to $59,999", "$60,000 to $89,999", "$90,000 to $139,999","$140,000 or more"))
swiss$QID45 <- ordered(swiss$QID45, levels=c("unter 5'000 Fr.", "5'001 bis 7'000 Fr.", "7'001 bis 9'000 Fr.", "9'001 bis 13'000 Fr.","über 13'001 Fr."))



### BASIC DIFFERENCE IN MEANS CALCULATIONS
mean(usa$cpsupportbin[which(usa$treatment_ABCD=="hightaxrebate")])-mean(usa$cpsupportbin[which(usa$treatment_ABCD=="hightax")])
sqrt(var(usa$cpsupportbin[which(usa$treatment_ABCD=="hightaxrebate")])/length(usa$cpsupportbin[which(usa$treatment_ABCD=="hightaxrebate")])+
  var(usa$cpsupportbin[which(usa$treatment_ABCD=="hightax")])/length(usa$cpsupportbin[which(usa$treatment_ABCD=="hightax")]))
t.test(usa$cpsupportbin[which(usa$treatment_ABCD=="hightaxrebate")],usa$cpsupportbin[which(usa$treatment_ABCD=="hightax")])


mean(usa$cpsupportbin[which(usa$treatment_ABCD=="lowtaxrebate")])-mean(usa$cpsupportbin[which(usa$treatment_ABCD=="lowtax")])
sqrt(var(usa$cpsupportbin[which(usa$treatment_ABCD=="lowtaxrebate")])/length(usa$cpsupportbin[which(usa$treatment_ABCD=="lowtaxrebate")])+
       var(usa$cpsupportbin[which(usa$treatment_ABCD=="lowtax")])/length(usa$cpsupportbin[which(usa$treatment_ABCD=="lowtax")]))
t.test(usa$cpsupportbin[which(usa$treatment_ABCD=="lowtaxrebate")],usa$cpsupportbin[which(usa$treatment_ABCD=="lowtax")])


mean(usa$cpsupportbin[which(usa$treatment_ABCD=="hightaxrebate")])-mean(usa$cpsupportbin[which(usa$treatment_ABCD=="lowtaxrebate")])
sqrt(var(usa$cpsupportbin[which(usa$treatment_ABCD=="hightaxrebate")])/length(usa$cpsupportbin[which(usa$treatment_ABCD=="hightaxrebate")])+
       var(usa$cpsupportbin[which(usa$treatment_ABCD=="lowtaxrebate")])/length(usa$cpsupportbin[which(usa$treatment_ABCD=="lowtaxrebate")]))
t.test(usa$cpsupportbin[which(usa$treatment_ABCD=="hightaxrebate")],usa$cpsupportbin[which(usa$treatment_ABCD=="lowtaxrebate")])


mean(swiss$cpsupportbin[which(swiss$treatment_ABCD=="hightaxrebate")])-mean(swiss$cpsupportbin[which(swiss$treatment_ABCD=="hightax")])
sqrt(var(swiss$cpsupportbin[which(swiss$treatment_ABCD=="hightaxrebate")])/length(swiss$cpsupportbin[which(swiss$treatment_ABCD=="hightaxrebate")])+
       var(swiss$cpsupportbin[which(swiss$treatment_ABCD=="hightax")])/length(swiss$cpsupportbin[which(swiss$treatment_ABCD=="hightax")]))
t.test(swiss$cpsupportbin[which(swiss$treatment_ABCD=="hightaxrebate")],swiss$cpsupportbin[which(swiss$treatment_ABCD=="hightax")])


mean(swiss$cpsupportbin[which(swiss$treatment_ABCD=="lowtaxrebate")])-mean(swiss$cpsupportbin[which(swiss$treatment_ABCD=="lowtax")], na.rm=TRUE)
sqrt(var(swiss$cpsupportbin[which(swiss$treatment_ABCD=="lowtaxrebate")], na.rm=TRUE)/length(swiss$cpsupportbin[which(swiss$treatment_ABCD=="lowtaxrebate")])+
       var(swiss$cpsupportbin[which(swiss$treatment_ABCD=="lowtax")], na.rm=TRUE)/length(swiss$cpsupportbin[which(swiss$treatment_ABCD=="lowtax")]))
t.test(swiss$cpsupportbin[which(swiss$treatment_ABCD=="lowtaxrebate")],swiss$cpsupportbin[which(swiss$treatment_ABCD=="lowtax")])


mean(swiss$cpsupportbin[which(swiss$treatment_ABCD=="hightaxrebate")])-mean(swiss$cpsupportbin[which(swiss$treatment_ABCD=="lowtaxrebate")])
sqrt(var(swiss$cpsupportbin[which(swiss$treatment_ABCD=="hightaxrebate")])/length(swiss$cpsupportbin[which(swiss$treatment_ABCD=="hightaxrebate")])+
       var(swiss$cpsupportbin[which(swiss$treatment_ABCD=="lowtaxrebate")])/length(swiss$cpsupportbin[which(swiss$treatment_ABCD=="lowtaxrebate")]))
t.test(swiss$cpsupportbin[which(swiss$treatment_ABCD=="hightaxrebate")],swiss$cpsupportbin[which(swiss$treatment_ABCD=="lowtaxrebate")])



### FIGURE 2: SUPPORT FOR CARBON PRICING BY COUNTRY ###

# first analysis for USA
usa_dvsummary <- usa %>%
  group_by(treatment_ABCD) %>%
  dplyr::summarize(totalcpsupport = mean(cpsupportbin, na.rm=TRUE),
                   SEtotalcpsupport = sqrt(var(cpsupportbin, na.rm=TRUE)/length(cpsupportbin)))
usa_dvsummary <- usa_dvsummary[-5,]


us_cpsupport <- ggplot(usa_dvsummary, aes(x = treatment_ABCD, y = totalcpsupport)) + 
  ggtitle("USA") + # title
  theme(plot.title = element_text(hjust = 0.5))+
  xlab("")+
  geom_point()+
  geom_pointrange(aes(ymin=totalcpsupport-SEtotalcpsupport, ymax=totalcpsupport+SEtotalcpsupport))+
  scale_y_continuous(name="",expand = c(0,0),
                     limits = c(0,1),
                     breaks=c(0,0.25,0.5,0.75,1), labels=c("0%", "25%", "50%", "75%", "100%"))  +
  scale_x_discrete(labels=c("Low Tax", "High Tax", "Low Tax \n + Rebate", "High Tax \n + Rebate")) +
  theme_bw()+
  ggtitle("USA") + # title
  theme(plot.title = element_text(hjust = 0.5))

# now Switzerland
swiss_dvsummary <- swiss %>%
  group_by(treatment_ABCD) %>%
  dplyr::summarize(totalcpsupport = mean(cpsupportbin, na.rm=TRUE),
                   SEtotalcpsupport = sqrt(var(cpsupportbin, na.rm=TRUE)/length(cpsupportbin)))
swiss_dvsummary <- swiss_dvsummary[-5,]

swiss_cpsupport <- ggplot(swiss_dvsummary, aes(x = treatment_ABCD, y = totalcpsupport)) + 
  xlab("")+
  geom_point()+
  geom_pointrange(aes(ymin=totalcpsupport-SEtotalcpsupport, ymax=totalcpsupport+SEtotalcpsupport))+
  scale_y_continuous(name="",expand = c(0,0),
                     limits = c(0,1),
                     breaks=c(0,0.25,0.5,0.75,1), labels=c("0%", "25%", "50%", "75%", "100%")) +
  scale_x_discrete(labels=c("Low Tax", "High Tax", "Low Tax \n + Rebate", "High Tax \n + Rebate")) +
  theme_bw()+
  ggtitle("Switzerland") + # title
  theme(plot.title = element_text(hjust = 0.5))


quartz(width=7, height=5.5)
grid.arrange(us_cpsupport, swiss_cpsupport, nrow=1)

dev.copy2pdf(file=file.path(fig_dir, "supportbytreatmentcondition.pdf"))  # [fix 2]





### FIGURES 3 AND A5: TREATMENT EFFECTS OF REBATES BY QUINTILE

usa$treatment_rebate_ABCD <- NA
usa$treatment_rebate_ABCD[which(usa$treatment=="lowtaxbaseline")] <- "none"
usa$treatment_rebate_ABCD[which(usa$treatment=="hightaxbaseline")] <- "none"
usa$treatment_rebate_ABCD[which(usa$treatment=="lowtaxrebatebaseline")] <- "rebate"
usa$treatment_rebate_ABCD[which(usa$treatment=="hightaxrebatebaseline")] <- "rebate"
usa$treatment_rebate_ABCD[which(usa$treatment=="lowtaxpartisan")] <- NA
usa$treatment_rebate_ABCD[which(usa$treatment=="hightaxpartisan")] <- NA
usa$treatment_rebate_ABCD[which(usa$treatment=="lowtaxrebatepartisan")] <- NA
usa$treatment_rebate_ABCD[which(usa$treatment=="hightaxrebatepartisan")] <- NA

usa$treatment_rebate_EFGH <- NA
usa$treatment_rebate_EFGH[which(usa$treatment=="lowtaxbaseline")] <- NA
usa$treatment_rebate_EFGH[which(usa$treatment=="hightaxbaseline")] <- NA
usa$treatment_rebate_EFGH[which(usa$treatment=="lowtaxrebatebaseline")] <- NA
usa$treatment_rebate_EFGH[which(usa$treatment=="hightaxrebatebaseline")] <-NA
usa$treatment_rebate_EFGH[which(usa$treatment=="lowtaxpartisan")] <- "none"
usa$treatment_rebate_EFGH[which(usa$treatment=="hightaxpartisan")] <- "none"
usa$treatment_rebate_EFGH[which(usa$treatment=="lowtaxrebatepartisan")] <- "rebate"
usa$treatment_rebate_EFGH[which(usa$treatment=="hightaxrebatepartisan")] <- "rebate"


q1supportusa <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=usa[which(usa$income=="Less than $40,000"),]))
q1householdusa <- summary(lm(householdbenefitBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="Less than $40,000"),]))
q1typicalusa <- summary(lm(typicalBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="Less than $40,000"),]))
q1fairusa <- summary(lm(fairBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="Less than $40,000"),]))
q1reduceusa <- summary(lm(reducepollutionBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="Less than $40,000"),]))

q2supportusa <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=usa[which(usa$income=="$40,000 to $59,999"),]))
q2householdusa <- summary(lm(householdbenefitBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$40,000 to $59,999"),]))
q2typicalusa <- summary(lm(typicalBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$40,000 to $59,999"),]))
q2fairusa <- summary(lm(fairBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$40,000 to $59,999"),]))
q2reduceusa <- summary(lm(reducepollutionBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$40,000 to $59,999"),]))

q3supportusa <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=usa[which(usa$income=="$60,000 to $89,999"),]))
q3householdusa <- summary(lm(householdbenefitBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$60,000 to $89,999"),]))
q3typicalusa <- summary(lm(typicalBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$60,000 to $89,999"),]))
q3fairusa <- summary(lm(fairBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$60,000 to $89,999"),]))
q3reduceusa <- summary(lm(reducepollutionBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$60,000 to $89,999"),]))

q4supportusa <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=usa[which(usa$income=="$90,000 to $139,999"),]))
q4householdusa <- summary(lm(householdbenefitBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$90,000 to $139,999"),]))
q4typicalusa <- summary(lm(typicalBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$90,000 to $139,999"),]))
q4fairusa <- summary(lm(fairBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$90,000 to $139,999"),]))
q4reduceusa <- summary(lm(reducepollutionBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$90,000 to $139,999"),]))

q5supportusa <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=usa[which(usa$income=="$140,000 or more"),]))
q5householdusa <- summary(lm(householdbenefitBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$140,000 or more"),]))
q5typicalusa <- summary(lm(typicalBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$140,000 or more"),]))
q5fairusa <- summary(lm(fairBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$140,000 or more"),]))
q5reduceusa <- summary(lm(reducepollutionBIN~treatment_rebate_ABCD, data=usa[which(usa$income=="$140,000 or more"),]))



# sea level rise impacts figure
variables1<-read.csv(file.path(data_dir, "variables_5dvquintiles.csv"))  # [fix 1]

variables1$coef<-NA
variables1$SE<-NA

variables1$coef[1] <- coef(q1supportusa)[2]
variables1$coef[2] <- coef(q1householdusa)[2]
variables1$coef[3] <- coef(q1typicalusa)[2]
variables1$coef[4] <- coef(q1fairusa)[2]
variables1$coef[5] <- coef(q1reduceusa)[2]

variables1$coef[6] <- coef(q2supportusa)[2]
variables1$coef[7] <- coef(q2householdusa)[2]
variables1$coef[8] <- coef(q2typicalusa)[2]
variables1$coef[9] <- coef(q2fairusa)[2]
variables1$coef[10] <- coef(q2reduceusa)[2]

variables1$coef[11] <- coef(q3supportusa)[2]
variables1$coef[12] <- coef(q3householdusa)[2]
variables1$coef[13] <- coef(q3typicalusa)[2]
variables1$coef[14] <- coef(q3fairusa)[2]
variables1$coef[15] <- coef(q3reduceusa)[2]

variables1$coef[16] <- coef(q4supportusa)[2]
variables1$coef[17] <- coef(q4householdusa)[2]
variables1$coef[18] <- coef(q4typicalusa)[2]
variables1$coef[19] <- coef(q4fairusa)[2]
variables1$coef[20] <- coef(q4reduceusa)[2]

variables1$coef[21] <- coef(q5supportusa)[2]
variables1$coef[22] <- coef(q5householdusa)[2]
variables1$coef[23] <- coef(q5typicalusa)[2]
variables1$coef[24] <- coef(q5fairusa)[2]
variables1$coef[25] <- coef(q5reduceusa)[2]

variables1$SE[1] <- q1supportusa$coefficients[, 2][2]
variables1$SE[2] <- q1householdusa$coefficients[, 2][2]
variables1$SE[3] <- q1typicalusa$coefficients[, 2][2]
variables1$SE[4] <- q1fairusa$coefficients[, 2][2]
variables1$SE[5] <- q1reduceusa$coefficients[, 2][2]

variables1$SE[6] <- q2supportusa$coefficients[, 2][2]
variables1$SE[7] <- q2householdusa$coefficients[, 2][2]
variables1$SE[8] <- q2typicalusa$coefficients[, 2][2]
variables1$SE[9] <- q2fairusa$coefficients[, 2][2]
variables1$SE[10] <- q2reduceusa$coefficients[, 2][2]

variables1$SE[11] <- q3supportusa$coefficients[, 2][2]
variables1$SE[12] <- q3householdusa$coefficients[, 2][2]
variables1$SE[13] <- q3typicalusa$coefficients[, 2][2]
variables1$SE[14] <- q3fairusa$coefficients[, 2][2]
variables1$SE[15] <- q3reduceusa$coefficients[, 2][2]

variables1$SE[16] <- q4supportusa$coefficients[, 2][2]
variables1$SE[17] <- q4householdusa$coefficients[, 2][2]
variables1$SE[18] <- q4typicalusa$coefficients[, 2][2]
variables1$SE[19] <- q4fairusa$coefficients[, 2][2]
variables1$SE[20] <- q4reduceusa$coefficients[, 2][2]

variables1$SE[21] <- q5supportusa$coefficients[, 2][2]
variables1$SE[22] <- q5householdusa$coefficients[, 2][2]
variables1$SE[23] <- q5typicalusa$coefficients[, 2][2]
variables1$SE[24] <- q5fairusa$coefficients[, 2][2]
variables1$SE[25] <- q5reduceusa$coefficients[, 2][2]

variables1$Categories <- ordered(variables1$Categories, levels=c("Reduces Carbon Pollution","Is Fair","Benefits Typical Household","Benefits Own Household","Support Policy"))
variables1$Categories_space <- variables1$Categories
levels(variables1$Categories_space) <- c("Reduces Carbon Pollution  ","Is Fair  ","Benefits Typical Household  ","Benefits Own Household  ","Support Policy  ")

variables1$group <- ordered(variables1$group, levels=c("Q5", "Q4", "Q3", "Q2", "Q1"))

#quartz(width=7, height=5.5)

cpal <- brewer.pal(5, "Set1")
cpal[5] <- "#000000"
title<-paste("USA")
usdv5_ABCD <- ggplot(data = variables1, aes(x = coef, y = group, color=Categories)) +
  geom_point(size = 2.75, position=position_dodge(width=0.8))+
  geom_errorbarh(data = variables1, aes(y = group, xmin = coef - 1.96*SE, xmax = coef + 1.96*SE, height=.25), position=position_dodge(width=0.8))+ 
  xlab("")+
  ylab("")+
  xlim(-0.4, 0.55)+
  theme(axis.title.y = element_blank())+
  scale_color_manual(name="Carbon Pricing Belief",values=cpal,guide = guide_legend(reverse = TRUE))+
  theme_bw()+
  ggtitle(title)+
  theme(plot.title = element_text(hjust = 0.5))+
  geom_vline(xintercept=0, linetype="dotted")+
  theme(legend.position = "bottom", legend.title=element_blank(), legend.text=element_text(size=7.5))


# function to extract legends as a Grob
g_legend<-function(a.gplot){
  tmp <- ggplot_gtable(ggplot_build(a.gplot))
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box")
  legend <- tmp$grobs[[leg]]
  return(legend)}


legend5 <- g_legend(usdv5_ABCD)

usdv5_ABCD <- usdv5_ABCD +theme(legend.position = "none")


q1supportusa <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=usa[which(usa$income=="Less than $40,000"),]))
q1householdusa <- summary(lm(householdbenefitBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="Less than $40,000"),]))
q1typicalusa <- summary(lm(typicalBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="Less than $40,000"),]))
q1fairusa <- summary(lm(fairBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="Less than $40,000"),]))
q1reduceusa <- summary(lm(reducepollutionBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="Less than $40,000"),]))

q2supportusa <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=usa[which(usa$income=="$40,000 to $59,999"),]))
q2householdusa <- summary(lm(householdbenefitBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$40,000 to $59,999"),]))
q2typicalusa <- summary(lm(typicalBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$40,000 to $59,999"),]))
q2fairusa <- summary(lm(fairBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$40,000 to $59,999"),]))
q2reduceusa <- summary(lm(reducepollutionBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$40,000 to $59,999"),]))

q3supportusa <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=usa[which(usa$income=="$60,000 to $89,999"),]))
q3householdusa <- summary(lm(householdbenefitBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$60,000 to $89,999"),]))
q3typicalusa <- summary(lm(typicalBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$60,000 to $89,999"),]))
q3fairusa <- summary(lm(fairBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$60,000 to $89,999"),]))
q3reduceusa <- summary(lm(reducepollutionBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$60,000 to $89,999"),]))

q4supportusa <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=usa[which(usa$income=="$90,000 to $139,999"),]))
q4householdusa <- summary(lm(householdbenefitBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$90,000 to $139,999"),]))
q4typicalusa <- summary(lm(typicalBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$90,000 to $139,999"),]))
q4fairusa <- summary(lm(fairBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$90,000 to $139,999"),]))
q4reduceusa <- summary(lm(reducepollutionBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$90,000 to $139,999"),]))

q5supportusa <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=usa[which(usa$income=="$140,000 or more"),]))
q5householdusa <- summary(lm(householdbenefitBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$140,000 or more"),]))
q5typicalusa <- summary(lm(typicalBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$140,000 or more"),]))
q5fairusa <- summary(lm(fairBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$140,000 or more"),]))
q5reduceusa <- summary(lm(reducepollutionBIN~treatment_rebate_EFGH, data=usa[which(usa$income=="$140,000 or more"),]))



# sea level rise impacts figure
variables1<-read.csv(file.path(data_dir, "variables_5dvquintiles.csv"))  # [fix 1]

variables1$coef<-NA
variables1$SE<-NA

variables1$coef[1] <- coef(q1supportusa)[2]
variables1$coef[2] <- coef(q1householdusa)[2]
variables1$coef[3] <- coef(q1typicalusa)[2]
variables1$coef[4] <- coef(q1fairusa)[2]
variables1$coef[5] <- coef(q1reduceusa)[2]

variables1$coef[6] <- coef(q2supportusa)[2]
variables1$coef[7] <- coef(q2householdusa)[2]
variables1$coef[8] <- coef(q2typicalusa)[2]
variables1$coef[9] <- coef(q2fairusa)[2]
variables1$coef[10] <- coef(q2reduceusa)[2]

variables1$coef[11] <- coef(q3supportusa)[2]
variables1$coef[12] <- coef(q3householdusa)[2]
variables1$coef[13] <- coef(q3typicalusa)[2]
variables1$coef[14] <- coef(q3fairusa)[2]
variables1$coef[15] <- coef(q3reduceusa)[2]

variables1$coef[16] <- coef(q4supportusa)[2]
variables1$coef[17] <- coef(q4householdusa)[2]
variables1$coef[18] <- coef(q4typicalusa)[2]
variables1$coef[19] <- coef(q4fairusa)[2]
variables1$coef[20] <- coef(q4reduceusa)[2]

variables1$coef[21] <- coef(q5supportusa)[2]
variables1$coef[22] <- coef(q5householdusa)[2]
variables1$coef[23] <- coef(q5typicalusa)[2]
variables1$coef[24] <- coef(q5fairusa)[2]
variables1$coef[25] <- coef(q5reduceusa)[2]

variables1$SE[1] <- q1supportusa$coefficients[, 2][2]
variables1$SE[2] <- q1householdusa$coefficients[, 2][2]
variables1$SE[3] <- q1typicalusa$coefficients[, 2][2]
variables1$SE[4] <- q1fairusa$coefficients[, 2][2]
variables1$SE[5] <- q1reduceusa$coefficients[, 2][2]

variables1$SE[6] <- q2supportusa$coefficients[, 2][2]
variables1$SE[7] <- q2householdusa$coefficients[, 2][2]
variables1$SE[8] <- q2typicalusa$coefficients[, 2][2]
variables1$SE[9] <- q2fairusa$coefficients[, 2][2]
variables1$SE[10] <- q2reduceusa$coefficients[, 2][2]

variables1$SE[11] <- q3supportusa$coefficients[, 2][2]
variables1$SE[12] <- q3householdusa$coefficients[, 2][2]
variables1$SE[13] <- q3typicalusa$coefficients[, 2][2]
variables1$SE[14] <- q3fairusa$coefficients[, 2][2]
variables1$SE[15] <- q3reduceusa$coefficients[, 2][2]

variables1$SE[16] <- q4supportusa$coefficients[, 2][2]
variables1$SE[17] <- q4householdusa$coefficients[, 2][2]
variables1$SE[18] <- q4typicalusa$coefficients[, 2][2]
variables1$SE[19] <- q4fairusa$coefficients[, 2][2]
variables1$SE[20] <- q4reduceusa$coefficients[, 2][2]

variables1$SE[21] <- q5supportusa$coefficients[, 2][2]
variables1$SE[22] <- q5householdusa$coefficients[, 2][2]
variables1$SE[23] <- q5typicalusa$coefficients[, 2][2]
variables1$SE[24] <- q5fairusa$coefficients[, 2][2]
variables1$SE[25] <- q5reduceusa$coefficients[, 2][2]

variables1$Categories <- ordered(variables1$Categories, levels=c("Reduces Carbon Pollution","Is Fair","Benefits Typical Household","Benefits Own Household","Support Policy"))

variables1$group <- ordered(variables1$group, levels=c("Q5", "Q4", "Q3", "Q2", "Q1"))

#quartz(width=7, height=5.5)


title<-paste("USA")
usdv5_EFGH <- ggplot(data = variables1, aes(x = coef, y = group, color=Categories)) +
  geom_point(size = 2.75, position=position_dodge(width=0.8))+
  geom_errorbarh(data = variables1, aes(y = group, xmin = coef - 1.96*SE, xmax = coef + 1.96*SE, height=.25), position=position_dodge(width=0.8))+ 
  xlab("")+
  ylab("")+
  xlim(-0.5, 0.45)+
  theme(axis.title.y = element_blank())+
  scale_color_manual(name="Carbon Pricing Belief",values=cpal,guide = guide_legend(reverse = TRUE))+
  theme_bw()+
  ggtitle(title)+
  theme(plot.title = element_text(hjust = 0.5))+  
  geom_vline(xintercept=0, linetype="dotted")+
  theme(legend.position = "bottom", legend.title=element_blank(), legend.text=element_text(size=7.5))



usdv5_EFGH <- usdv5_EFGH +theme(legend.position = "none")


# now for Switzerland

swiss$treatment_rebate_ABCD <- NA
swiss$treatment_rebate_ABCD[which(swiss$treatment=="lowtaxbaseline")] <- "none"
swiss$treatment_rebate_ABCD[which(swiss$treatment=="hightaxbaseline")] <- "none"
swiss$treatment_rebate_ABCD[which(swiss$treatment=="lowtaxrebatebaseline")] <- "rebate"
swiss$treatment_rebate_ABCD[which(swiss$treatment=="hightaxrebatebaseline")] <- "rebate"
swiss$treatment_rebate_ABCD[which(swiss$treatment=="lowtaxpartisan")] <- NA
swiss$treatment_rebate_ABCD[which(swiss$treatment=="hightaxpartisan")] <- NA
swiss$treatment_rebate_ABCD[which(swiss$treatment=="lowtaxrebatepartisan")] <- NA
swiss$treatment_rebate_ABCD[which(swiss$treatment=="hightaxrebatepartisan")] <- NA

swiss$treatment_rebate_EFGH <- NA
swiss$treatment_rebate_EFGH[which(swiss$treatment=="lowtaxbaseline")] <- NA
swiss$treatment_rebate_EFGH[which(swiss$treatment=="hightaxbaseline")] <- NA
swiss$treatment_rebate_EFGH[which(swiss$treatment=="lowtaxrebatebaseline")] <- NA
swiss$treatment_rebate_EFGH[which(swiss$treatment=="hightaxrebatebaseline")] <-NA
swiss$treatment_rebate_EFGH[which(swiss$treatment=="lowtaxpartisan")] <- "none"
swiss$treatment_rebate_EFGH[which(swiss$treatment=="hightaxpartisan")] <- "none"
swiss$treatment_rebate_EFGH[which(swiss$treatment=="lowtaxrebatepartisan")] <- "rebate"
swiss$treatment_rebate_EFGH[which(swiss$treatment=="hightaxrebatepartisan")] <- "rebate"


q1supportswiss <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="unter 5'000 Fr."),]))
q1householdswiss <- summary(lm(householdbenefitBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="unter 5'000 Fr."),]))
q1typicalswiss <- summary(lm(typicalBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="unter 5'000 Fr."),]))
q1fairswiss <- summary(lm(fairBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="unter 5'000 Fr."),]))
q1reduceswiss <- summary(lm(reducepollutionBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="unter 5'000 Fr."),]))

q2supportswiss <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="5'001 bis 7'000 Fr."),]))
q2householdswiss <- summary(lm(householdbenefitBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="5'001 bis 7'000 Fr."),]))
q2typicalswiss <- summary(lm(typicalBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="5'001 bis 7'000 Fr."),]))
q2fairswiss <- summary(lm(fairBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="5'001 bis 7'000 Fr."),]))
q2reduceswiss <- summary(lm(reducepollutionBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="5'001 bis 7'000 Fr."),]))

q3supportswiss <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="7'001 bis 9'000 Fr."),]))
q3householdswiss <- summary(lm(householdbenefitBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="7'001 bis 9'000 Fr."),]))
q3typicalswiss <- summary(lm(typicalBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="7'001 bis 9'000 Fr."),]))
q3fairswiss <- summary(lm(fairBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="7'001 bis 9'000 Fr."),]))
q3reduceswiss <- summary(lm(reducepollutionBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="7'001 bis 9'000 Fr."),]))

q4supportswiss <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="9'001 bis 13'000 Fr."),]))
q4householdswiss <- summary(lm(householdbenefitBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="9'001 bis 13'000 Fr."),]))
q4typicalswiss <- summary(lm(typicalBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="9'001 bis 13'000 Fr."),]))
q4fairswiss <- summary(lm(fairBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="9'001 bis 13'000 Fr."),]))
q4reduceswiss <- summary(lm(reducepollutionBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="9'001 bis 13'000 Fr."),]))

q5supportswiss <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="über 13'001 Fr."),]))
q5householdswiss <- summary(lm(householdbenefitBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="über 13'001 Fr."),]))
q5typicalswiss <- summary(lm(typicalBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="über 13'001 Fr."),]))
q5fairswiss <- summary(lm(fairBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="über 13'001 Fr."),]))
q5reduceswiss <- summary(lm(reducepollutionBIN~treatment_rebate_ABCD, data=swiss[which(swiss$QID45=="über 13'001 Fr."),]))



variables1<-read.csv(file.path(data_dir, "variables_5dvquintiles.csv"))  # [fix 1]

variables1$coef<-NA
variables1$SE<-NA

variables1$coef[1] <- coef(q1supportswiss)[2]
variables1$coef[2] <- coef(q1householdswiss)[2]
variables1$coef[3] <- coef(q1typicalswiss)[2]
variables1$coef[4] <- coef(q1fairswiss)[2]
variables1$coef[5] <- coef(q1reduceswiss)[2]

variables1$coef[6] <- coef(q2supportswiss)[2]
variables1$coef[7] <- coef(q2householdswiss)[2]
variables1$coef[8] <- coef(q2typicalswiss)[2]
variables1$coef[9] <- coef(q2fairswiss)[2]
variables1$coef[10] <- coef(q2reduceswiss)[2]

variables1$coef[11] <- coef(q3supportswiss)[2]
variables1$coef[12] <- coef(q3householdswiss)[2]
variables1$coef[13] <- coef(q3typicalswiss)[2]
variables1$coef[14] <- coef(q3fairswiss)[2]
variables1$coef[15] <- coef(q3reduceswiss)[2]

variables1$coef[16] <- coef(q4supportswiss)[2]
variables1$coef[17] <- coef(q4householdswiss)[2]
variables1$coef[18] <- coef(q4typicalswiss)[2]
variables1$coef[19] <- coef(q4fairswiss)[2]
variables1$coef[20] <- coef(q4reduceswiss)[2]

variables1$coef[21] <- coef(q5supportswiss)[2]
variables1$coef[22] <- coef(q5householdswiss)[2]
variables1$coef[23] <- coef(q5typicalswiss)[2]
variables1$coef[24] <- coef(q5fairswiss)[2]
variables1$coef[25] <- coef(q5reduceswiss)[2]

variables1$SE[1] <- q1supportswiss$coefficients[, 2][2]
variables1$SE[2] <- q1householdswiss$coefficients[, 2][2]
variables1$SE[3] <- q1typicalswiss$coefficients[, 2][2]
variables1$SE[4] <- q1fairswiss$coefficients[, 2][2]
variables1$SE[5] <- q1reduceswiss$coefficients[, 2][2]

variables1$SE[6] <- q2supportswiss$coefficients[, 2][2]
variables1$SE[7] <- q2householdswiss$coefficients[, 2][2]
variables1$SE[8] <- q2typicalswiss$coefficients[, 2][2]
variables1$SE[9] <- q2fairswiss$coefficients[, 2][2]
variables1$SE[10] <- q2reduceswiss$coefficients[, 2][2]

variables1$SE[11] <- q3supportswiss$coefficients[, 2][2]
variables1$SE[12] <- q3householdswiss$coefficients[, 2][2]
variables1$SE[13] <- q3typicalswiss$coefficients[, 2][2]
variables1$SE[14] <- q3fairswiss$coefficients[, 2][2]
variables1$SE[15] <- q3reduceswiss$coefficients[, 2][2]

variables1$SE[16] <- q4supportswiss$coefficients[, 2][2]
variables1$SE[17] <- q4householdswiss$coefficients[, 2][2]
variables1$SE[18] <- q4typicalswiss$coefficients[, 2][2]
variables1$SE[19] <- q4fairswiss$coefficients[, 2][2]
variables1$SE[20] <- q4reduceswiss$coefficients[, 2][2]

variables1$SE[21] <- q5supportswiss$coefficients[, 2][2]
variables1$SE[22] <- q5householdswiss$coefficients[, 2][2]
variables1$SE[23] <- q5typicalswiss$coefficients[, 2][2]
variables1$SE[24] <- q5fairswiss$coefficients[, 2][2]
variables1$SE[25] <- q5reduceswiss$coefficients[, 2][2]

variables1$Categories <- ordered(variables1$Categories, levels=c("Reduces Carbon Pollution","Is Fair","Benefits Typical Household","Benefits Own Household","Support Policy"))
variables1$Categories_space <- variables1$Categories
levels(variables1$Categories_space) <- c("Reduces Carbon Pollution  ","Is Fair  ","Benefits Typical Household  ","Benefits Own Household  ","Support Policy  ")

variables1$group <- ordered(variables1$group, levels=c("Q5", "Q4", "Q3", "Q2", "Q1"))


#quartz(width=7, height=5.5)


title<-paste("Switzerland")
swissdv5_ABCD <- ggplot(data = variables1, aes(x = coef, y = group, color=Categories)) +
  geom_point(size = 2.75, position=position_dodge(width=0.8))+
  geom_errorbarh(data = variables1, aes(y = group, xmin = coef - 1.96*SE, xmax = coef + 1.96*SE, height=.25), position=position_dodge(width=0.8))+ 
  xlab("")+
  ylab("")+
  xlim(-0.4, 0.55)+
  theme(axis.title.y = element_blank())+
  scale_color_manual(name="Carbon Pricing Belief",values=cpal)+
  theme_bw()+
  ggtitle(title)+
  theme(plot.title = element_text(hjust = 0.5))+  
  geom_vline(xintercept=0, linetype="dotted")+
  theme(legend.position = "none")




q1supportswiss <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="unter 5'000 Fr."),]))
q1householdswiss <- summary(lm(householdbenefitBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="unter 5'000 Fr."),]))
q1typicalswiss <- summary(lm(typicalBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="unter 5'000 Fr."),]))
q1fairswiss <- summary(lm(fairBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="unter 5'000 Fr."),]))
q1reduceswiss <- summary(lm(reducepollutionBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="unter 5'000 Fr."),]))

q2supportswiss <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="5'001 bis 7'000 Fr."),]))
q2householdswiss <- summary(lm(householdbenefitBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="5'001 bis 7'000 Fr."),]))
q2typicalswiss <- summary(lm(typicalBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="5'001 bis 7'000 Fr."),]))
q2fairswiss <- summary(lm(fairBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="5'001 bis 7'000 Fr."),]))
q2reduceswiss <- summary(lm(reducepollutionBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="5'001 bis 7'000 Fr."),]))

q3supportswiss <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="7'001 bis 9'000 Fr."),]))
q3householdswiss <- summary(lm(householdbenefitBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="7'001 bis 9'000 Fr."),]))
q3typicalswiss <- summary(lm(typicalBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="7'001 bis 9'000 Fr."),]))
q3fairswiss <- summary(lm(fairBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="7'001 bis 9'000 Fr."),]))
q3reduceswiss <- summary(lm(reducepollutionBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="7'001 bis 9'000 Fr."),]))

q4supportswiss <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="9'001 bis 13'000 Fr."),]))
q4householdswiss <- summary(lm(householdbenefitBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="9'001 bis 13'000 Fr."),]))
q4typicalswiss <- summary(lm(typicalBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="9'001 bis 13'000 Fr."),]))
q4fairswiss <- summary(lm(fairBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="9'001 bis 13'000 Fr."),]))
q4reduceswiss <- summary(lm(reducepollutionBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="9'001 bis 13'000 Fr."),]))

q5supportswiss <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="über 13'001 Fr."),]))
q5householdswiss <- summary(lm(householdbenefitBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="über 13'001 Fr."),]))
q5typicalswiss <- summary(lm(typicalBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="über 13'001 Fr."),]))
q5fairswiss <- summary(lm(fairBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="über 13'001 Fr."),]))
q5reduceswiss <- summary(lm(reducepollutionBIN~treatment_rebate_EFGH, data=swiss[which(swiss$QID45=="über 13'001 Fr."),]))



variables1<-read.csv(file.path(data_dir, "variables_5dvquintiles.csv"))  # [fix 1]

variables1$coef<-NA
variables1$SE<-NA

variables1$coef[1] <- coef(q1supportswiss)[2]
variables1$coef[2] <- coef(q1householdswiss)[2]
variables1$coef[3] <- coef(q1typicalswiss)[2]
variables1$coef[4] <- coef(q1fairswiss)[2]
variables1$coef[5] <- coef(q1reduceswiss)[2]

variables1$coef[6] <- coef(q2supportswiss)[2]
variables1$coef[7] <- coef(q2householdswiss)[2]
variables1$coef[8] <- coef(q2typicalswiss)[2]
variables1$coef[9] <- coef(q2fairswiss)[2]
variables1$coef[10] <- coef(q2reduceswiss)[2]

variables1$coef[11] <- coef(q3supportswiss)[2]
variables1$coef[12] <- coef(q3householdswiss)[2]
variables1$coef[13] <- coef(q3typicalswiss)[2]
variables1$coef[14] <- coef(q3fairswiss)[2]
variables1$coef[15] <- coef(q3reduceswiss)[2]

variables1$coef[16] <- coef(q4supportswiss)[2]
variables1$coef[17] <- coef(q4householdswiss)[2]
variables1$coef[18] <- coef(q4typicalswiss)[2]
variables1$coef[19] <- coef(q4fairswiss)[2]
variables1$coef[20] <- coef(q4reduceswiss)[2]

variables1$coef[21] <- coef(q5supportswiss)[2]
variables1$coef[22] <- coef(q5householdswiss)[2]
variables1$coef[23] <- coef(q5typicalswiss)[2]
variables1$coef[24] <- coef(q5fairswiss)[2]
variables1$coef[25] <- coef(q5reduceswiss)[2]

variables1$SE[1] <- q1supportswiss$coefficients[, 2][2]
variables1$SE[2] <- q1householdswiss$coefficients[, 2][2]
variables1$SE[3] <- q1typicalswiss$coefficients[, 2][2]
variables1$SE[4] <- q1fairswiss$coefficients[, 2][2]
variables1$SE[5] <- q1reduceswiss$coefficients[, 2][2]

variables1$SE[6] <- q2supportswiss$coefficients[, 2][2]
variables1$SE[7] <- q2householdswiss$coefficients[, 2][2]
variables1$SE[8] <- q2typicalswiss$coefficients[, 2][2]
variables1$SE[9] <- q2fairswiss$coefficients[, 2][2]
variables1$SE[10] <- q2reduceswiss$coefficients[, 2][2]

variables1$SE[11] <- q3supportswiss$coefficients[, 2][2]
variables1$SE[12] <- q3householdswiss$coefficients[, 2][2]
variables1$SE[13] <- q3typicalswiss$coefficients[, 2][2]
variables1$SE[14] <- q3fairswiss$coefficients[, 2][2]
variables1$SE[15] <- q3reduceswiss$coefficients[, 2][2]

variables1$SE[16] <- q4supportswiss$coefficients[, 2][2]
variables1$SE[17] <- q4householdswiss$coefficients[, 2][2]
variables1$SE[18] <- q4typicalswiss$coefficients[, 2][2]
variables1$SE[19] <- q4fairswiss$coefficients[, 2][2]
variables1$SE[20] <- q4reduceswiss$coefficients[, 2][2]

variables1$SE[21] <- q5supportswiss$coefficients[, 2][2]
variables1$SE[22] <- q5householdswiss$coefficients[, 2][2]
variables1$SE[23] <- q5typicalswiss$coefficients[, 2][2]
variables1$SE[24] <- q5fairswiss$coefficients[, 2][2]
variables1$SE[25] <- q5reduceswiss$coefficients[, 2][2]

variables1$Categories <- ordered(variables1$Categories, levels=c("Reduces Carbon Pollution","Is Fair","Benefits Typical Household","Benefits Own Household","Support Policy"))
variables1$group <- ordered(variables1$group, levels=c("Q5", "Q4", "Q3", "Q2", "Q1"))


#quartz(width=7, height=5.5)


title<-paste("Switzerland")
swissdv5_EFGH <- ggplot(data = variables1, aes(x = coef, y = group, color=Categories)) +
  geom_point(size = 2.75, position=position_dodge(width=0.8))+
  geom_errorbarh(data = variables1, aes(y = group, xmin = coef - 1.96*SE, xmax = coef + 1.96*SE, height=.25), position=position_dodge(width=0.8))+ 
  xlab("")+
  ylab("")+
  xlim(-0.5, 0.45)+
  theme(axis.title.y = element_blank())+
  scale_color_manual(name="Carbon Pricing Belief",values=cpal)+
  theme_bw()+
  ggtitle(title)+
  theme(plot.title = element_text(hjust = 0.5))+  
  geom_vline(xintercept=0, linetype="dotted")+
  theme(legend.position = "none")


## Figure 3: The effect of rebates on policy support by income quintile


quartz(width=7, height=5.5)

grid.arrange(arrangeGrob(usdv5_ABCD,swissdv5_ABCD, ncol=2), legend5,heights=c(10, 1))

dev.copy2pdf(file=file.path(fig_dir, "USadv5_part.pdf"))  # [fix 2]


## Figure A5 

quartz(width=7, height=5.5)

grid.arrange(arrangeGrob(usdv5_EFGH,swissdv5_EFGH, ncol=2), legend5,heights=c(10, 1))

dev.copy2pdf(file=file.path(fig_dir, "Swissadv5_part.pdf"))  # [fix 2]


  

### FIGURE 4: THE EFFECT OF REBATES ON POLICY SUPPORT WITH AND WITHOUT PARTISAN MESSAGING

### First, processing US data

usa_allpartisansABCD<- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=usa))
usa_demspartisanABCD <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=usa[which(usa$political_party=="Democrat"),]))
usa_indpartisanABCD <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=usa[which(usa$political_party=="Independent"),]))
usa_reppartisanABCD <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=usa[which(usa$political_party=="Republican"),]))

usa_allpartisansEFGH<- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=usa))
usa_demspartisanEFGH <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=usa[which(usa$political_party=="Democrat"),]))
usa_indpartisanEFGH <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=usa[which(usa$political_party=="Independent"),]))
usa_reppartisanEFGH <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=usa[which(usa$political_party=="Republican"),]))


variables1<-read.csv(file.path(data_dir, "variables_partisan_split_us.csv"))  # [fix 1]


variables1$coef<-NA
variables1$SE<-NA

variables1$coef[1] <- coef(usa_allpartisansABCD)[2]
variables1$coef[2] <- coef(usa_demspartisanABCD)[2]
variables1$coef[3] <- coef(usa_indpartisanABCD)[2]
variables1$coef[4] <- coef(usa_reppartisanABCD)[2]
variables1$coef[5] <- coef(usa_allpartisansEFGH)[2]
variables1$coef[6] <- coef(usa_demspartisanEFGH)[2]
variables1$coef[7] <- coef(usa_indpartisanEFGH)[2]
variables1$coef[8] <- coef(usa_reppartisanEFGH)[2]


variables1$SE[1] <- usa_allpartisansABCD$coefficients[, 2][2]
variables1$SE[2] <- usa_demspartisanABCD$coefficients[, 2][2]
variables1$SE[3] <- usa_indpartisanABCD$coefficients[, 2][2]
variables1$SE[4] <- usa_reppartisanABCD$coefficients[, 2][2]
variables1$SE[5] <- usa_allpartisansEFGH$coefficients[, 2][2]
variables1$SE[6] <- usa_demspartisanEFGH$coefficients[, 2][2]
variables1$SE[7] <- usa_indpartisanEFGH$coefficients[, 2][2]
variables1$SE[8] <- usa_reppartisanEFGH$coefficients[, 2][2]


variables1$Categories <- ordered(variables1$Categories, levels=c("Rep partisan","Ind partisan","Dems partisan","USA partisan","Rep base",
                                                                 "Ind base","Dems base", "USA base"))



variables_base <- variables1[c(1:4),]
variables_base$Categories <- c("USA", "Dem", "Ind", "Rep")
variables_base$Categories <- ordered(variables_base$Categories, levels=c("Rep", "Ind", "Dem", "USA"))

variables_partisan <- variables1[c(5:8),]
variables_partisan$Categories <- c("USA", "Dem", "Ind", "Rep")
variables_partisan$Categories <- ordered(variables_partisan$Categories, levels=c("Rep", "Ind", "Dem", "USA"))


cpal <- c("red","purple","blue","black")

uspart_base <- ggplot(data = variables_base, aes(x = coef, y = Categories,color=Categories )) +
  geom_point(size = 2.75, position=position_dodge(width=0.8))+
  geom_errorbarh(data = variables_base, aes(y = Categories, xmin = coef - 1.96*SE, xmax = coef + 1.96*SE, height=.25))+ 
  xlab("")+
  ylab("")+
  xlim(-0.25, 0.45)+
  theme(axis.title.y = element_blank())+
  scale_color_manual(name="Group",values=cpal, guide = guide_legend(reverse = TRUE))+
  theme_bw()+
  ggtitle("no political messaging")+
  theme(plot.title = element_text(hjust = 0.5))+  
  geom_vline(xintercept=0, linetype="dotted")+
  theme(legend.position = "none")+
  theme(plot.title = element_text(size = 12, face = "plain"))

uspart_partisan <- ggplot(data = variables_partisan, aes(x = coef, y = Categories,color=Categories )) +
  geom_point(size = 2.75, position=position_dodge(width=0.8))+
  geom_errorbarh(data = variables_partisan, aes(y = Categories, xmin = coef - 1.96*SE, xmax = coef + 1.96*SE, height=.25))+ 
  xlab("")+
  ylab("")+
  xlim(-0.25, 0.45)+
  theme(axis.title.y = element_blank())+
  scale_color_manual(name="Group",values=cpal, guide = guide_legend(reverse = TRUE))+
  theme_bw()+
  ggtitle("with political messaging")+
  theme(plot.title = element_text(hjust = 0.5))+  
  geom_vline(xintercept=0, linetype="dotted")+
  theme(legend.position = "none")+
  theme(plot.title = element_text(size = 12, face = "plain"))


### now Switzerland

swiss$ideo <- NA
swiss$ideo[which(swiss$QID27_1=="0")] <- "left"
swiss$ideo[which(swiss$QID27_1=="1")] <- "left"
swiss$ideo[which(swiss$QID27_1=="2")] <- "left"
swiss$ideo[which(swiss$QID27_1=="3")] <- "left"
swiss$ideo[which(swiss$QID27_1=="4")] <- "center"
swiss$ideo[which(swiss$QID27_1=="5")] <- "center"
swiss$ideo[which(swiss$QID27_1=="6")] <- "center"
swiss$ideo[which(swiss$QID27_1=="7")] <- "right"
swiss$ideo[which(swiss$QID27_1=="8")] <- "right"
swiss$ideo[which(swiss$QID27_1=="9")] <- "right"
swiss$ideo[which(swiss$QID27_1=="10")] <- "right"

swiss$leftright <- NA
swiss$leftright[which(swiss$QID28=="GPS (Grüne Partei Schweiz)" | 
                        swiss$QID28 == "SP (Sozialdemokratische Partei)" | 
                        swiss$QID28 == "Sol. (SolidaritéS)" | 
                        swiss$QID28 =="PdA (Partei der Arbeit Schweiz)")] <- "left"
swiss$leftright[which(swiss$QID28=="BDP (Bürgerlich Demokratische Partei)" | 
                        swiss$QID28 == "CSP (Christlichsoziale Partei Schweiz)" | 
                        swiss$QID28 == "CVP (Christlichdemokratische Volkspartei)" | 
                        swiss$QID28 =="EVP (Evangelische Volkspartei der Schweiz)" | 
                        swiss$QID28 =="GLP (Grünliberale Partei)")] <- "center"
swiss$leftright[which(swiss$QID28=="EDU (Eidgenössisch-Demokratische Union)" | 
                        swiss$QID28 == "FDP.Die Liberalen (Freisinnig Demokratische Partei)" | 
                        swiss$QID28 == "Lega dei Ticinesi" | 
                        swiss$QID28 =="MCG (Mouvement Citoyens Genevois)" | 
                        swiss$QID28 =="SVP (Schweizerische Volkspartei)")] <- "right"
swiss$leftright[which(swiss$QID28=="Andere:" | 
                        swiss$QID28=="Keine" |
                        swiss$QID28=="Weiss nicht / keine Antwort")] <- "other"



swiss_allpartisansABCD<- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=swiss))
swiss_demspartisanABCD <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=swiss[which(swiss$leftright=="left"),]))
swiss_indpartisanABCD <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=swiss[which(swiss$leftright=="center"),]))
swiss_reppartisanABCD <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=swiss[which(swiss$leftright=="right"),]))
swiss_otherpartisanABCD <- summary(lm(cpsupportbin~treatment_rebate_ABCD, data=swiss[which(swiss$leftright=="other"),]))


swiss_allpartisansEFGH<- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=swiss))
swiss_demspartisanEFGH <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=swiss[which(swiss$leftright=="left"),]))
swiss_indpartisanEFGH <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=swiss[which(swiss$leftright=="center"),]))
swiss_reppartisanEFGH <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=swiss[which(swiss$leftright=="right"),]))
swiss_otherpartisanEFGH <- summary(lm(cpsupportbin~treatment_rebate_EFGH, data=swiss[which(swiss$leftright=="other"),]))


variables1<-read.csv(file.path(data_dir, "variables_partisan_split_swiss.csv"))  # [fix 1]


variables1$coef<-NA
variables1$SE<-NA

variables1$coef[1] <- coef(swiss_allpartisansABCD)[2]
variables1$coef[2] <- coef(swiss_demspartisanABCD)[2]
variables1$coef[3] <- coef(swiss_indpartisanABCD)[2]
variables1$coef[4] <- coef(swiss_reppartisanABCD)[2]
variables1$coef[5] <- coef(swiss_otherpartisanABCD)[2]

variables1$coef[6] <- coef(swiss_allpartisansEFGH)[2]
variables1$coef[7] <- coef(swiss_demspartisanEFGH)[2]
variables1$coef[8] <- coef(swiss_indpartisanEFGH)[2]
variables1$coef[9] <- coef(swiss_reppartisanEFGH)[2]
variables1$coef[10] <- coef(swiss_otherpartisanEFGH)[2]


variables1$SE[1] <- swiss_allpartisansABCD$coefficients[, 2][2]
variables1$SE[2] <- swiss_demspartisanABCD$coefficients[, 2][2]
variables1$SE[3] <- swiss_indpartisanABCD$coefficients[, 2][2]
variables1$SE[4] <- swiss_reppartisanABCD$coefficients[, 2][2]
variables1$SE[5] <- swiss_otherpartisanABCD$coefficients[, 2][2]

variables1$SE[6] <- swiss_allpartisansEFGH$coefficients[, 2][2]
variables1$SE[7] <- swiss_demspartisanEFGH$coefficients[, 2][2]
variables1$SE[8] <- swiss_indpartisanEFGH$coefficients[, 2][2]
variables1$SE[9] <- swiss_reppartisanEFGH$coefficients[, 2][2]
variables1$SE[10] <- swiss_otherpartisanEFGH$coefficients[, 2][2]


variables1$Categories <- ordered(variables1$Categories, levels=c("Other partisan","Right partisan","Center partisan","Left partisan","Swiss partisan","Other base","Right base",
                                                                 "Center base","Left base", "Swiss base"))



variables_base_swiss <- variables1[c(1:5),]
variables_base_swiss$Categories <- c("Swiss", "Left", "Center", "Right", "Other")
variables_base_swiss$Categories <- ordered(variables_base_swiss$Categories, levels=c("Other", "Right", "Center", "Left", "Swiss"))

variables_partisan_swiss <- variables1[c(6:10),]
variables_partisan_swiss$Categories <- c("Swiss", "Left", "Center", "Right", "Other")
variables_partisan_swiss$Categories <- ordered(variables_partisan_swiss$Categories, levels=c("Other", "Right", "Center", "Left", "Swiss"))


quartz(width=7, height=5.5)

cpal <- c("grey","red","purple","blue","black")

swisspart_base <- ggplot(data = variables_base_swiss, aes(x = coef, y = Categories,color=Categories )) +
  geom_point(size = 2.75, position=position_dodge(width=0.8))+
  geom_errorbarh(data = variables_base_swiss, aes(y = Categories, xmin = coef - 1.96*SE, xmax = coef + 1.96*SE, height=.25))+ 
  xlab("")+
  ylab("")+
  xlim(-0.25, 0.45)+
  theme(axis.title.y = element_blank())+
  scale_color_manual(name="Group",values=cpal, guide = guide_legend(reverse = TRUE))+
  theme_bw()+
  ggtitle("no political messaging")+
  theme(plot.title = element_text(hjust = 0.5))+  
  geom_vline(xintercept=0, linetype="dotted")+
  theme(legend.position = "none")+
  theme(plot.title = element_text(size = 12, face = "plain"))

swisspart_partisan <- ggplot(data = variables_partisan_swiss, aes(x = coef, y = Categories,color=Categories )) +
  geom_point(size = 2.75, position=position_dodge(width=0.8))+
  geom_errorbarh(data = variables_partisan_swiss, aes(y = Categories, xmin = coef - 1.96*SE, xmax = coef + 1.96*SE, height=.25))+ 
  xlab("")+
  ylab("")+
  xlim(-0.25, 0.45)+
  theme(axis.title.y = element_blank())+
  scale_color_manual(name="Group",values=cpal, guide = guide_legend(reverse = TRUE))+
  theme_bw()+
  ggtitle("with political messaging")+
  theme(plot.title = element_text(hjust = 0.5))+  
  geom_vline(xintercept=0, linetype="dotted")+
  theme(legend.position = "none")+
  theme(plot.title = element_text(size = 12, face = "plain"))

library(ggplot2)
library(gridExtra)
library(grid)

quartz(width=7, height=5.5)

grid.arrange(arrangeGrob(uspart_base, uspart_partisan, top="USA"), arrangeGrob(swisspart_base, swisspart_partisan, top="Switzerland"), ncol=2)

dev.copy2pdf(file=file.path(fig_dir, "partisan_impact_PARTYSPLITS.pdf"))  # [fix 2]






### FIGURE A3: PUBLIC SUPPORT BY INCOME QUINTILE AND POLICY CONDITION  ### 


cpal <- brewer.pal(4, "Set1")

### support by quintile
usa_dvsummary_income <- usa %>%
  group_by(treatment_agg, income) %>%
  dplyr::summarize(totalcpsupport = mean(cpsupportbin, na.rm=TRUE),
                   SEtotalcpsupport = sqrt(var(cpsupportbin, na.rm=TRUE)/length(cpsupportbin)))
usa_dvsummary_income <- usa_dvsummary_income[-c(21:26),]


# now Switzerland
swiss_dvsummary_income <- swiss %>%
  group_by(treatment_agg, QID45) %>%
  dplyr::summarize(totalcpsupport = mean(cpsupportbin, na.rm=TRUE),
                   SEtotalcpsupport = sqrt(var(cpsupportbin, na.rm=TRUE)/length(cpsupportbin)))
swiss_dvsummary_income <- swiss_dvsummary_income[-c(6, 22:27),]
names(swiss_dvsummary_income) <- c("treatment_agg", "income", "totalcpsupport", "SEtotalcpsupport")

# [fix 5] the income labels are stored as ordered factors with different levels in the
# two countries, which current versions of dplyr refuse to stack. They are turned into
# plain text first; the next two lines restore the intended order, as in the original.
usa_dvsummary_income$income <- as.character(usa_dvsummary_income$income)
swiss_dvsummary_income$income <- as.character(swiss_dvsummary_income$income)
total.income <- rbind(usa_dvsummary_income,swiss_dvsummary_income)
total.income$income <- as.factor(total.income$income)

total.income$income <- ordered(total.income$income, levels=c("Less than $40,000", "$40,000 to $59,999", "$60,000 to $89,999", "$90,000 to $139,999","$140,000 or more",
                                                             "unter 5'000 Fr.", "5'001 bis 7'000 Fr.", "7'001 bis 9'000 Fr.", "9'001 bis 13'000 Fr.","über 13'001 Fr."))


quartz(width=7, height=5.5)
ggplot(total.income, aes(x = income, y = totalcpsupport, colour=treatment_agg)) + 
  xlab("")+
  geom_pointrange(aes(ymin=totalcpsupport-SEtotalcpsupport, ymax=totalcpsupport+SEtotalcpsupport),position = position_dodge(width = 0.6), size=0.5)+
  scale_y_continuous(name="",expand = c(0,0),
                     limits = c(0,1),
                     breaks=c(0,0.25,0.5,0.75,1), labels=c("0%", "25%", "50%", "75%", "100%"))  +
  scale_x_discrete(breaks = levels(total.income$income),limits = c(levels(total.income$income)[c(1:5)], "skip", levels(total.income$income)[c(6:10)]),
                   labels=c("Q1", "Q2", "Q3", "Q4", "Q5","Q1", "Q2", "Q3", "Q4", "Q5")) +
  labs(color='Policy Condition')+
  geom_vline(xintercept=6, linetype="dashed")+
  scale_color_manual(labels = c("Low Tax", "High Tax", "Low Tax + Rebate", "High Tax + Rebate","Low Tax", "High Tax", "Low Tax + Rebate", "High Tax + Rebate"), values=cpal)+
  theme_bw()+  theme(legend.position = "bottom")+
  annotate("text", x = 3, y =.05, label = "USA")+
  annotate("text", x = 9, y =.05, label = "Switzerland")+
  coord_cartesian(clip = "off")

dev.copy2pdf(file=file.path(fig_dir, "supportbyincomeabsolute.pdf"))  # [fix 2]






### FIGURE A4: THE EFFECT OF PARTISANSHIP ON SUPPORT, BY REBATE OR NO REBATE CONDITION


### now do partisan treatments by rebate and no rebate
usa$treatment_partisanREBATE <- NA
usa$treatment_partisanREBATE[which(usa$treatment=="lowtaxbaseline")] <- NA
usa$treatment_partisanREBATE[which(usa$treatment=="hightaxbaseline")] <- NA
usa$treatment_partisanREBATE[which(usa$treatment=="lowtaxrebatebaseline")] <- "none"
usa$treatment_partisanREBATE[which(usa$treatment=="hightaxrebatebaseline")] <- "none"
usa$treatment_partisanREBATE[which(usa$treatment=="lowtaxpartisan")] <- NA
usa$treatment_partisanREBATE[which(usa$treatment=="hightaxpartisan")] <- NA
usa$treatment_partisanREBATE[which(usa$treatment=="lowtaxrebatepartisan")] <- "partisan"
usa$treatment_partisanREBATE[which(usa$treatment=="hightaxrebatepartisan")] <- "partisan"


usa$treatment_partisanNOREBATE <- NA
usa$treatment_partisanNOREBATE[which(usa$treatment=="lowtaxbaseline")] <- "none"
usa$treatment_partisanNOREBATE[which(usa$treatment=="hightaxbaseline")] <- "none"
usa$treatment_partisanNOREBATE[which(usa$treatment=="lowtaxrebatebaseline")] <- NA
usa$treatment_partisanNOREBATE[which(usa$treatment=="hightaxrebatebaseline")] <- NA
usa$treatment_partisanNOREBATE[which(usa$treatment=="lowtaxpartisan")] <- "partisan"
usa$treatment_partisanNOREBATE[which(usa$treatment=="hightaxpartisan")] <- "partisan"
usa$treatment_partisanNOREBATE[which(usa$treatment=="lowtaxrebatepartisan")] <- NA
usa$treatment_partisanNOREBATE[which(usa$treatment=="hightaxrebatepartisan")] <- NA



### now do partisan treatments by rebate and no rebate
swiss$treatment_partisanREBATE <- NA
swiss$treatment_partisanREBATE[which(swiss$treatment=="lowtaxbaseline")] <- NA
swiss$treatment_partisanREBATE[which(swiss$treatment=="hightaxbaseline")] <- NA
swiss$treatment_partisanREBATE[which(swiss$treatment=="lowtaxrebatebaseline")] <- "none"
swiss$treatment_partisanREBATE[which(swiss$treatment=="hightaxrebatebaseline")] <- "none"
swiss$treatment_partisan[which(swiss$treatment=="lowtaxpartisan")] <- NA
swiss$treatment_partisanREBATE[which(swiss$treatment=="hightaxpartisan")] <- NA
swiss$treatment_partisanREBATE[which(swiss$treatment=="lowtaxrebatepartisan")] <- "partisan"
swiss$treatment_partisanREBATE[which(swiss$treatment=="hightaxrebatepartisan")] <- "partisan"


swiss$treatment_partisanNOREBATE <- NA
swiss$treatment_partisanNOREBATE[which(swiss$treatment=="lowtaxbaseline")] <- "none"
swiss$treatment_partisanNOREBATE[which(swiss$treatment=="hightaxbaseline")] <- "none"
swiss$treatment_partisanNOREBATE[which(swiss$treatment=="lowtaxrebatebaseline")] <- NA
swiss$treatment_partisanNOREBATE[which(swiss$treatment=="hightaxrebatebaseline")] <- NA
swiss$treatment_partisanNOREBATE[which(swiss$treatment=="lowtaxpartisan")] <- "partisan"
swiss$treatment_partisanNOREBATE[which(swiss$treatment=="hightaxpartisan")] <- "partisan"
swiss$treatment_partisanNOREBATE[which(swiss$treatment=="lowtaxrebatepartisan")] <- NA
swiss$treatment_partisanNOREBATE[which(swiss$treatment=="hightaxrebatepartisan")] <- NA


us_rebate <- summary(lm(cpsupportbin~treatment_partisanREBATE, data=usa))
us_norebate <- summary(lm(cpsupportbin~treatment_partisanNOREBATE, data=usa))
swiss_rebate <- summary(lm(cpsupportbin~treatment_partisanREBATE, data=swiss))
swiss_norebate <- summary(lm(cpsupportbin~treatment_partisanNOREBATE, data=swiss))

# 
variables1<-as.data.frame(c("Tax Only", "Tax + Rebate"))
names(variables1) <- "Categories"

variables1$coef<-NA
variables1$SE<-NA

variables1$coef[1] <- coef(us_norebate)[2]
variables1$coef[2] <- coef(us_rebate)[2]

variables1$SE[1] <- us_norebate$coefficients[, 2][2]
variables1$SE[2] <- us_rebate$coefficients[, 2][2]


variables1$Categories <- ordered(variables1$Categories, levels=c("Tax Only", "Tax + Rebate"))


quartz(width=7, height=5.5)

ggtitle <- "The effect of partisan messages on carbon pricing support by rebate presence"
uspartisan <- ggplot(data = variables1, aes(x = coef, y = Categories)) +
  geom_point(size = 2.75, position=position_dodge(width=0.8))+
  geom_errorbarh(data = variables1, aes(y = Categories, xmin = coef - 1.96*SE, xmax = coef + 1.96*SE, height=.25))+ 
  xlab("")+
  ylab("")+
  ggtitle("USA")+
  xlim(-0.2,0.2)+
  theme(axis.title.y = element_blank())+
  scale_color_manual(name="Group",values=cpal, guide = guide_legend(reverse = TRUE))+
  theme_bw()+
  geom_vline(xintercept=0, linetype="dotted")


variables1<-as.data.frame(c("Tax Only", "Tax + Rebate"))
names(variables1) <- "Categories"

variables1$coef<-NA
variables1$SE<-NA

variables1$coef[1] <- coef(swiss_norebate)[2]
variables1$coef[2] <- coef(swiss_rebate)[2]

variables1$SE[1] <- swiss_norebate$coefficients[, 2][2]
variables1$SE[2] <- swiss_rebate$coefficients[, 2][2]


variables1$Categories <- ordered(variables1$Categories, levels=c("Tax Only", "Tax + Rebate"))


quartz(width=7, height=5.5)

ggtitle <- "The effect of partisan messages on carbon pricing support by rebate presence"
swisspartisan <-ggplot(data = variables1, aes(x = coef, y = Categories)) +
  geom_point(size = 2.75, position=position_dodge(width=0.8))+
  geom_errorbarh(data = variables1, aes(y = Categories, xmin = coef - 1.96*SE, xmax = coef + 1.96*SE, height=.25))+ 
  xlab("")+
  ylab("")+
  ggtitle("Switzerland")+
  theme(axis.title.y = element_blank())+
  xlim(-0.2,0.2)+
  scale_color_manual(name="Group",values=cpal, guide = guide_legend(reverse = TRUE))+
  theme_bw()+
  geom_vline(xintercept=0, linetype="dotted")


quartz(width=7, height=5.5)
grid.arrange(uspartisan,swisspartisan, nrow=1)



dev.copy2pdf(file=file.path(fig_dir, "partytreatmenteffects.pdf"))  # [fix 2]

# ------------------------- end of the posted script --------------------------
graphics.off()   # close the off-screen pages opened by the stand-in above
