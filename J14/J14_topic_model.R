# =============================================================================
# Topic model (Figure 8) for:
#   Mildenberger, M. and Tingley, D. (2019). "Beliefs about climate beliefs: The
#   importance of second-order opinions for climate politics."
#   British Journal of Political Science 49(4): 1279-1307.
#   doi:10.1017/S0007123417000321
#
# This is the posted script (stmBJPS.R) with the changes needed for it to run on
# any computer and to draw Figure 8 as published. Every change is marked with a
# tag of the form "# [fix N]":
#
#   [fix 1]  The data files are read from a folder named data/ beside this
#            script. The posted script pointed to a folder that exists only on
#            the computer it was written on.
#   [fix 2]  The posted script fitted the model again and saved it over the
#            fitted model that was posted. With current versions of the stm
#            package a new fit gives different topics from the 2017 one, so the
#            figure would no longer match the paper. This version loads the
#            posted fitted model and leaves the fitting lines switched off.
#   [fix 3]  The figure is written to figures/Figure8_topic_model.pdf. In the
#            posted script the lines that save it were switched off.
#
# One thing in print does not match what this script draws. In the two lower
# panels, the quantity plotted is respondents who do NOT think climate change is
# happening minus respondents who do, so a positive value marks a topic more
# common among those who do not. The axis label, footnote 91 and the legend of
# those two panels read the other way round. The lines are left as posted, with
# a note where they occur.
#
# HOW TO RUN
#   1. Put these two posted files in a folder named data/ beside this script:
#        STMReplication-BJPS.RData      (the answers and respondent covariates)
#        happenPeopleNew.RData          (the fitted model)
#   2. From this folder, run:   Rscript J14_topic_model.R
#   3. One figure is saved in figures/.
#
# NEEDS  R with the package stm. Checked with R 4.5.1 and stm 1.3.8 on
#        7 December 2026.
# =============================================================================


rm(list=ls())
library(stm)

data_dir <- "data"       # [fix 1] where the posted data files are
fig_dir  <- "figures"    # [fix 3] where the figure is written
dir.create(fig_dir, showWarnings = FALSE)
set.seed(20261207)       # the intervals in the figure come from simulation draws; this makes a rerun repeatable

# [fix 1] the posted script set a working folder here; data are now read from data_dir
load(file.path(data_dir, "STMReplication-BJPS.RData"))   # [fix 1]

temp<-textProcessor(documents=temp1$textcontent,metadata=temp1)
meta<-temp$meta
vocab<-temp$vocab
docs<-temp$documents
out <- prepDocuments(docs, vocab, meta)
docs<-out$documents
vocab<-out$vocab
meta <-out$meta


# [fix 2] switched off, see the note at the top:  z<-stm(docs,vocab,K=7, prevalence=~textcondition*happenBIN,data=meta, init.type="Spectral")
# [fix 2] switched off, see the note at the top:  save(z,meta,file="happenPeopleNew.RData")

load(file.path(data_dir, "happenPeopleNew.RData"))   # [fix 1] [fix 2] the posted fitted model

prep<-estimateEffect(~textcondition*happenBIN,stmobj=z,metadata=meta )

m1<-c("Topic 1: Scientific Evidence","Topic 2: Liberal Agenda/Hoax","Topic 3: Geological Evidence","Topic 4: Change is Normal","Topic 5: Role of Carbon Dioxide","Topic 6: Weather is Cyclical","Topic 7: Natural Changes")
pdf(file.path(fig_dir, "Figure8_topic_model.pdf"),width=16,height=16)   # [fix 3]
par(mfrow=c(2,2),mar=c(5,5.1,2,1),oma=c(1,1,0,0))
plot(z,type="labels",labeltype="frex",main="Topics with Exclusive Words",topic.names=m1, text.cex=1.5, n=15, width=70)
plot(prep,"textcondition",method="difference",cov.value1="happenPEOPLE",cov.value2="nohappenPEOPLE",verbose.labels=F,main="Talk about CC Happening vs. Not Happening" ,xlab="- CC Not Happening + CC Happening")
# NOTE: cov.value1=0, cov.value2=1 draws (does not think it is happening) minus (thinks it is happening).
plot(prep,"happenBIN",method="difference",cov.value1=0,cov.value2=1,moderator="textcondition", moderator.value="happenPEOPLE", verbose.labels=F,main="Talk about Climate Change Happening",xlab="Respondent View: - CC Not Happening + CC Happening")
plot(prep,"happenBIN",method="difference",cov.value1=0,cov.value2=1,moderator="textcondition", moderator.value="nohappenPEOPLE", verbose.labels=F,main="Talk about Climate Change Not Happening",xlab="Respondent View: - CC Not Happening + CC Happening")
dev.off()   # [fix 3]
