source("Functions.r")

library(lme4)



# Run 1-Data_plots.r first to recreate criterion_ratings_all.csv.
crit.dat <- read.csv(file="criterion_ratings_all.csv")
crit.dat$Model <- factor(crit.dat$Model, levels = c("GPT35", "GPT4", "Llama"))
crit.dat$ID <- factor(crit.dat$ID)
 
crit.lmm.fit.all.obj<-criterion.lmm.fit.all(dat=crit.dat)
crit.lmm.est.all.obj<-criterion.lmm.est.extract.all(obj=crit.lmm.fit.all.obj)


# Load the bootstrap results created by 3a-linux.boot.run.r.
load("crit.lmm.boot.obj.5000") 
  
tmp.5k.ci.pval.obj<-criterion.lmm.boot.result.compute(obj=crit.lmm.boot.obj.5000) 

tex.tab.output(mat=tmp.5k.ci.pval.obj$cc.ci.pvalue)
tex.tab.output(mat=tmp.5k.ci.pval.obj$gg.ci.pvalue)
tex.tab.output(mat=tmp.5k.ci.pval.obj$tot.ci.pvalue) 
 
 
 
###################################################################
## Rater variability analysis
# The individual-level file is included in this directory. It can be recreated
# in 1-Data_plots.r when the rating data are updated.

rater.dat <- read.csv(file="individual_ratings_all.csv")
rater.dat$Model <- factor(rater.dat$Model, levels = c("GPT35", "GPT4", "Llama"))
rater.dat$ID <- factor(rater.dat$ID)
rater.dat$Rater <- factor(rater.dat$Rater)


rater.eps.dat=rater.data.residual.cmpt(r.dat=rater.dat, f.obj=crit.lmm.fit.all.obj)

rater.eps.sum.of.sq.cmpt(dat=rater.eps.dat)
