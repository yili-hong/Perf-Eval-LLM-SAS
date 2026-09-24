source("Functions.r")

library(lme4)

# Run 1-Data_plots.r first to recreate criterion_ratings_all.csv.
crit.dat <- read.csv(file="criterion_ratings_all.csv")
crit.dat$Model <- factor(crit.dat$Model, levels = c("GPT35", "GPT4", "Llama"))
crit.dat$ID <- factor(crit.dat$ID)

crit.lmm.fit.all.obj<-criterion.lmm.fit.all(dat=crit.dat)

crit.lmm.boot.obj.5000<-criterion.lmm.boot.multiple.run(obj=crit.lmm.fit.all.obj, B=5000, B.sd=500)

save(crit.lmm.boot.obj.5000, file = "crit.lmm.boot.obj.5000")

q("no")
