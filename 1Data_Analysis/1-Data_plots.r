source("Functions.r")


# Read the rating data and prepare it for plotting.
dat.raw=data.read.raw()
gg.dat=data.clean(obj=dat.raw)

# Recreate individual_ratings_all.csv if the individual-level file needs to be updated.
# save.individual.scores(dat=gg.dat$g.uni.dat, filename="individual_ratings_all.csv")


save.criterion.scores(dat=gg.dat, filename="criterion_ratings_all.csv")

################################################################################

# Figure 3: total scores.
total.err.bar.plot(dat=gg.dat$ga.dat)

total.hist.plot(dat=gg.dat$ga.dat)

##############
# Group-level means.
group.mean.summary(dat=gg.dat)

##########################################

# Figure 4: group scores.

two.group.bar.err.plot(dat=gg.dat)


########
# Figures 5 and 6: criterion-level means and SDs.
######################################################
# Write the criterion-level means to ind_mean.csv.
ind.crt.mean.std.cmpt(dat=gg.dat, type="mean")

# Write the criterion-level SDs to ind_sd.csv.
ind.crt.mean.std.cmpt(dat=gg.dat, type="sd")

# Run 2-Radar_plot.py to make Figures 5 and 6.

#########################################################
# Supplementary Figure 1: group-score histograms.

ind.hist.plot(dat=gg.dat$g1a.dat, yvar="C1", bw=1/5, my.xlab="Rating Score (Rescaled to 5)", my.title=gg.dat$gg.crt.names[1], ss=5)

ind.hist.plot(dat=gg.dat$g2a.dat, yvar="C2", bw=1/2, my.xlab="Rating Score (Rescaled to 5)", my.title=gg.dat$gg.crt.names[2], ss=2)
 
 
ind.hist.plot(dat=gg.dat$g3a.dat, yvar="C3", bw=1/3, my.xlab="Rating Score (Rescaled to 5)", my.title=gg.dat$gg.crt.names[3], ss=3)
  
  
  
############################################################
# Supplementary Figure 2: criterion-score histograms.

ind.hist.plot(dat=gg.dat$g1a.dat, yvar="C1_1", bw=0.25, my.xlab="Rating Score (Out of 5)", my.title=paste0("Q1: ", gg.dat$crt.names[1]))
  
ind.hist.plot(dat=gg.dat$g1a.dat, yvar="C1_2", bw=0.25, my.xlab="Rating Score (Out of 5)", my.title=paste0("Q2: ", gg.dat$crt.names[2]))
 
ind.hist.plot(dat=gg.dat$g1a.dat, yvar="C1_3", bw=0.25, my.xlab="Rating Score (Out of 5)", my.title=paste0("Q3: ", gg.dat$crt.names[3]))

ind.hist.plot(dat=gg.dat$g1a.dat, yvar="C1_4", bw=0.25, my.xlab="Rating Score (Out of 5)", my.title=paste0("Q4: ", gg.dat$crt.names[4]))
 
ind.hist.plot(dat=gg.dat$g1a.dat, yvar="C1_5", bw=0.25, my.xlab="Rating Score (Out of 5)", my.title=paste0("Q5: ", gg.dat$crt.names[5]))

ind.hist.plot(dat=gg.dat$g2a.dat, yvar="C2_1", bw=0.25, my.xlab="Rating Score (Out of 5)", my.title=paste0("Q6: ", gg.dat$crt.names[6]))

ind.hist.plot(dat=gg.dat$g2a.dat, yvar="C2_2", bw=0.25, my.xlab="Rating Score (Out of 5)", my.title=paste0("Q7: ", gg.dat$crt.names[7]))

ind.hist.plot(dat=gg.dat$g3a.dat, yvar="C3_1", bw=0.25, my.xlab="Rating Score (Out of 5)", my.title=paste0("Q8: ", gg.dat$crt.names[8]))
  
ind.hist.plot(dat=gg.dat$g3a.dat, yvar="C3_2", bw=0.25, my.xlab="Rating Score (Out of 5)", my.title=paste0("Q9: ", gg.dat$crt.names[9]))
 
ind.hist.plot(dat=gg.dat$g3a.dat, yvar="C3_3", bw=0.25, my.xlab="Rating Score (Out of 5)", my.title=paste0("Q10: ", gg.dat$crt.names[10]))

################################################################################
