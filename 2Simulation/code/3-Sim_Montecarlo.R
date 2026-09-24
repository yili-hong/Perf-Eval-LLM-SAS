################################################################################
## 3-Sim_Montecarlo.R
##
## One replication of the simulation:
##   simulate data -> fit LMM -> bootstrap -> BH / BY / RSW -> score.
## The fit, bootstrap and test steps call functions in 1Data_Analysis/Functions.r.
## Only defines run.one.rep(); it is sourced by 4-run_parallel_sim.R.
################################################################################

if(!exists("crit.lmm.fit.all.obj") || !exists("sim.truth.cc")){
  source("2-LMM_simulation.r")
}


## f.obj, e.obj : real-data fitted objects (templates)
## beta.list    : true betas for this setting
## truth        : output of sim.truth.cc()
## tf           : output of compute.trunc.factors(), computed once per setting
## t.new        : number of tasks
## B, B.sd      : outer and inner bootstrap sizes passed to
##                criterion.lmm.boot.multiple.run() (paper: 500 and 100)
##
## Returns the output of sim.score.cc(), or NULL if the LMM fit does not
## converge or any step gives an error. NULL reps are dropped later.
run.one.rep <- function(f.obj, e.obj, beta.list, truth, tf,
                        t.new = NULL, B = 500, B.sd = 100){
  sim.dat <- criterion.lmm.data.sim(f.obj = f.obj, e.obj = e.obj,
                                    beta.list = beta.list, tf = tf,
                                    t.new = t.new, truncate = TRUE)

  tryCatch({
    sim.fit <- criterion.lmm.fit.all(dat = sim.dat)
    if(!sim.fit$overall.conv.status){
      NULL
    } else {
      sim.boot <- criterion.lmm.boot.multiple.run(obj = sim.fit, B = B, B.sd = B.sd)
      sim.res  <- criterion.lmm.boot.result.compute(obj = sim.boot)
      sim.score.cc(ci.pval.obj = sim.res, truth = truth)
    }
  },
  error = function(e){
    message("  rep failed: ", conditionMessage(e))
    NULL
  })
}
