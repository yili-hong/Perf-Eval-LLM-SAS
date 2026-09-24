#!/usr/bin/env Rscript
################################################################################
## 4-run_parallel_sim.R
##
## Runs the full simulation. Every (setting, replication) pair is one job,
## and the jobs are run in parallel with mclapply.
##
## Run from 2Simulation/code/ (fdr_sim_run.sh does this).
## Usage (all arguments are optional, key=value):
##   Rscript 4-run_parallel_sim.R workers=32 "outdir=../results/simulation results" \
##       N_rep=200 B=500 B_sd=100 scenarios=null,moderate,strong \
##       t_set=100,200,350,500 seed=321 prefix=FDR_sim
##
## Output in outdir:
##   <prefix>_raw.csv   one row per (setting, rep, procedure) with V, R, S, q1,
##                      FDP, TPP. Replications whose LMM fit fails are dropped.
## FDR and power are computed from these files by 5-analyze_FDR_sim.R.
################################################################################

## ---- arguments ----
args <- commandArgs(trailingOnly = TRUE)
kv <- list()
for(a in args){
  sp <- strsplit(a, "=", fixed = TRUE)[[1]]
  if(length(sp) == 2) kv[[sp[1]]] <- sp[2]
}
getopt <- function(name, default) if(!is.null(kv[[name]])) kv[[name]] else default

workers  <- as.integer(getopt("workers", "32"))
outdir   <- getopt("outdir", "../results/simulation results")
N.rep    <- as.integer(getopt("N_rep", "200"))
B        <- as.integer(getopt("B",     "500"))
B.sd     <- as.integer(getopt("B_sd",  "100"))
seed0    <- as.integer(getopt("seed",  "321"))
prefix   <- getopt("prefix", "FDR_sim")
scen.set <- trimws(strsplit(getopt("scenarios", "null,moderate,strong"), ",")[[1]])
t.set    <- as.numeric(strsplit(getopt("t_set", "100,200,350,500"), ",")[[1]])

dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
cat("[INFO] workers =", workers, " N.rep =", N.rep,
    " B =", B, " B.sd =", B.sd, " seed =", seed0, "\n")
cat("[INFO] scenarios =", paste(scen.set, collapse = ","),
    " | t =", paste(t.set, collapse = ","), "\n")

## ---- load code ----
suppressMessages({
  library(parallel)
  source("2-LMM_simulation.r")
  source("3-Sim_Montecarlo.R")
})

## ---- settings ----
settings.grid <- expand.grid(t = t.set, scenario = scen.set,
                             stringsAsFactors = FALSE)
n.set <- nrow(settings.grid)
cat("[INFO]", n.set, "settings x", N.rep, "reps =", n.set * N.rep, "jobs\n")

## Criteria with non-null contrasts in the moderate and strong scenarios
## (2nd, 6th and 8th criteria in crit.names).
alt.idx <- c(2, 6, 8)
n.crit  <- length(crit.lmm.fit.all.obj$crit.names)

## True betas, truth table and truncation factors for each setting.
## These do not change across reps, so compute them once here.
set.info <- lapply(1:n.set, function(s){
  srow <- settings.grid[s, , drop = FALSE]
  bl   <- build.beta.list.scenario(e.obj = crit.lmm.est.all.obj, n.crit = n.crit,
                                   alt.idx = alt.idx, scenario = srow$scenario,
                                   delta.mod = 0.3, delta.strong = 1.0)
  list(beta.list = bl,
       truth     = sim.truth.cc(f.obj = crit.lmm.fit.all.obj, beta.list = bl),
       tf        = compute.trunc.factors(f.obj = crit.lmm.fit.all.obj,
                                         e.obj = crit.lmm.est.all.obj,
                                         beta.list = bl),
       t.new     = srow$t,
       label     = as.list(srow))
})

## ---- run all jobs ----
jobs <- expand.grid(s = 1:n.set, rep = 1:N.rep)

do.job <- function(j){
  s  <- jobs$s[j]
  r  <- jobs$rep[j]
  si <- set.info[[s]]
  set.seed(seed0 + 1000 * s + r)   # seed depends on the row of settings.grid

  out <- run.one.rep(f.obj = crit.lmm.fit.all.obj, e.obj = crit.lmm.est.all.obj,
                     beta.list = si$beta.list, truth = si$truth, tf = si$tf,
                     t.new = si$t.new, B = B, B.sd = B.sd)
  if(is.null(out)) return(NULL)

  for(nm in names(si$label)) out[[nm]] <- si$label[[nm]]
  out$setting <- s
  out$rep     <- r
  out
}

t0 <- Sys.time()
res.list <- mclapply(1:nrow(jobs), do.job, mc.cores = workers)
cat("[INFO] all jobs done in",
    round(difftime(Sys.time(), t0, units = "hours"), 2), "hours\n")

## ---- save raw results ----
raw <- do.call(rbind, res.list[!sapply(res.list, is.null)])
write.csv(raw, file.path(outdir, paste0(prefix, "_raw.csv")), row.names = FALSE)
cat("[INFO] usable reps per setting:\n")
print(table(raw$setting[raw$proc == "BH"]))
cat("[INFO] finished at", format(Sys.time()), "\n")
