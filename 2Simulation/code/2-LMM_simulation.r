################################################################################
## 2-LMM_simulation.r
##
## Sets up the simulation: fits the LMM to the real data (using
## functions in Functions.r), then defines
##   build.beta.list.scenario() : true betas for each scenario
##   sim.truth.cc()             : true values of the 30 contrasts
##   sim.score.cc()             : V, R, S, FDP, TPP of BH, BY, RSW for one rep
##
## Run from 2Simulation/code/. Functions.r and criterion_ratings_all.csv are
## in the 1Data_Analysis folder (DATA.DIR below).
## criterion_ratings_all.csv is created by 1Data_Analysis/1-Data_plots.r.
################################################################################

DATA.DIR <- "../../1Data_Analysis"

source(file.path(DATA.DIR, "Functions.r"))
source("1-LMM_simdata_generation.R")
library(lme4)

## Fit the LMM on the real data. The fitted objects are the templates for the simulated data.
crit.dat <- read.csv(file = file.path(DATA.DIR, "criterion_ratings_all.csv"))
crit.dat$Model <- factor(crit.dat$Model, levels = c("GPT35", "GPT4", "Llama"))
crit.dat$ID    <- factor(crit.dat$ID)

crit.lmm.fit.all.obj <- criterion.lmm.fit.all(dat = crit.dat)
crit.lmm.est.all.obj <- criterion.lmm.est.extract.all(obj = crit.lmm.fit.all.obj)


## True betas for each scenario.
##   null     : all model offsets are 0 (q0 = 30)
##   moderate : criteria in alt.idx get offsets (delta.mod, 2*delta.mod)
##   strong   : criteria in alt.idx get offsets (delta.strong, 2*delta.strong)
## Intercepts are always the fitted ones from the real data.
## With offsets (d, 2d), the three contrasts M2-M1, M3-M1, M3-M2 are
## d, 2d, d, so all three are non-null.
build.beta.list.scenario <- function(e.obj, n.crit, alt.idx,
                                     scenario = c("null", "moderate", "strong"),
                                     delta.mod = 0.3, delta.strong = 1.0){
  scenario <- match.arg(scenario)
  bl <- lapply(e.obj$est.obj, function(z) as.numeric(z$betas))

  d <- if(scenario == "moderate") delta.mod else delta.strong
  for(i in 1:n.crit){
    if(scenario != "null" && i %in% alt.idx){
      bl[[i]][2:3] <- c(d, 2 * d)
    } else {
      bl[[i]][2:3] <- 0
    }
  }
  bl
}


## True values of the 30 contrasts (3 per criterion) and which are null.
sim.truth.cc <- function(f.obj, beta.list, tol = 1e-12){
  crit.names <- f.obj$crit.names
  kk <- length(crit.names)

  Cmat <- matrix(c(0,  1, 0,
                   0,  0, 1,
                   0, -1, 1), nrow = 3, byrow = TRUE)
  cc.lab   <- c("M2vsM1", "M3vsM1", "M3vsM2")
  cc.names <- paste0(rep(crit.names, each = length(cc.lab)), ":",
                     rep(cc.lab, kk))

  true.val <- unlist(lapply(1:kk, function(i) as.vector(Cmat %*% beta.list[[i]])))

  data.frame(para = cc.names, true.val = true.val,
             is.null.true = as.numeric(abs(true.val) <= tol),
             stringsAsFactors = FALSE)
}


## Score one replication against the truth.
##   ci.pval.obj : output of criterion.lmm.boot.result.compute()
## Returns one row per procedure with V, R, S, q1, FDP = V/max(R,1),
## TPP = S/max(q1,1).
sim.score.cc <- function(ci.pval.obj, truth){
  cc  <- ci.pval.obj$cc.ci.pvalue
  ord <- match(cc$para, truth$para)
  if(any(is.na(ord))) stop("Contrast names in results do not match truth.")

  is.null.true <- truth$is.null.true[ord]
  is.alt.true  <- 1 - is.null.true
  q1 <- sum(is.alt.true)

  procs <- c("BH", "BY", "RSW")
  out <- do.call(rbind, lapply(procs, function(p){
    rej <- cc[[p]]
    V <- sum(rej == 1 & is.null.true == 1)
    R <- sum(rej == 1)
    S <- sum(rej == 1 & is.alt.true == 1)
    data.frame(proc = p, V = V, R = R, S = S, q1 = q1,
               FDP = V / max(R, 1), TPP = S / max(q1, 1),
               stringsAsFactors = FALSE)
  }))
  out
}
