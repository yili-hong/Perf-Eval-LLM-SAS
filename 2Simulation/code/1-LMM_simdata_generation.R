################################################################################
## 1-LMM_simdata_generation.R
##
## Data generation for the simulation study.
##
## Scores are truncated to [0, 5], and truncation makes the variance smaller.
## So we inflate the input variances so that the variance after truncation is
## close to the real-data variance. The inflation factor only depends on the true
## betas, so we compute it once per scenario (compute.trunc.factors) and
## reuse it in every replication (criterion.lmm.data.sim).
##
## Q4 and Q5 (C1_4, C1_5) have almost no task-to-task variation in the real
## data, and resampling their own task effects gives LMM fits that fail.
## For these two criteria we borrow the shape of the task effects from
## Q1 to Q3 (C1_1, C1_2, C1_3) and use the median task variance of Q1 to Q3.
##
## Only defines functions; it is sourced by 2-LMM_simulation.r. The inputs
## f.obj and e.obj are the outputs of criterion.lmm.fit.all() and
## criterion.lmm.est.extract.all() in 1Data_Analysis/Functions.r.
################################################################################


## Pool of standardized task effects from the donor criteria (Q1 to Q3),
## and the median of their task variances.
build.donor <- function(e.obj, crit.names, degenerate.crit, donor.crit){
  est.obj <- e.obj$est.obj
  if(!any(degenerate.crit %in% crit.names)) return(list(pool = NULL, var = NA))

  donor.crit <- donor.crit[donor.crit %in% crit.names]
  if(length(donor.crit) == 0) stop("No donor.crit found in crit.names.")

  pool <- unlist(lapply(donor.crit, function(k){
    u <- est.obj[[which(crit.names == k)]]$task_eff_adj
    s <- sd(u)
    if(s <= 0) numeric(0) else u / s
  }))
  if(length(pool) == 0) stop("Donor pool is empty.")

  dvar <- median(sapply(donor.crit, function(k){
    var(est.obj[[which(crit.names == k)]]$task_eff_adj)
  }))
  list(pool = pool, var = dvar)
}


## Input variances for each criterion, adjusted for truncation at 0 and 5.
## Run once per scenario (once per beta.list).
##
##   f.obj, e.obj : fitted real-data objects from Functions.r
##   beta.list    : list of true betas, one c(Intercept, GPT4, Llama) per criterion
##   shrink.w     : weight on the criterion's own task variance for Q4/Q5
##                  (0 = use the donor variance only)
##   n.big        : size of the large sample used to measure the truncation effect
##
## For each criterion we simulate one big sample at the target variances,
## truncate it to [0, 5], and take factor = target / variance after truncation.
## The factor is capped at 20.
compute.trunc.factors <- function(f.obj, e.obj, beta.list,
                                  degenerate.crit = c("C1_4", "C1_5"),
                                  donor.crit      = c("C1_1", "C1_2", "C1_3"),
                                  shrink.w        = 0,
                                  truncate        = TRUE,
                                  n.big           = 60000,
                                  seed            = 1){
  crit.names <- f.obj$crit.names
  est.obj    <- e.obj$est.obj
  mm         <- length(crit.names)
  models     <- c("GPT35", "GPT4", "Llama")

  don <- build.donor(e.obj, crit.names, degenerate.crit, donor.crit)

  # standardized draws (mean 0, sd 1)
  shape.task <- function(crit.name, own, n){
    if(crit.name %in% degenerate.crit){
      z <- sample(don$pool, n, TRUE)
    } else {
      z <- sample(own, n, TRUE); z <- z / sd(z)
    }
    z - mean(z)
  }
  shape.eps <- function(own, n){
    z <- sample(own, n, TRUE); z <- z / sd(z); z - mean(z)
  }

  set.seed(seed)
  task.in <- eps.in <- numeric(mm)
  names(task.in) <- names(eps.in) <- crit.names

  for(i in 1:mm){
    crit.name <- crit.names[i]
    betas     <- beta.list[[i]]
    task.adj  <- est.obj[[i]]$task_eff_adj
    eps.adj   <- est.obj[[i]]$eps_adj

    # target variances
    own.task    <- var(task.adj)
    task.target <- if(crit.name %in% degenerate.crit)
      shrink.w * own.task + (1 - shrink.w) * don$var else own.task
    eps.target  <- var(eps.adj)

    if(!truncate){
      task.in[i] <- task.target
      eps.in[i]  <- eps.target
      next
    }

    model.mean <- c(GPT35 = betas[1],
                    GPT4  = betas[1] + betas[2],
                    Llama = betas[1] + betas[3])

    # big sample at the target variances, then truncate to [0, 5]
    mu    <- model.mean[sample(models, n.big, replace = TRUE)]
    ntask <- max(round(n.big / 3), 2)
    u <- rep(shape.task(crit.name, task.adj, ntask) * sqrt(task.target),
             length.out = n.big)
    e <- shape.eps(eps.adj, n.big) * sqrt(eps.target)

    y <- as.vector(mu) + u + e
    y[y < 0] <- 0; y[y > 5] <- 5
    realized <- var(y)

    fac <- if(realized > 1e-8) (task.target + eps.target) / realized else 1
    fac <- min(fac, 20)

    task.in[i] <- task.target * fac
    eps.in[i]  <- eps.target  * fac
  }

  list(task.in = task.in, eps.in = eps.in,
       donor.pool = don$pool, degenerate.crit = degenerate.crit)
}


## Generate one simulated data set.
##
##   tf    : output of compute.trunc.factors() for the same beta.list
##   t.new : number of tasks (NULL = same as the real data)
##
## Task effects and residuals are resampled from the fitted ones (so the
## shape is kept), standardized, and scaled to the variances in tf.
## Returns a data frame with columns ID, Model, Criterion, Score, ready
## for criterion.lmm.fit.all().
criterion.lmm.data.sim <- function(f.obj, e.obj, beta.list, tf,
                                   t.new = NULL, truncate = TRUE){
  crit.names <- f.obj$crit.names
  est.obj    <- e.obj$est.obj
  mm         <- length(crit.names)
  models     <- c("GPT35", "GPT4", "Llama")

  if(length(beta.list) != mm) stop("beta.list length must be ", mm, ".")

  res <- NULL
  for(i in 1:mm){
    crit.name <- crit.names[i]
    task.adj  <- est.obj[[i]]$task_eff_adj
    eps.adj   <- est.obj[[i]]$eps_adj
    betas     <- beta.list[[i]]

    tt        <- if(is.null(t.new)) length(task.adj) else t.new
    ID.vec    <- rep(1:tt, each = length(models))
    Model.vec <- rep(models, times = tt)

    model.mean <- c(GPT35 = betas[1],
                    GPT4  = betas[1] + betas[2],
                    Llama = betas[1] + betas[3])
    mu.fixed <- model.mean[Model.vec]

    # task effects: donor pool for Q4/Q5, own effects otherwise
    if(crit.name %in% tf$degenerate.crit){
      z <- sample(tf$donor.pool, tt, replace = TRUE)
    } else {
      z <- sample(task.adj, tt, replace = TRUE); z <- z / sd(z)
    }
    z <- z - mean(z)
    task.star <- z * sqrt(tf$task.in[crit.name])

    # residuals
    ze <- sample(eps.adj, length(mu.fixed), replace = TRUE); ze <- ze / sd(ze)
    ze <- ze - mean(ze)
    eps.star <- ze * sqrt(tf$eps.in[crit.name])

    # same task effect for all three models
    y.star <- as.vector(mu.fixed) + rep(task.star, each = length(models)) + eps.star
    if(truncate){ y.star[y.star < 0] <- 0; y.star[y.star > 5] <- 5 }

    res <- rbind(res, data.frame(ID = ID.vec, Model = Model.vec,
                                 Criterion = crit.name, Score = y.star))
  }

  row.names(res) <- NULL
  res$Model <- factor(res$Model, levels = models)
  res$ID    <- factor(res$ID)
  res
}
