# Try adding out-degree 2 (step 10) and in-degree 2 (step 11) to the reported fit
# (refit-ergm412-orig-init, step 9). Same settings as the paper's steps 2-9.
# Each step starts from a network simulated from the previous fit, checked first.

library(renv)
renv::activate()

library(network)
library(ergm)
library(ergm.userterms.hepcep) # dnf term
library(here)

set.seed(20261213)
run_label <- "refit-ergm412-orig-init"
out_dir <- here("fit-ergms", "out", "try-degree2")
dir.create(out_dir, showWarnings = FALSE)

# Step 9 fit and targets ----------
fit_env <- new.env() # keep the saved workspace (incl. its own out_dir) separate
load(here("fit-ergms", "out", run_label, paste0(run_label, ".RData")), envir = fit_env)
fit9 <- fit_env$fit.stepwise.dnf.odeg.01.indeg
environment(fit9$formula) <- fit_env

dd <- readRDS(here("fit-ergms", "out", "processed_data.rds"))
targets <- setNames(fit9$target.stats, names(coef(fit9)))
targets["odegree2"] <- dd$outdegree_data$mean_n[3]
targets["idegree2"] <- dd$indegree_data$mean_n[3]

ctrl <- control.ergm(
  main.method = "Stochastic-Approximation",
  MCMC.interval = 1e6,
  MCMC.samplesize = 1e6,
  MCMLE.termination = "Hotelling",
  MCMC.effectiveSize = NULL,
  SAN = control.san(SAN.maxit = 500, SAN.nsteps = 1e8)
)

# Edges and persons at degree 0-4, against targets ----------
check_net <- function(nw, label) {
  s <- summary(nw ~ edges + idegree(0:4) + odegree(0:4))
  tg <- c(edges = targets[["edges"]],
          setNames(dd$indegree_data$mean_n[1:5], paste0("idegree", 0:4)),
          setNames(dd$outdegree_data$mean_n[1:5], paste0("odegree", 0:4)))[names(s)]
  cat("\n==", label, "==\n")
  print(round(rbind(simulated = s, target = tg, pct_diff = 100 * (s - tg) / tg), 1))
  invisible(s)
}

# Add one term to the previous fit, starting from start_net ----------
fit_step <- function(prev_fit, start_net, add, label) {
  e <- new.env(parent = fit_env)
  e$start_net <- start_net
  rhs <- paste(deparse(prev_fit$formula[[3]], width.cutoff = 500), collapse = " ")
  f <- as.formula(paste("start_net ~", rhs, "+", add), env = e)
  tgt <- targets[names(summary(f))] # match targets to statistics by name
  stopifnot(!anyNA(tgt))
  cat("\n== Fitting", label, "==\n")
  print(tgt)
  fit <- ergm(f, target.stats = tgt, eval.loglik = FALSE, control = ctrl)
  saveRDS(fit, file.path(out_dir, paste0("fit_", label, ".rds")))
  print(summary(fit))
  fit
}

# Step 9: checked starting network ----------
net9 <- simulate(fit9, nsim = 1)
check_net(net9, "step 9 network (start for step 10)")

# Step 10: + out-degree 2 ----------
fit10 <- fit_step(fit9, net9, "odegree(2)", "step10_odeg2")
net10 <- simulate(fit10, nsim = 1)
saveRDS(net10, file.path(out_dir, "net_step10.rds"))
check_net(net10, "step 10 network (start for step 11)")

# Step 11: + in-degree 2 ----------
fit11 <- fit_step(fit10, net10, "idegree(2)", "step11_indeg2")
net11 <- simulate(fit11, nsim = 1)
saveRDS(net11, file.path(out_dir, "net_step11.rds"))
check_net(net11, "step 11 network")

sessionInfo()
