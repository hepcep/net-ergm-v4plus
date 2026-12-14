# Test the step 11 fit (degrees 0-2 in both directions) on 20 simulated networks:
# (1) all fitted targets, (2) degrees 0-10 against targets and the reported model (step 9).

library(renv)
renv::activate()

library(network)
library(ergm)
library(ergm.userterms.hepcep) # dnf term
library(here)

set.seed(20261214)
out_dir <- here("fit-ergms", "out", "try-degree2")
fit11 <- readRDS(file.path(out_dir, "fit_step11_indeg2.rds"))
dd <- readRDS(here("fit-ergms", "out", "processed_data.rds"))
nsim <- 20

sims <- simulate(fit11, nsim = nsim) # as for the reported model
saveRDS(sims, file.path(out_dir, "sims_step11_20.rds"))

# (1) Fitted targets ----------
targets <- setNames(fit11$target.stats, names(coef(fit11)))
s <- t(sapply(sims, function(nw) summary(fit11$formula, basis = nw)))
fit_tab <- data.frame(target = targets, sim_mean = colMeans(s),
                      q025 = apply(s, 2, quantile, 0.025), q975 = apply(s, 2, quantile, 0.975))
fit_tab$pct_diff <- 100 * (fit_tab$sim_mean - fit_tab$target) / fit_tab$target
fit_tab$in_95 <- with(fit_tab, target >= q025 & target <= q975)
write.csv(fit_tab, file.path(out_dir, "test-targets-step11.csv"))
cat("\n== Fitted targets, step 11 ==\n"); print(round(fit_tab[, -6], 1)); print(table(fit_tab$in_95))

# (2) Degrees 0-10, step 11 vs. reported model ----------
step9 <- read.csv(here("appendix-ergm-diagnostics", "degree-distribution.csv"))
deg <- rbind(
  data.frame(direction = "In-degree", degree = 0:10,
             step11 = colMeans(t(sapply(sims, function(nw) summary(nw ~ idegree(0:10)))))),
  data.frame(direction = "Out-degree", degree = 0:10,
             step11 = colMeans(t(sapply(sims, function(nw) summary(nw ~ odegree(0:10)))))))
deg <- merge(step9[, c("direction", "degree", "target", "sim_mean")], deg)
names(deg)[names(deg) == "sim_mean"] <- "step9"
deg$pct_step9 <- 100 * (deg$step9 - deg$target) / deg$target
deg$pct_step11 <- 100 * (deg$step11 - deg$target) / deg$target
write.csv(deg, file.path(out_dir, "test-degrees-step11.csv"), row.names = FALSE)
cat("\n== Degrees 0-10: target, reported model (step 9), step 11 ==\n"); print(round(deg[, -1], 1))

sessionInfo()
