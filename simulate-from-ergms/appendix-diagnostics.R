# Appendix diagnostics for the final model (refit-ergm412-orig-init).
# Outputs (in appendix-ergm-diagnostics/):
#   violins-all.pdf     100 simulated networks vs. target, all 29 statistics
#   mcmc-trace.pdf      trace of the 1,000 draws from the last estimation phase
#   mcmc-density.pdf    density of the same draws
#   diagnostics.csv     one row per statistic (labels, targets, MCMC and simulation summaries)

library(renv)
renv::activate()

library(network)
library(ergm)
library(ergm.userterms.hepcep) # dnf term
library(coda)
library(ggplot2)
library(qs)
library(here)

run_label <- "refit-ergm412-orig-init"
out_dir <- here("appendix-ergm-diagnostics")
dir.create(out_dir, showWarnings = FALSE)

# Fit and simulated networks ----------
fit_env <- new.env() # keep the saved workspace (incl. its own out_dir) separate
load(here("fit-ergms", "out", run_label, paste0(run_label, ".RData")), envir = fit_env)
fit <- fit_env$fit.stepwise.dnf.odeg.01.indeg
environment(fit$formula) <- fit_env # terms like idegree(indeg.terms) look up their arguments here
sims <- qread(here("simulate-from-ergms", "out", paste0(run_label, "_sim_results_100.qs")))

stat_names <- names(coef(fit))
stopifnot(length(fit$target.stats) == length(stat_names))
targets <- setNames(fit$target.stats, stat_names)

# Readable labels ----------
race <- c("1" = "White", "2" = "Black", "3" = "Hispanic", "4" = "Other")
sex <- c(M = "Male", F = "Female")
age <- c("1" = "Under 26", "0" = "26+")
label_stat <- function(s) {
  p <- strsplit(s, ".", fixed = TRUE)[[1]]
  arrow <- " to "
  if (s == "edges") return("Edges")
  if (grepl("^idegree", s)) return(paste("In-degree", sub("idegree", "", s)))
  if (grepl("^odegree", s)) return(paste("Out-degree", sub("odegree", "", s)))
  if (grepl("^mix.sex", s)) return(paste0("Sex: ", sex[p[3]], arrow, sex[p[4]]))
  if (grepl("^mix.young", s)) return(paste0("Age: ", age[p[3]], arrow, age[p[4]]))
  if (grepl("^mix.race", s)) return(paste0("Race: ", race[p[4]], arrow, race[p[5]]))
  if (grepl("^dnf", s)) return(paste0(ifelse(p[3] == "1", "Chicago", "Outside Chicago"),
                                      ", ", ifelse(p[4] == "n", "near", "far")))
  s
}
labels <- vapply(stat_names, label_stat, "")
lab_factor <- function(x) factor(labels[x], levels = labels)

# Statistics of the 100 simulated networks ----------
sim_stats <- t(sapply(sims, function(nw) summary(fit$formula, basis = nw)))
colnames(sim_stats) <- stat_names

# Draws recorded in the last estimation phase (deviations from target) ----------
draws <- as.matrix(as.mcmc.list(fit$sample)[[1]])[, stat_names]

# Diagnostics table ----------
geweke <- geweke.diag(as.mcmc(draws), frac1 = 0.1, frac2 = 0.5)$z
diag_tab <- data.frame(
  statistic = stat_names,
  label = labels,
  target = targets,
  mcmc_mean_dev = colMeans(draws),
  mcmc_pct_dev = 100 * colMeans(draws) / targets,
  mcmc_lag1_autocorr = autocorr.diag(as.mcmc(draws), lags = 1)[1, ],
  mcmc_geweke_z = geweke[stat_names],
  sim_mean = colMeans(sim_stats),
  sim_q025 = apply(sim_stats, 2, quantile, 0.025),
  sim_q975 = apply(sim_stats, 2, quantile, 0.975),
  sim_ess = effectiveSize(as.mcmc(sim_stats))[stat_names],
  row.names = NULL
)
diag_tab$sim_target_in_95 <- with(diag_tab, target >= sim_q025 & target <= sim_q975)
write.csv(diag_tab, file.path(out_dir, "diagnostics.csv"), row.names = FALSE)
print(diag_tab, digits = 3)

# Violin plots, all statistics ----------
sim_long <- data.frame(stat = rep(stat_names, each = nrow(sim_stats)),
                       value = as.vector(sim_stats))
sim_long$label <- lab_factor(sim_long$stat)
tgt_df <- data.frame(label = lab_factor(stat_names), target = targets)

p_violin <- ggplot(sim_long, aes(x = "", y = value)) +
  geom_violin(fill = "#66C2A5", colour = "grey30") +
  geom_hline(data = tgt_df, aes(yintercept = target), linewidth = 0.8) +
  facet_wrap(~label, scales = "free_y", ncol = 5) +
  labs(x = NULL, y = "Count across 100 simulated networks") +
  theme_minimal(base_size = 9) +
  theme(strip.text = element_text(face = "bold"), panel.grid.major.x = element_blank())
ggsave(file.path(out_dir, "violins-all.pdf"), p_violin, width = 10, height = 12)

# MCMC trace and density, all statistics ----------
draws_long <- data.frame(stat = rep(stat_names, each = nrow(draws)),
                         draw = rep(seq_len(nrow(draws)), times = ncol(draws)),
                         dev = as.vector(draws))
draws_long$label <- lab_factor(draws_long$stat)

p_trace <- ggplot(draws_long, aes(draw, dev)) +
  geom_line(linewidth = 0.2) +
  geom_hline(yintercept = 0, colour = "#E41A1C", linewidth = 0.4) +
  facet_wrap(~label, scales = "free_y", ncol = 5) +
  labs(x = "Draw (one every 1e6 proposals)", y = "Deviation from target") +
  theme_minimal(base_size = 9) + theme(strip.text = element_text(face = "bold"))
ggsave(file.path(out_dir, "mcmc-trace.pdf"), p_trace, width = 10, height = 12)

p_density <- ggplot(draws_long, aes(dev)) +
  geom_density(fill = "grey80") +
  geom_vline(xintercept = 0, colour = "#E41A1C", linewidth = 0.4) +
  facet_wrap(~label, scales = "free", ncol = 5) +
  labs(x = "Deviation from target", y = "Density") +
  theme_minimal(base_size = 9) + theme(strip.text = element_text(face = "bold"))
ggsave(file.path(out_dir, "mcmc-density.pdf"), p_density, width = 10, height = 12)

sessionInfo()
