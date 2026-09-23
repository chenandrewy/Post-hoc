# %% Setup ==============================================

# Andrew 2026 09
# Validates Code/helpers/integrate.r against closed forms and against simulate_fund().
#
# Run:     Rscript Code/tests/test_integrate.r   (from the repo root; ~5 min)
# Inputs:  Code/helpers/{setup,simulate,integrate}.r
# Outputs: console only. Section 1 stops on any failed identity; section 2
#          prints integration vs simulation side by side with Monte Carlo
#          standard errors so that differences can be judged. The standard
#          errors come from a handful of seeds, so they are rough; a few |z| > 3
#          is expected and the differences should still be tiny in levels.
#          Section 3 checks that the histogram integrator's bin probabilities
#          add up to type_moments() and track a simulated histogram.

pdf(NULL)
rm(list = ls())
library(here)
source(here("Code", "helpers", "setup.r"))
source(here("Code", "helpers", "simulate.r"))
source(here("Code", "helpers", "integrate.r"))
options(width = 200)

par0 <- illustration_parameters(n_theorist = 4000)
TOL <- 1e-6
INT_TOL <- list(rel.tol = 1e-8, abs.tol = 1e-12, subdivisions = 200L) # tight, for identities

check <- function(label, x, y = 0, tol = TOL) {
  err <- max(abs(x - y))
  cat(sprintf("%-60s max abs err = %.2e\n", label, err))
  if (!is.finite(err) || err > tol) stop("FAILED: ", label)
}

# %% 1. Internal identities ==============================

for (mu_sig in c(0.5, 1)) {
  # k = 1: the two methods pick the same idea
  tm <- type_moments(100, 1, mu_sig, par0$ep_sig, par0$h)
  check(sprintf("k = 1, ap == ph (mu_sig = %.1f)", mu_sig), tm$P[1], tm$P[2])
  check(sprintf("k = 1, ap == ph moments (mu_sig = %.1f)", mu_sig), tm$M[1], tm$M[2])

  # k = N: general threshold path vs the one-dimensional Gaussian formulas
  for (N in c(5, 100)) {
    a <- type_moments(N, N, mu_sig, par0$ep_sig, par0$h)
    b <- type_moments(N, N, mu_sig, par0$ep_sig, par0$h, force_general = TRUE)
    check(sprintf("k = N = %d, general == closed form (mu_sig = %.1f)", N, mu_sig),
      c(a$P, a$M), c(b$P, b$M))
  }

  # bounds and sanity for a mid-range k
  tm <- type_moments(100, 10, mu_sig, par0$ep_sig, par0$h)
  stopifnot(all(tm$P > 0 & tm$P < 1))
  stopifnot(tm$P[2] >= tm$P[1]) # ph publishes at least as often as ap
}

# identical admissible sets for both types: no Darwinian Learning
r <- integrate_fund(100, 4000, 0.5, 1, 1, qbad = 0.9, qgood = 0.9)
check("same sets => dlearn = 0", r$prop2$dlearn)
check("same sets => Pr_good_ph = Pr_good", r$litplussum$Pr_good[r$litplussum$type == "any"], 0.5)

# pooled identities
for (spec in list(list(), list(k_good = 1, k_bad = Inf), list(k_good = 5, k_bad = 50))) {
  r <- do.call(integrate_fund, c(as.list(par0), spec))
  lab <- if (length(spec)) paste(names(spec), unlist(spec), collapse = ", ") else "fraction spec"
  any <- r$litplussum %>% filter(type == "any")
  check(paste("type shares sum to one:", lab), any$Pr_good + any$Pr_bad, 1)
  check(paste("dEmu_ph = slearn - dlearn:", lab), r$prop2$dEmu_ph, r$prop2$slearn - r$prop2$dlearn)
  bytype <- r$litplussum %>% filter(type != "any") %>% group_by(method) %>% summarize(n = sum(n))
  check(paste("type counts add up:", lab), bytype$n, any$n)
}
cat("\nAll internal identities pass.\n\n")

# %% 2. Integration vs simulation ==============================

summarize_run <- function(sim) {
  sim$litplussum %>% filter(hurdle == "h", type == "any") %>%
    select(method, n, Emu, Pr_good) %>%
    pivot_wider(names_from = method, values_from = c(n, Emu, Pr_good)) %>%
    bind_cols(sim$prop2)
}

compare_one <- function(par, N, k_good = NULL, k_bad = NULL, nseed = 5) {
  temppar <- par
  temppar$n_ideas <- N
  args <- c(as.list(temppar), list(k_good = k_good, k_bad = k_bad))
  t_int <- system.time(int <- summarize_run(do.call(integrate_fund, args)))[["elapsed"]]
  sims <- lapply(seq_len(nseed), function(s) {
    set.seed(1027 + s)
    summarize_run(do.call(simulate_fund, args))
  }) %>% bind_rows()
  bind_rows(
    int %>% mutate(source = "integrate"),
    sims %>% summarize(across(everything(), mean)) %>% mutate(source = "sim mean"),
    sims %>% summarize(across(everything(), ~ sd(.x) / sqrt(nseed))) %>% mutate(source = "sim se")
  ) %>%
    mutate(n_ideas = N, mu_sig = par$mu_sig, secs_int = t_int,
      spec = if (is.null(k_good)) "fraction" else "fixed") %>%
    select(spec, mu_sig, n_ideas, source, everything())
}

grid <- expand_grid(mu_sig = c(0.5, 1), n_ideas = c(100, 200, 500), spec = c("fraction", "fixed"))
out <- lapply(seq_len(nrow(grid)), function(i) {
  g <- grid[i, ]
  cat(sprintf("comparing spec = %s, mu_sig = %.1f, N = %d\n", g$spec, g$mu_sig, g$n_ideas))
  par <- par0 %>% mutate(mu_sig = g$mu_sig)
  if (g$spec == "fraction") compare_one(par, g$n_ideas) else compare_one(par, g$n_ideas, k_good = 1, k_bad = Inf)
}) %>% bind_rows()

out %>%
  select(spec, mu_sig, n_ideas, source, dEmu_ph, slearn, dlearn, Emu_ap, Emu_ph, Pr_good_ap, Pr_good_ph, n_ap, n_ph, secs_int) %>%
  mutate(across(where(is.numeric), ~ signif(.x, 4))) %>%
  print(n = 200)

# z-scores of integration vs simulation mean
z <- out %>%
  select(spec, mu_sig, n_ideas, source, dEmu_ph, slearn, dlearn, Emu_ap, Emu_ph, Pr_good_ap, Pr_good_ph) %>%
  pivot_longer(-c(spec, mu_sig, n_ideas, source)) %>%
  pivot_wider(names_from = source, values_from = value) %>%
  mutate(z = (integrate - `sim mean`) / `sim se`)
cat("\nz-scores (integration - simulation mean) / simulation se:\n")
print(z %>% summarize(max_abs_z = max(abs(z), na.rm = TRUE), share_within_3 = mean(abs(z) < 3, na.rm = TRUE)))
print(z %>% arrange(desc(abs(z))) %>% head(10) %>% mutate(across(where(is.numeric), ~ signif(.x, 4))))

# %% 3. Histogram integrator ==============================
# type_hist works on fixed grids, so its totals should match type_moments to
# roughly the grid resolution (1e-4), not to the integrate() tolerance.
HIST_TOL <- 1e-3
for (k in c(1, 10, 100)) for (mu_sig in c(0.5, 1)) {
  th <- type_hist(100, k, mu_sig, par0$ep_sig, par0$h, muhat_binwidth = 0.25, mu_binwidth = 0.1)
  tm <- type_moments(100, k, mu_sig, par0$ep_sig, par0$h)
  tot <- th %>% group_by(method, var) %>% summarize(P = sum(prob), M = sum(mid * prob), .groups = "drop")
  lab <- sprintf("(k = %d, mu_sig = %.1f)", k, mu_sig)
  check(paste("hist: muhat bins sum to one", lab), tot$P[tot$var == "muhat_all"], 1, HIST_TOL)
  check(paste("hist: published mass = P", lab), tot$P[tot$var == "mu_pub"], tm$P, HIST_TOL)
  check(paste("hist: binned E[mu 1{pub}] = M", lab), tot$M[tot$var == "mu_pub"], tm$M, HIST_TOL)
}

# bin-by-bin against one large simulation at the baseline
par_hist <- illustration_parameters(n_theorist = 100e3)
set.seed(1027)
simh <- do.call(simulate_fund, as.list(par_hist))
inth <- do.call(integrate_hist, as.list(par_hist))
edge <- seq(-8, 8, 0.25)
sim_bins <- simh$litplus %>%
  mutate(mid = as.numeric(as.character(cut(muhat, edge, labels = (edge[-1] + edge[-length(edge)]) / 2)))) %>%
  count(method, type, mid) %>%
  group_by(method) %>% mutate(pct_sim = 100 * n / sum(n)) %>% ungroup()
hist_cmp <- inth %>% filter(var == "muhat_all") %>% mutate(mid = round(mid, 6)) %>%
  inner_join(sim_bins %>% mutate(mid = round(mid, 6)), by = c("method", "type", "mid"))
cat(sprintf("\nmuhat histogram, %d bins with simulated mass: max |pct_int - pct_sim| = %.3f pct points\n",
  nrow(hist_cmp), max(abs(hist_cmp$pct - hist_cmp$pct_sim))))
# 100k draws => binomial se of a 5% bin is about 0.07 pct points
check("hist: muhat bins within 0.5 pct points of simulation", hist_cmp$pct, hist_cmp$pct_sim, 0.5)

print("test_integrate.r complete")
