# %% Setup ==============================================

# Andrew 2026 09
# Big data as a large number of candidate ideas N (as opposed to many
# observations M per idea, which is many_het_model.r's mu_sig sweep).
#
# Run:     Rscript Code/many_n_ideas.r   (from the repo root; ~1 min on NCORES cores)
# Inputs:  Code/helpers/setup.r, simulate.r (illustration_parameters), plot.r (plot_basic),
#          integrate.r (integrate_fund: numerical integration, no Monte Carlo)
# Outputs: Results/many-n_ideas.pdf        top-1% signal, mu_sig = 1.0
#          Results/many-n_ideas-par0.pdf   weak-signal comparison, mu_sig = 0.5
#                                        (legacy filename; not the shared baseline)
#          Results/many-n_ideas-fixed.pdf  good theorists know the single best idea
#          Results/many-n_ideas-small.pdf  top-1% signal extended to N < 100 (appendix)
#          Results/zzz-many-n_ideas.RData  convenience save
#
# The summaries are computed by deterministic numerical integration
# (helpers/integrate.r) rather than by simulate_fund(); tests/test_integrate.r
# validates the integrator against the simulation. n_ap and n_ph are expected
# publication counts, n_theorist * Pr(published).
#
# Two ways for theorists' insight to scale with N:
#   (1) fraction:    good theorists know the top (1-qgood) share of ideas [paper's spec]
#   (2) fixed count: good theorists know the top k_good ideas, regardless of N
# Under (1), large N favors post hoc: Statistical Learning grows like the
# max of N draws while a priori's payoff (mean of the top 1%) is flat and
# Darwinian Learning is capped once everyone clears the hurdle.
# Under (2), a priori's payoff also grows like the max of N draws, so
# larger N is roughly neutral.

pdf(NULL)
rm(list = ls())
library(here)
source(here("Code", "helpers", "setup.r"))
source(here("Code", "helpers", "simulate.r"))
source(here("Code", "helpers", "plot.r"))
source(here("Code", "helpers", "integrate.r"))

# Shared baseline with many_het_model.r
par0 <- illustration_parameters()

# Multiples of 100 make the intended top-1% set an integer number of ideas
# (below 100 the top 1% rounds up to one idea, i.e. the fixed-count spec).
# Linear spacing so the crossing at N ~ 1000 sits near the right edge, like
# the qgood sweep in many_het_model.r.
NGRID <- seq(100, 1200, by = 100)
NBREAKS <- seq(200, 1200, by = 200) # x-axis labels

# Appendix: extend below 100, where the top 1% rounds up to one idea. At N = 1
# both types know the same idea, so Darwinian Learning starts at zero. The
# range stops at 500 so that the rise and fall around N = 100 stay legible.
NGRID_SMALL <- c(1, 2, 5, 10, 20, 30, 40, 50, 60, 70, 80, 90, seq(100, 500, by = 100))
NBREAKS_SMALL <- seq(100, 500, by = 100)

# Each integrate_fund call is independent (~2.5 s for the fraction spec,
# regardless of N), so the sweep is parallelized with forked workers.
NCORES <- 2

# %% Integrate ==============================

integrate_many_n <- function(par0, ngrid, k_good = NULL, k_bad = NULL) {
  # sweeps n_ideas over ngrid; returns prop2 with Emu and expected n by method
  out <- parallel::mclapply(ngrid, mc.cores = NCORES, function(N) {
    print(paste0("n_ideas = ", N, ", mu_sig = ", par0$mu_sig,
      if (!is.null(k_good)) paste0(", k_good = ", k_good) else ""))
    temppar <- par0
    temppar$n_ideas <- N
    res <- do.call(integrate_fund, c(as.list(temppar), list(k_good = k_good, k_bad = k_bad)))
    hs <- res$litplussum %>% filter(hurdle == "h", type == "any") %>%
      select(method, n, Emu, Pr_good) %>%
      pivot_wider(names_from = method, values_from = c(n, Emu, Pr_good))
    bind_cols(tibble(n_ideas = N), res$prop2, hs)
  })
  bind_rows(out) %>% mutate(setid = row_number()) %>% select(setid, everything())
}

# (1) fraction signal: primary shared baseline and a weak-signal comparison
frac10 <- integrate_many_n(par0, NGRID)
frac05 <- integrate_many_n(par0 %>% mutate(mu_sig = 0.5), NGRID)

# (2) fixed count: good theorists know the single best idea, bad know nothing
fixed10 <- integrate_many_n(par0, NGRID, k_good = 1, k_bad = Inf)

# (3) fraction signal extended to small N (appendix)
small10 <- integrate_many_n(par0, NGRID_SMALL)

save.image(here("Results", "zzz-many-n_ideas.RData"))

# %% Plot ==============================

plotedit_n <- list(
  xlab("Number of Candidate Ideas N"),
  scale_x_continuous(breaks = NBREAKS, labels = scales::comma)
)

tempwidth <- 6; tempheight <- 6; tempscale <- 0.9

pfrac05 <- plot_basic(frac05, "n_ideas", plotedit_n)
pfrac10 <- plot_basic(frac10, "n_ideas", plotedit_n)
pfixed10 <- plot_basic(fixed10, "n_ideas", plotedit_n, show_x0 = FALSE)
# At N = 1 both learning terms are exactly zero, which plot_basic would mark as
# a crossing; the real crossing (N ~ 1000) is off this range anyway.
plotedit_small <- list(
  xlab("Number of Candidate Ideas N"),
  scale_x_continuous(breaks = NBREAKS_SMALL, labels = scales::comma)
)
psmall10 <- plot_basic(small10, "n_ideas", plotedit_small, show_x0 = FALSE)

# On a linear N axis the curves occupy the upper left, so the legend goes lower right.
legend_lower_right <- theme(legend.position = c(0.97, 0.05), legend.justification = c(1, 0))
pfrac05$prop2 <- pfrac05$prop2 + legend_lower_right
pfrac10$prop2 <- pfrac10$prop2 + legend_lower_right
pfixed10$prop2 <- pfixed10$prop2 + legend_lower_right
psmall10$prop2 <- psmall10$prop2 + legend_lower_right

ggsave(here("Results", "many-n_ideas.pdf"),
  arrangeGrob(pfrac10$dEmu, pfrac10$prop2, ncol = 1),
  width = tempwidth, height = tempheight, scale = tempscale, device = cairo_pdf
)
ggsave(here("Results", "many-n_ideas-par0.pdf"),
  arrangeGrob(pfrac05$dEmu, pfrac05$prop2, ncol = 1),
  width = tempwidth, height = tempheight, scale = tempscale, device = cairo_pdf
)
ggsave(here("Results", "many-n_ideas-fixed.pdf"),
  arrangeGrob(pfixed10$dEmu, pfixed10$prop2, ncol = 1),
  width = tempwidth, height = tempheight, scale = tempscale, device = cairo_pdf
)
ggsave(here("Results", "many-n_ideas-small.pdf"),
  arrangeGrob(psmall10$dEmu, psmall10$prop2, ncol = 1),
  width = tempwidth, height = tempheight, scale = tempscale, device = cairo_pdf
)

# %% Summary table ==============================
options(width = 200)
bind_rows(
  frac05 %>% mutate(spec = "top 1%, mu_sig = 0.5"),
  frac10 %>% mutate(spec = "top 1%, mu_sig = 1.0"),
  fixed10 %>% mutate(spec = "top 1 idea, mu_sig = 1.0"),
  small10 %>% filter(n_ideas < 100) %>% mutate(spec = "top 1%, mu_sig = 1.0, small N")
) %>%
  mutate(pct = 100 * (Emu_ph - Emu_ap) / Emu_ap) %>%
  select(spec, n_ideas, pct, slearn, dlearn, Emu_ap, Emu_ph, Pr_good_ap, Pr_good_ph, n_ap, n_ph) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3))) %>%
  print(n = 100)

print("many_n_ideas.r complete")
