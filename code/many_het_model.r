# %% Setup ==============================================

# Andrew 2025 05
# Run: Rscript Code/many_het_model.r (from the repo root; ~1 min)
# Inputs: Code/helpers/{setup,simulate,plot,integrate}.r, including the shared
#         illustration_parameters baseline (simulate.r) and integrate_fund /
#         integrate_hist (integrate.r: numerical integration, no Monte Carlo).
# Outputs: Results/many-par0-{ap,ph}.pdf, many-qgood.pdf, many-mu_sig.pdf,
#          many-sd_muhat.pdf, and zzz-many-het.RData.
# The large-M sweep is the sample-size companion to the primary large-N demo.
# n_ap and n_ph are expected publication counts, n_theorist * Pr(published).

pdf(NULL)
rm(list = ls())

library(here)
source(here("Code", "helpers", "setup.r"))
source(here("Code", "helpers", "simulate.r"))
source(here("Code", "helpers", "plot.r"))
source(here("Code", "helpers", "integrate.r"))

# Same economic baseline as many_n_ideas.r.
par0 <- illustration_parameters()

# number of points in each comparative-statics sweep
NPTS_PER_XVAR <- 20

# %% Integrate par0 ==============================
# par0 forms the baseline for the many other settings

# Proposition 2 summaries and histogram bin probabilities at the baseline
base <- do.call(integrate_fund, as.list(par0))
basehist <- do.call(integrate_hist, as.list(par0) %>% c(muhat_binwidth = 0.25, mu_binwidth = 0.1))

# %% Integrate many  ====================

integrate_many <- function(par0, xname, xval) {
  # starts with parameters in par0
  # changes xname to each value in xval
  # outputs prop2 with Emu and expected n by method

  out <- lapply(seq_along(xval), function(i) {
    print(paste0("iteration: ", i, " of ", length(xval), ", ", xname, " = ", round(xval[i], 2)))
    temppar <- par0
    temppar[1, xname] <- xval[i]
    res <- do.call(integrate_fund, as.list(temppar))
    hs <- res$litplussum %>% filter(hurdle == "h", type == "any") %>%
      select(method, n, Emu) %>%
      pivot_wider(names_from = method, values_from = c(n, Emu))
    bind_cols(tibble(setid = i, !!xname := xval[i]), res$prop2, hs)
  })
  bind_rows(out)
} # end of integrate_many

# %% Define Prop2 Settings and Integrate ==========================

# = many mu_sig (large M, holding N and theory fixed) =
# mu_sig / par0$mu_sig = sqrt(M / M0); the sweep covers M / M0 from 1 to 60.

many1set <- list(
  xname = "mu_sig",
  xval = seq(par0$mu_sig, sqrt(60) * par0$mu_sig, length.out = NPTS_PER_XVAR)
)

many1dat <- integrate_many(par0, many1set$xname, many1set$xval)

# = many qgood =

many2set <- list(
  xname = "qgood",
  xval = seq(par0$qbad, par0$qgood, length.out = NPTS_PER_XVAR)
)

many2dat <- integrate_many(par0, many2set$xname, many2set$xval)

# %% Convenience Save ==============================

save.image(here("Results", "zzz-many-het.RData"))

# %% Convenience Load ==============================

load(here("Results", "zzz-many-het.RData"))

# %% Plot Darwinian Selection ==============================
# outputs many-par0-ap.pdf and many-par0-ph.pdf
# histgrams that illustrate darwinian selection

# = histogram plot edits =
ANNOTATE_TEXT_SIZE <- 4
ANNOTATE_COLOR <- MATRED
ANNOTATE_COLOR2 <- 'gray30'
ANNOTATE_LINE_SIZE <- 1
ANNOTATE_VJUST <- 2.0

# Shared axes across methods: the range of bins with non-negligible mass
# (comparable to the range of 100k Monte Carlo draws).
hist_limits <- function(histdat, minprob = 1e-5) {
  mid <- histdat %>% filter(prob > minprob) %>% pull(mid)
  c(floor(min(mid)), ceiling(max(mid)))
}
muhat_limits <- hist_limits(basehist %>% filter(var == "muhat_all"))
mu_limits <- hist_limits(basehist %>% filter(var == "mu_pub"))

# = 1) muhat histograms =

# Create plots for both methods
p_all <- list()
for (method_name in c("ap", "ph")) {
  p_all[[method_name]] <- basehist %>%
    filter(method == method_name, var == "muhat_all") %>%
    plot_histogram() +
    xlab(expression("Measured Quality " * hat(mu)[paste("i*")] * " (All)")) +
    # publication hurdle
    geom_vline(xintercept = par0$h, color = ANNOTATE_COLOR, size = ANNOTATE_LINE_SIZE) +
    annotate("text",
      x = par0$h + 0.2, y = Inf, 
      label = expression("published ->"),
      vjust = ANNOTATE_VJUST, hjust = 0, size = ANNOTATE_TEXT_SIZE, color = ANNOTATE_COLOR
    ) +
    annotate("text",
      x = par0$h - 0.2, y = Inf, 
      label = expression("<- unpublished"),
      vjust = ANNOTATE_VJUST, hjust = 1, size = ANNOTATE_TEXT_SIZE, color = ANNOTATE_COLOR
    ) +
    theme(
      legend.position = c(05, 80) / 100
    ) +
    scale_x_continuous(breaks = seq(-20, 20, 2)) +
    scale_y_continuous(breaks = seq(0, 100, 2)) +
    coord_cartesian(xlim = muhat_limits, ylim = c(0, 12))
} # end for method_name

# = 2) mu histograms =

# Create plots for both methods
p_pub <- list()
for (method_name in c("ap", "ph")) {
  # find mean actual quality
  tempEmu <- base$litplussum %>%
    filter(hurdle == "h", method == method_name, type == "any") %>%
    pull(Emu)

  p_pub[[method_name]] <- basehist %>%
    filter(method == method_name, var == "mu_pub") %>%
    plot_histogram() +
    theme(legend.position = c(7, 9) / 10) +
    xlab(expression("Actual Quality " * mu[paste("i*")] * " (Published)")) +
    # mean actual quality
    geom_vline(
      xintercept = tempEmu,
      color = ANNOTATE_COLOR2, size = 0.8, linetype = "longdash"
    ) +
    annotate("text",
      x = tempEmu, y = Inf, 
      label = expression("mean published " * mu[paste("i*")]),
      vjust = ANNOTATE_VJUST, hjust = 1.1, size = ANNOTATE_TEXT_SIZE, color = ANNOTATE_COLOR2
    ) +
    scale_y_continuous(breaks = seq(0, 100, 5)) +
    scale_x_continuous(breaks = seq(-20, 20, 1)) +
    coord_cartesian(xlim = mu_limits, ylim = c(0, 18))
} # end for method_name

# = save plots =
tempwidth = 8; tempheight = 3; tempscale = 1

# output a priori arranged horizontally
p_par0_ap <- arrangeGrob(
  p_all$ap,
  p_pub$ap + theme(legend.position = "none"),
  ncol = 2
)
ggsave(here("Results", "many-par0-ap.pdf"),
  p_par0_ap,
  width = tempwidth, height = tempheight, scale = tempscale, device = cairo_pdf
)

# output post hoc arranged horizontally
p_par0_ph <- arrangeGrob(
  p_all$ph,
  p_pub$ph + theme(legend.position = "none"),
  ncol = 2
)
ggsave(here("Results", "many-par0-ph.pdf"),
  p_par0_ph,
  width = tempwidth, height = tempheight, scale = tempscale, device = cairo_pdf
)

# %% Plot Proposition 2 ==============================

## Do actual plots (plot_basic is in helpers/plot.r) ====

plotedit1 <- list(
  xlab(expression(
    "Standard Deviation of Actual Quality"
  ))
)
many1plot <- plot_basic(many1dat, many1set$xname, plotedit1)

plotedit2 <- list(
  xlab(expression("Heterogeneity of Theories"))
)
many2plot <- plot_basic(many2dat, many2set$xname, plotedit2)
# At this baseline the statistical-learning curve occupies the upper left.
many2plot$prop2 <- many2plot$prop2 +
  theme(legend.position = "top", legend.direction = "horizontal")

# alternative version of many1plot
many1altdat = many1dat %>%
  mutate(sd_muhat = sqrt(mu_sig^2 + par0$ep_sig^2)) 

plotedit1alt <- list(
  xlab(expression("Standard Deviation of Measured Quality"))
)
many1altplot <- plot_basic(many1altdat, "sd_muhat", plotedit1alt)

## Save plots to disk ====

tempwidth = 6; tempheight = 6; tempscale = 0.9

ggsave(here("Results", "many-qgood.pdf"),
  arrangeGrob(many2plot$dEmu, many2plot$prop2, ncol = 1),
  width = tempwidth, height = tempheight, scale = tempscale, device = cairo_pdf
)

ggsave(here("Results", "many-mu_sig.pdf"),
  arrangeGrob(many1plot$dEmu, many1plot$prop2, ncol = 1),
  width = tempwidth, height = tempheight, scale = tempscale, device = cairo_pdf
)

ggsave(here("Results", "many-sd_muhat.pdf"),
  arrangeGrob(many1altplot$dEmu, many1altplot$prop2, ncol = 1),
  width = tempwidth, height = tempheight, scale = tempscale, device = cairo_pdf
)


# %% End ==============================
print("many_het_model.r complete")
