# Numerical integration replacement for simulate_fund()'s Proposition 2
# summaries. See docs/journal/2026-09-19-numerical-integration.lyx.
#
# Run:     source(here("Code", "helpers", "integrate.r")) after helpers/setup.r and helpers/simulate.r
# Inputs:  none (base R integrate(), dnorm(), pnorm(), qnorm(), qbeta())
# Outputs: integrate_fund(), which returns the same prop2 / litplussum
#          summaries as simulate_fund() but without Monte Carlo noise and
#          without building an n_theorist x n_ideas table;
#          integrate_hist(), which returns histogram bin probabilities for the
#          chosen idea's muhat (all) and mu (published) by method and type.
#
# Model (same as simulate_fund): mu ~ N(0, mu_sig^2), muhat = mu + ep with
# ep ~ N(0, ep_sig^2), N = n_ideas per theorist. A theorist of a given type
# knows the top k ideas by true mu. A priori (ap) picks one of the k at random;
# post hoc (ph) picks the one with the highest muhat. Published iff muhat > h.
#
# Method: condition on T = the kth largest mu. Given T = t, the admissible set
# is the boundary idea (mu = t) plus k - 1 iid draws from mu | mu > t. With
# U = F_mu(T) ~ Beta(N - k + 1, k) we integrate the conditional publication
# probability p(t) and quality moment m(t) = E[mu * 1{published} | t] over a
# uniform v in (0, 1) with u = qbeta(v, ...), then divide moments by
# probabilities only after pooling.

# = Integration settings =
# rel.tol = 1e-4 reproduces 1e-8 results to ~7 digits at a fifth of the cost;
# tests/test_integrate.r tightens these before checking identities.
INT_TOL <- list(rel.tol = 1e-4, abs.tol = 1e-8, subdivisions = 200L)

int1 <- function(f, lower, upper) {
  # thin wrapper: integrate() with the shared tolerances, value only
  integrate(f, lower, upper,
    rel.tol = INT_TOL$rel.tol, abs.tol = INT_TOL$abs.tol,
    subdivisions = INT_TOL$subdivisions
  )$value
}

# = Conditional building blocks for one type with k of N admissible ideas =

type_moments <- function(N, k, mu_sig, ep_sig, h, force_general = FALSE) {
  # returns tibble(method, P, M): publication probability and E[mu * published]
  # force_general: skip the k = N shortcut (used by tests/test_integrate.r)
  stopifnot(k >= 1, k <= N, mu_sig > 0, ep_sig > 0)

  sig_y <- sqrt(mu_sig^2 + ep_sig^2)
  shrink <- mu_sig^2 / sig_y^2 # E[mu | muhat = y] = shrink * y
  sd_post <- sqrt(mu_sig^2 * ep_sig^2 / sig_y^2) # sd of mu | muhat

  # -- k = N: every idea is admissible, so no threshold is needed --
  if (k == N && !force_general) {
    # ap: a random Gaussian idea. E[mu 1{y > h}] = shrink * E[y 1{y > h}]
    P_ap <- pnorm(h, 0, sig_y, lower.tail = FALSE)
    M_ap <- shrink * sig_y * dnorm(h / sig_y)
    # ph: max of N Gaussian muhat, with E[mu | muhat] = shrink * muhat
    P_ph <- -expm1(N * pnorm(h, 0, sig_y, log.p = TRUE))
    M_ph <- int1(function(y) {
      shrink * y * N * dnorm(y, 0, sig_y) *
        exp((N - 1) * pnorm(y, 0, sig_y, log.p = TRUE))
    }, h, Inf)
    return(tibble(method = c("ap", "ph"), P = c(P_ap, P_ph), M = c(M_ap, M_ph)))
  }

  # -- conditional quantities given the lowest admissible quality t --
  cond <- function(t) {
    # boundary idea
    S0_h <- pnorm(h, t, ep_sig, lower.tail = FALSE)

    if (k == 1) {
      # both methods pick the boundary idea
      return(c(p_ap = S0_h, m_ap = t * S0_h, p_ph = S0_h, m_ph = t * S0_h))
    }

    # upper draws: mu | mu > t. Since mu | muhat = y is normal with mean
    # shrink * y and sd sd_post, the muhat density of an upper draw and its
    # quality-weighted version are closed form; only tail integrals over y remain.
    Fbar <- pnorm(t, 0, mu_sig, lower.tail = FALSE)
    g_up <- function(y) {
      # density of an upper draw's muhat: f_Y(y) P(mu > t | muhat = y) / Fbar
      z <- (t - shrink * y) / sd_post
      dnorm(y, 0, sig_y) * pnorm(z, lower.tail = FALSE) / Fbar
    }
    B_up <- function(y) {
      # quality-weighted density: f_Y(y) E[mu 1{mu > t} | muhat = y] / Fbar
      m <- shrink * y
      z <- (t - m) / sd_post
      dnorm(y, 0, sig_y) * (m * pnorm(z, lower.tail = FALSE) + sd_post * dnorm(z)) / Fbar
    }
    # survival function of an upper draw's muhat, P(muhat > y | mu > t)
    # (clamped: integration error can push a probability just past 1)
    S_up <- function(y) pmin(pmax(sapply(y, function(yi) int1(g_up, yi, Inf)), 0), 1)

    # a priori: the chosen idea is uniform over the k admissible ideas
    A <- S_up(h)
    C <- int1(B_up, h, Inf)
    p_ap <- (S0_h + (k - 1) * A) / k
    m_ap <- (t * S0_h + (k - 1) * C) / k

    # post hoc: publish iff the max admissible muhat exceeds h
    p_ph <- -expm1(pnorm(h, t, ep_sig, log.p = TRUE) + (k - 1) * log1p(-A))
    m_ph <- int1(function(y) {
      logG <- log1p(-S_up(y))
      # boundary idea wins, or one of the k - 1 upper draws wins
      t * dnorm(y, t, ep_sig) * exp((k - 1) * logG) +
        (k - 1) * B_up(y) * exp((k - 2) * logG) * pnorm(y, t, ep_sig)
    }, h, Inf)

    c(p_ap = p_ap, m_ap = m_ap, p_ph = p_ph, m_ph = m_ph)
  }

  # -- outer expectation over the threshold T = F^{-1}(U), U ~ Beta(N-k+1, k) --
  # 1 - U ~ Beta(k, N-k+1); computing the upper tail directly keeps precision
  # when T is far in the right tail (small k, large N).
  t_of_v <- function(v) {
    qnorm(qbeta(v, k, N - k + 1, lower.tail = FALSE), 0, mu_sig, lower.tail = FALSE)
  }
  outer <- function(name) {
    int1(function(v) {
      sapply(v, function(vi) {
        t <- t_of_v(vi)
        if (!is.finite(t)) return(0) # measure-zero endpoint
        cond(t)[[name]]
      })
    }, 0, 1)
  }

  tibble(
    method = c("ap", "ph"),
    P = c(outer("p_ap"), outer("p_ph")),
    M = c(outer("m_ap"), outer("m_ph"))
  )
} # end type_moments

# = Pool types and reconstruct simulate_fund()'s summaries =

integrate_fund <- function(n_ideas, n_theorist, Pr_good, mu_sig, ep_sig, qbad, qgood, h = 2,
                           k_good = NULL, k_bad = NULL, force_general = FALSE) {
  # Same arguments as simulate_fund (return_fund is not meaningful here).
  # Returns list(litplussum, prop2) with the hurdle == "h" rows of litplussum;
  # n is the expected number of publications, n_theorist * Pr(published).
  if (mu_sig <= 0 || ep_sig <= 0) {
    stop("integrate_fund needs mu_sig > 0 and ep_sig > 0 (no zero-scale limits implemented)")
  }
  if (is.null(k_good)) k_good <- count_from_quantile(qgood, n_ideas)
  if (is.null(k_bad)) k_bad <- count_from_quantile(qbad, n_ideas)
  k_good <- min(k_good, n_ideas)
  k_bad <- min(k_bad, n_ideas)

  bytype <- bind_rows(
    type_moments(n_ideas, k_good, mu_sig, ep_sig, h, force_general) %>%
      mutate(type = "good", share = Pr_good),
    type_moments(n_ideas, k_bad, mu_sig, ep_sig, h, force_general) %>%
      mutate(type = "bad", share = 1 - Pr_good)
  )

  # pool probabilities and moments with prior type shares, then divide
  pooled <- bytype %>%
    group_by(method) %>%
    summarize(
      Pr_good = sum(share * P * (type == "good")) / sum(share * P),
      P = sum(share * P), M = sum(share * M),
      .groups = "drop"
    ) %>%
    mutate(type = "any", Pr_bad = 1 - Pr_good)

  litplussum <- bind_rows(
    pooled %>% transmute(hurdle = "h", method, type, Emu = M / P, n = n_theorist * P, Pr_good, Pr_bad),
    bytype %>% transmute(
      hurdle = "h", method, type, Emu = M / P, n = n_theorist * share * P,
      Pr_good = 1 * (type == "good"), Pr_bad = 1 * (type == "bad")
    )
  ) %>%
    mutate(type = factor(type, levels = c("any", "good", "bad"))) %>%
    arrange(hurdle, method, type)

  # Proposition 2 terms, same formulas as simulate_fund
  Emu <- litplussum %>%
    select(method, type, Emu) %>%
    pivot_wider(names_from = c(type, method), values_from = Emu)
  Pr <- litplussum %>%
    filter(type == "any") %>%
    select(method, good = Pr_good, bad = Pr_bad) %>%
    pivot_wider(names_from = method, values_from = c(good, bad))

  prop2 <- tibble(
    dEmu_ph = Emu$any_ph - Emu$any_ap,
    slearn = Pr$good_ph * (Emu$good_ph - Emu$good_ap) + Pr$bad_ph * (Emu$bad_ph - Emu$bad_ap),
    dlearn = (Pr$good_ap - Pr$good_ph) * (Emu$good_ap - Emu$bad_ap)
  )

  list(litplussum = litplussum, prop2 = prop2)
} # end integrate_fund

# = Histogram bin probabilities for the Darwinian-selection figures =

type_hist <- function(N, k, mu_sig, ep_sig, h, muhat_binwidth, mu_binwidth,
                      nsub = 10L, nv = 400L) {
  # For one type with k of N admissible ideas, returns tibble(method, var, mid, prob):
  #   muhat_all: distribution of the chosen idea's muhat (before the hurdle)
  #   mu_pub:    distribution of the chosen idea's mu jointly with muhat > h,
  #              so its probabilities sum to Pr(published), not to one.
  # Conditions on the threshold t as in type_moments, but evaluates the
  # conditional densities on fine grids (nsub cells per histogram bin) and
  # averages over nv midpoint nodes in v. The y-integrals become sums and the
  # x-by-y Gaussian kernel is one matrix product per node, so this is fast
  # enough to run at every node without adaptive quadrature.
  stopifnot(k >= 1, k <= N, mu_sig > 0, ep_sig > 0)
  sig_y <- sqrt(mu_sig^2 + ep_sig^2)
  shrink <- mu_sig^2 / sig_y^2
  sd_post <- sqrt(mu_sig^2 * ep_sig^2 / sig_y^2)
  clamp01 <- function(z) pmin(pmax(z, 0), 1)

  # grids: bins cover the support of the chosen idea's mu and muhat
  R <- mu_sig * sqrt(2 * log(N)) + 5 * sig_y
  make_grid <- function(bw) {
    edge <- seq(floor(-R / bw) * bw, ceiling(R / bw) * bw, by = bw)
    d <- bw / nsub
    nbin <- length(edge) - 1
    list(
      edge = edge, mid = (edge[-1] + edge[-nbin - 1]) / 2, d = d,
      pts = edge[1] + d * (seq_len(nbin * nsub) - 0.5),
      bin = rep(seq_len(nbin), each = nsub), nbin = nbin
    )
  }
  gx <- make_grid(mu_binwidth) # mu
  gy <- make_grid(muhat_binwidth) # muhat
  x <- gx$pts; dx <- gx$d
  y <- gy$pts; dy <- gy$d
  Kxy <- dnorm(outer(x, y, "-"), 0, ep_sig) # phi_ep(y - x), nx by ny
  wy_h <- clamp01((y + dy / 2 - h) / dy) # share of each y cell above h
  Sh_x <- pnorm(h, x, ep_sig, lower.tail = FALSE) # P(published | mu = x)
  cumtrapz <- function(f, d) c(0, cumsum((f[-1] + f[-length(f)]) / 2 * d))
  to_bins <- function(dens, g) as.vector(rowsum(dens * g$d, g$bin))

  acc <- list(
    muhat_ap = numeric(gy$nbin), muhat_ph = numeric(gy$nbin),
    mu_ap = numeric(gx$nbin), mu_ph = numeric(gx$nbin)
  )
  v <- (seq_len(nv) - 0.5) / nv
  tvec <- qnorm(qbeta(v, k, N - k + 1, lower.tail = FALSE), 0, mu_sig, lower.tail = FALSE)
  for (t in tvec) {
    # boundary idea: mu = t, muhat ~ N(t, ep_sig)
    phiB <- dnorm(y, t, ep_sig)
    PhiB <- pnorm(y, t, ep_sig)
    # upper draws: mu | mu > t; muhat density g and cdf G (see type_moments)
    logFbar <- pnorm(t, 0, mu_sig, lower.tail = FALSE, log.p = TRUE)
    g <- exp(dnorm(y, 0, sig_y, log = TRUE) +
      pnorm((t - shrink * y) / sd_post, lower.tail = FALSE, log.p = TRUE) - logFbar)
    G <- clamp01(cumtrapz(g, dy))
    Gk1 <- G^(k - 1)
    Gk2 <- if (k >= 2) G^(k - 2) else 0 * G
    # density of mu | mu > t on the x grid (partial weight for the cell containing t)
    f_tr <- exp(dnorm(x, 0, mu_sig, log = TRUE) - logFbar) * clamp01((x + dx / 2 - t) / dx)

    # muhat of the chosen idea: uniform over the k ideas (ap) or their max (ph)
    d_ap_y <- (phiB + (k - 1) * g) / k
    d_ph_y <- phiB * Gk1 + (k - 1) * g * Gk2 * PhiB
    # mu of the chosen idea when an upper draw is chosen and published
    d_ap_x <- (k - 1) / k * f_tr * Sh_x
    d_ph_x <- (k - 1) * f_tr * as.vector(Kxy %*% (wy_h * Gk2 * PhiB * dy))
    # point mass at mu = t when the boundary idea is chosen and published
    m_ap <- pnorm(h, t, ep_sig, lower.tail = FALSE) / k
    m_ph <- sum(phiB * Gk1 * wy_h) * dy
    ib <- findInterval(t, gx$edge)

    acc$muhat_ap <- acc$muhat_ap + to_bins(d_ap_y, gy) / nv
    acc$muhat_ph <- acc$muhat_ph + to_bins(d_ph_y, gy) / nv
    acc$mu_ap <- acc$mu_ap + to_bins(d_ap_x, gx) / nv
    acc$mu_ph <- acc$mu_ph + to_bins(d_ph_x, gx) / nv
    if (ib >= 1 && ib <= gx$nbin) {
      acc$mu_ap[ib] <- acc$mu_ap[ib] + m_ap / nv
      acc$mu_ph[ib] <- acc$mu_ph[ib] + m_ph / nv
    }
  }

  bind_rows(
    tibble(method = "ap", var = "muhat_all", mid = gy$mid, prob = acc$muhat_ap),
    tibble(method = "ph", var = "muhat_all", mid = gy$mid, prob = acc$muhat_ph),
    tibble(method = "ap", var = "mu_pub", mid = gx$mid, prob = acc$mu_ap),
    tibble(method = "ph", var = "mu_pub", mid = gx$mid, prob = acc$mu_ph)
  )
} # end type_hist

integrate_hist <- function(n_ideas, n_theorist, Pr_good, mu_sig, ep_sig, qbad, qgood, h = 2,
                           muhat_binwidth = 0.25, mu_binwidth = 0.1, k_good = NULL, k_bad = NULL, ...) {
  # Same leading arguments as simulate_fund so that do.call(integrate_hist, as.list(par0))
  # works; n_theorist and extra arguments are ignored.
  # Returns tibble(method, var, type, mid, prob, prop, pct) in the shape that
  # plot_histogram() takes: prob is the unconditional probability of (type, bin)
  # and prop / pct normalize within (method, var), i.e. over all chosen ideas for
  # muhat_all and over published ideas for mu_pub.
  if (mu_sig <= 0 || ep_sig <= 0) {
    stop("integrate_hist needs mu_sig > 0 and ep_sig > 0")
  }
  if (is.null(k_good)) k_good <- count_from_quantile(qgood, n_ideas)
  if (is.null(k_bad)) k_bad <- count_from_quantile(qbad, n_ideas)
  k_good <- min(k_good, n_ideas)
  k_bad <- min(k_bad, n_ideas)

  bind_rows(
    type_hist(n_ideas, k_good, mu_sig, ep_sig, h, muhat_binwidth, mu_binwidth) %>%
      mutate(type = "good", prob = Pr_good * prob),
    type_hist(n_ideas, k_bad, mu_sig, ep_sig, h, muhat_binwidth, mu_binwidth) %>%
      mutate(type = "bad", prob = (1 - Pr_good) * prob)
  ) %>%
    mutate(type = factor(type, levels = c("good", "bad"))) %>%
    group_by(method, var) %>%
    mutate(prop = prob / sum(prob), pct = 100 * prop) %>%
    ungroup() %>%
    select(method, var, type, mid, prob, prop, pct)
} # end integrate_hist
