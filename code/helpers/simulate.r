# Model baseline and Monte Carlo simulation of the a priori vs post hoc literatures.
#
# Run:     source(here("Code", "helpers", "simulate.r")) after helpers/setup.r
# Inputs:  none
# Outputs: illustration_parameters(), count_from_quantile(), simulate_fund()

#%% Functions ==============================================

# Shared baseline for the Darwinian-selection and comparative-statics figures.
# Monte Carlo sample sizes may differ without changing the economic model.
illustration_parameters <- function(n_theorist = 100e3) {
  tibble(
    n_ideas = 100, n_theorist = n_theorist, Pr_good = 0.5,
    mu_sig = 1, ep_sig = 1,
    qbad = 0, qgood = 0.99,
    h = 2
  )
}

# Number of ideas a theorist knows when they know the top (1 - q) share of n_ideas
count_from_quantile <- function(q, n_ideas) {
  count <- n_ideas * (1 - q)
  # Snap only floating-point roundoff near integers before rounding up.
  if (abs(count - round(count)) <= 8 * .Machine$double.eps * max(1, n_ideas)) {
    count <- round(count)
  }
  ceiling(count)
}

# Simulate fundamentals
simulate_fund <- function(n_ideas, n_theorist, Pr_good, mu_sig, ep_sig, qbad, qgood, h = 2, return_fund = FALSE,
                          k_good = NULL, k_bad = NULL) {
  # k_good, k_bad: optional. If provided, theorists know the top k ideas (a fixed count)
  #   instead of the top (1-q) fraction. Used for large-n_ideas comparative statics.

  # build a frame: note we simulate two literatures: one ap and one ph
  # (hopefully that's faster)
  fund = expand_grid(theorist = 1:n_theorist, idea = 1:n_ideas, method = c("ap", "ph")) %>% 
    setDT()

  ntot = nrow(fund) 

  # simulate theorist types and ideas
  fund[
    , type := factor(
      if_else(theorist <= n_theorist * Pr_good, "good", "bad"), 
      levels = c("good", "bad"))][
    , mu := rnorm(ntot, 0, mu_sig)][
    , ep := rnorm(ntot, 0, ep_sig)][
    , muhat := mu + ep
  ]

  # theorists get signals depending on mu ranking and type
  setorder(fund, method, theorist, -mu)
  fund[ , mu_rank := 1:.N, by = c("method", "theorist")]
  if (is.null(k_good)) k_good <- count_from_quantile(qgood, n_ideas)
  if (is.null(k_bad)) k_bad <- count_from_quantile(qbad, n_ideas)
  fund[type == "good", signal := 1 * (mu_rank <= k_good)]
  fund[type == "bad", signal := 1 * (mu_rank <= k_bad)]

  # select ideas under ap
  fund[ , ap_noise := runif(ntot)] # noise to break ties
  setorder(fund, method, theorist, -signal, -ap_noise)
  fund[method=='ap', final_rank := 1:.N, by = c("method", "theorist")]

  # select ideas under ph
  setorder(fund, method, theorist, -signal, -muhat)
  fund[method=='ph', final_rank := 1:.N, by = c("method", "theorist")]

  # litplus is the best idea under ap and ph
  litplus = fund[final_rank == 1]

  # convenience function
  quicksum = function(dat) {
    dat %>% summarize(
      Emu = mean(mu), Emuhat = mean(muhat), n = n(),
      Pr_good = mean(type == "good"), Pr_bad = mean(type == "bad"),
      .groups = "drop"
    )
  }

  # find all the summaries we might need
  litplussum = bind_rows(
    # any type, no hurdle
    litplus %>% group_by(method) %>% quicksum() %>% mutate(hurdle = 'none', type = 'any'),
    # any type, hurdle
    litplus %>% filter(muhat > h) %>% group_by(method) %>% quicksum() %>% mutate(hurdle = 'h', type = 'any'),
    # by theorist type, no hurdle
    litplus %>% group_by(method, type) %>% quicksum() %>% mutate(hurdle = 'none'),
    # by theorist type, hurdle
    litplus %>% filter(muhat > h) %>% group_by(method, type) %>% quicksum() %>% mutate(hurdle = 'h')
  ) %>% 
  select(hurdle, method, type, everything())
  
  # patch in case there are no results at all
  litplussum = expand_grid(hurdle = c("none", "h"), method = c("ap", "ph"), type = c("any", "good", "bad")) %>% 
    mutate(type = factor(type, levels = c("any", "good", "bad"))) %>% 
    left_join(litplussum, by = c("hurdle", "method", "type")) %>% 
    replace_na(list(n=0)) %>% 
    arrange(hurdle, method, type)  

  # calculate terms in prop 2
  Emu = litplussum %>% filter(hurdle == "h") %>% 
    select(method, type, Emu) %>% 
    pivot_wider(names_from = c(type, method), values_from = Emu)
  
  Pr = litplussum %>% filter(hurdle == "h", type == "any") %>% 
    select(method, good = Pr_good, bad = Pr_bad) %>% 
    pivot_wider(names_from = method, values_from = c(good, bad)) 

  prop2 = tibble(
    dEmu_ph = Emu$any_ph - Emu$any_ap,
    slearn = Pr$good_ph*(Emu$good_ph - Emu$good_ap) + Pr$bad_ph*(Emu$bad_ph - Emu$bad_ap),
    dlearn = (Pr$good_ap - Pr$good_ph)*(Emu$good_ap - Emu$bad_ap)    
  )

  # Return list with or without fund
  output = list(
    litplus = litplus,
    litplussum = litplussum,
    prop2 = prop2
  )  
  if (return_fund) output$fund = fund  
  return(output)

} # end simulate_fund

# Histogram plot
