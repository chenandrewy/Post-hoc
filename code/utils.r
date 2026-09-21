#%% Libraries ==============================================

library(tidyverse)
library(data.table)
library(ggplot2)
library(foreach)
library(gridExtra)
library(extrafont)

#%% ggplot theme and fonts ==============================================

# font_import() # uncomment to import fonts (can take a few minutes)
FONTSELECT <- "Palatino Linotype"
fonts <- fonttable()

# load fonts if needed
if (!FONTSELECT %in% fonts$FamilyName) {
  loadfonts()
}

# Use pretty font if available
if (FONTSELECT %in% fonts$FamilyName){
  theme_set(
    theme_minimal(base_family = FONTSELECT)
  )
} else {
  theme_set(theme_minimal())
}

#%% Colors ==============================================

MATBLUE <- rgb(0, 0.4470, 0.7410)
MATORANGE <- rgb(0.8500, 0.3250, 0.0980)
MATYELLOW <- rgb(0.9290, 0.6940, 0.1250)
MATPURPLE <- rgb(0.4940, 0.1840, 0.5560)
MATGREEN <- rgb(0.4660, 0.6740, 0.1880)
MATCYAN <- rgb(0.3010, 0.7450, 0.9330)
MATRED <- rgb(0.6350, 0.0780, 0.1840)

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
plot_histogram <- function(
    histdat, ylimnum = NULL, xlimnum = NULL
    ) {  
  # for standardizing histogram plots

  plot_out <- histdat %>%
    ggplot(aes(x = mid, y = pct)) +
    geom_bar(aes(fill = type), stat = "identity", position = "identity", alpha = 0.5) +
    scale_fill_manual(
      values = c("good" = MATBLUE, "bad" = MATORANGE),
      name = "Theory Type"
    ) +
    labs(
      y = "Proportion (%)",
      fill = "Theory Type"
    ) +
    theme(
      panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      axis.ticks = element_line(color = "black"),
      axis.ticks.length = unit(0.2, "cm"),
      axis.title.x = element_text(size = 14),
      axis.title.y = element_text(size = 14),
      axis.text = element_text(size = 12),
      legend.title = element_text(size = 12),
      legend.text = element_text(size = 12),
      legend.position = c(0.1, .9),
      legend.justification = c(0, 1),
      legend.background = element_rect(fill = alpha("white", 06))
    ) +
    coord_cartesian(xlim = xlimnum, ylim = ylimnum)

  return(plot_out)
} # end plot_histogram

# # Helper function to create histogram data
# create_histogram_data <- function(data, varname, filter_condition = NULL, binwidth = 0.5) {
#   if (!is.null(filter_condition)) {
#     data <- data %>% filter(!!filter_condition)
#   }
  
#   # get bins  
#   binlimit <- data %>% pull(get(varname)) %>% range()
#   binlimit[1] = floor(binlimit[1] / binwidth) * binwidth
#   binlimit[2] = ceiling(binlimit[2] / binwidth) * binwidth
#   edge = seq(binlimit[1], binlimit[2], by = binwidth)
#   mid <- (edge[-1] + edge[-length(edge)]) / 2
  
#   # count
#   histc <- data %>%
#     group_by(method, type) %>%
#     count(
#       mid = cut(get(varname), edge, labels = mid),
#       name = 'n'
#     ) %>%
#     ungroup() %>%
#     mutate(
#       mid = as.numeric(as.character(mid)),
#       prop = n / sum(n)
#     )

#   histc %>% distinct(method)

#   browser()
  
#   return(list(
#     data = plotme,
#     binlimit = binlimit,
#     prop_range = plotme %>% pull(prop) %>% range()
#   ))
# } # end create_histogram_data

# improved list of objects
.ls.objects <- function (pos = 1, pattern, order.by,
                         decreasing=FALSE, head=FALSE, n=5) {
  napply <- function(names, fn) sapply(names, function(x)
    fn(get(x, pos = pos)))
  names <- ls(pos = pos, pattern = pattern)
  obj.class <- napply(names, function(x) as.character(class(x))[1])
  obj.mode <- napply(names, mode)
  obj.type <- ifelse(is.na(obj.class), obj.mode, obj.class)
  obj.prettysize <- napply(names, function(x) {
    format(utils::object.size(x), units = "auto") })
  obj.size <- napply(names, object.size)
  obj.dim <- t(napply(names, function(x)
    as.numeric(dim(x))[1:2]))
  vec <- is.na(obj.dim)[, 1] & (obj.type != "function")
  obj.dim[vec, 1] <- napply(names, length)[vec]
  out <- data.frame(obj.type, obj.size, obj.prettysize, obj.dim)
  names(out) <- c("Type", "Size", "PrettySize", "Length/Rows", "Columns")
  if (!missing(order.by))
    out <- out[order(out[[order.by]], decreasing=decreasing), ]
  if (head)
    out <- head(out, n)
  out
}

# shorthand
lsos <- function(..., n=10) {
  .ls.objects(..., order.by="Size", decreasing=TRUE, head=TRUE, n=n)
}

#%% Prop 2 plotting function ==============================================

plot_basic <- function(plotme, xname, plotedits = list(), show_x0 = TRUE) {
  # plots the basic stuff
  # plotme is a df with cols [xname], dEmu_ph, slearn, ...
  # xname is the name of the x-axis variable
  # show_x0: mark observed equality or an interpolated crossing, if present.
  x0 <- numeric(0)
  if (show_x0) {
    crossing_data <- plotme %>% arrange(.data[[xname]])
    x <- crossing_data[[xname]]
    gap <- crossing_data$slearn - crossing_data$dlearn
    x0 <- x[is.finite(x) & is.finite(gap) & gap == 0]
    if (length(x) > 1) {
      left <- seq_len(length(x) - 1)
      crosses <- is.finite(x[left]) & is.finite(x[left + 1]) &
        is.finite(gap[left]) & is.finite(gap[left + 1]) &
        gap[left] * gap[left + 1] < 0
      i <- left[crosses]
      x0 <- c(x0, x[i] - gap[i] * (x[i + 1] - x[i]) / (gap[i + 1] - gap[i]))
    }
  }

  learn_aes <- tibble(
    method = c("slearn", "dlearn"),
    label = c("Statistical Learning", "Darwinian Learning"),
    shape = c(16, 8),
    color = c(MATBLUE, MATORANGE),
    linetype = c("solid", "dashed")
  )

  theme_standard = theme(
      panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      axis.ticks = element_line(color = "black"),
      axis.ticks.length = unit(0.2, "cm"),
      axis.title.x = element_text(size = 14),
      axis.title.y = element_text(size = 14),
      axis.text = element_text(size = 12),
      legend.title = element_text(size = 12),
      legend.text = element_text(size = 12),
      legend.position = c(0.1, .9),
      legend.justification = c(0, 1),
      legend.background = element_rect(fill = alpha("white", 1), color = NA),
      legend.box.margin = margin(0, 0, 0, 0)
  )

  minortextsize <- 12

  p_dEmu <- plotme %>%
    mutate(pct_delta_ph = 100 * (Emu_ph - Emu_ap) / Emu_ap) %>%
    select(!!xname, pct_delta_ph) %>%
    pivot_longer(cols = -!!xname) %>%
    ggplot(aes(x = .data[[xname]], y = value)) +
    # add a horizontal line at 0
    geom_hline(yintercept = 0, color = "black", linetype = "solid") +
    # add a vertical line at x0
    geom_vline(xintercept = x0, color = "black", linetype = "dashed") +
    # plot the line
    geom_line(color = MATPURPLE) +
    geom_point(color = MATPURPLE) +
    theme_standard +
    theme(
      legend.position = "none",
    ) +
    ylab(expression(atop("Improvement from", "Post-Hoc Theorizing (%)"))) +
    plotedits

  p_prop2 <- plotme %>%
    select(!!xname, slearn, dlearn) %>%
    pivot_longer(cols = -!!xname) %>%
    mutate(name = factor(name, levels = c("slearn", "dlearn"))) %>%
    ggplot(aes(x = .data[[xname]], y = value, color = name, shape = name)) +
    # add a vertical line at x0
    geom_vline(xintercept = x0, color = "black", linetype = "dashed") +
    # plot the lines
    geom_line(aes(linetype = name)) +
    geom_point() +
    scale_color_manual(
      values = setNames(learn_aes$color, learn_aes$method),
      labels = setNames(learn_aes$label, learn_aes$method)
    ) +
    scale_shape_manual(
      values = setNames(learn_aes$shape, learn_aes$method),
      labels = setNames(learn_aes$label, learn_aes$method)
    ) +
    scale_linetype_manual(
      values = setNames(learn_aes$linetype, learn_aes$method),
      labels = setNames(learn_aes$label, learn_aes$method)
    ) +
    theme_standard +
    theme(
      legend.position = c(05, 99) / 100,
      legend.title = element_blank()
    ) +
    ylab(expression(atop("Components of", "Proposition 2"))) +
    plotedits

  return(list(
    dEmu = p_dEmu, prop2 = p_prop2
  ))
} # end plot_basics
