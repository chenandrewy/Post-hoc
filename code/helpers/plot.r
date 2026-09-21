# Plotting helpers for the histogram and Proposition 2 figures.
#
# Run:     source(here("Code", "helpers", "plot.r")) after helpers/setup.r
# Inputs:  none (uses the MAT* colors from setup.r)
# Outputs: plot_histogram(), plot_basic()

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
