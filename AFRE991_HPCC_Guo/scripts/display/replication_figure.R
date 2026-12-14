# 1. Figure 1, by event month and adoption cohort ----------------------------
# Draw the same eight panels for each cutoff. The first three rows use
# proportions, so 0.01 means one percentage point. The last row uses
# USDA score points.
figure_labels <- c("Propensity to shop grocery online", "Online expenditure share",
                   "Online trips share", "USDA score")
# Keep the paper's launch months in order. match() gives each cohort its
# place on the axis and leaves a gap if a date has no estimate.
paper_months <- c(16, 25, 27:34, 39)
period_colors <- c(Before = "#2879AB", After = "#BF3E5B", Cohort = "#39536D")
ink <- "#172F43"

# k picks the outcome. Set by_cohort to TRUE for the right column and
# FALSE for the left. Each column gets its own horizontal scale.
draw_panel <- function(model_name, k, by_cohort) {
  variable <- outcomes[k]
  # Group by the month the state first allowed online SNAP purchases.
  if (by_cohort) {
    x <- replication$cohort %>%
      filter(model == model_name, outcome == variable) %>%
      mutate(axis_value = match(g, paper_months), period = "Cohort")
    scale <- scale_x_continuous(breaks = seq_along(paper_months),
                                labels = format(calendar[paper_months], "%m/%y"),
                                limits = c(.45, length(paper_months) + .55), expand = c(0, 0))
    subheading <- "ATT by treatment cohort"
    width <- .77
  } else {
    # The left column lines up states at month 0, regardless of calendar year.
    x <- replication$event %>%
      filter(model == model_name, outcome == variable) %>%
      mutate(axis_value = event, period = if_else(event < 0, "Before", "After"))
    scale <- scale_x_continuous(breaks = c(-5, -3, -1, 0, 2, 4, 6, 8, 10, 12, 14, 16, 18, 20),
                                limits = c(-5.65, 20.65), expand = c(0, 0))
    subheading <- "ATT over time"
    width <- .81
  }

  # Convert FALSE to 0 and TRUE to 1. The first pair of plots gets a and b,
  # the next c and d, and so on.
  letter <- letters[2 * k - 1 + as.integer(by_cohort)]
  # Draw a rectangle from lower to upper for the 95% interval, then put
  # a square at the estimate. The dashed line marks zero.
  ggplot(x, aes(x = axis_value, y = estimate)) +
    geom_rect(aes(xmin = axis_value - width / 2, xmax = axis_value + width / 2,
                  ymin = lower, ymax = upper, fill = period), alpha = .28, na.rm = TRUE) +
    geom_hline(yintercept = 0, linetype = "dashed", linewidth = .38, colour = "#596C79") +
    geom_point(aes(colour = period), shape = 15, size = 1.65) +
    scale_fill_manual(values = period_colors) +
    scale_colour_manual(values = period_colors) +
    scale +
    scale_y_continuous(breaks = scales::breaks_pretty(n = 4),
                       expand = expansion(mult = c(.10, .10))) +
    labs(title = str_glue("({letter})   {subheading}"), x = NULL, y = "ATT") +
    theme_minimal(base_size = 10.5) +
    theme(legend.position = "none", panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = "#E1E8ED"),
          plot.title = element_text(size = 11, colour = ink, face = "bold", margin = margin(b = 4)),
          axis.title.y = element_text(size = 9, colour = ink), axis.text = element_text(colour = ink),
          axis.text.x = element_text(size = if (by_cohort) 8.4 else 9),
          plot.margin = margin(4, 10, 4, 5))
}

# map(1:4, ...) takes the first four outcomes in the order from Step 2.
# plot_grid() puts the event and cohort plots side by side for each row.
make_figure <- function(model_name, subtitle) {
  panels <- map(1:4, function(k) {
    heading <- ggdraw() +
      draw_label(str_glue("Panel {k}.  {figure_labels[k]}"), x = .01, hjust = 0,
                 size = 12.5, fontface = "bold", color = ink)
    charts <- plot_grid(draw_panel(model_name, k, FALSE), draw_panel(model_name, k, TRUE),
                        nrow = 1, rel_widths = c(1.12, 1))
    plot_grid(heading, charts, ncol = 1, rel_heights = c(.145, .855))
  })
  heading <- ggdraw() +
    draw_label("FIGURE 1    Average treatment effects on treated group of SNAP OPP",
               x = .01, y = .70, hjust = 0, size = 16, fontface = "bold", color = ink) +
    draw_label(str_c("NielsenIQ Consumer Panel, 2018-2021     /     ", subtitle),
               x = .01, y = .25, hjust = 0, size = 11, color = "#426371")

  note <- ggdraw() +
    draw_label("Before rollout", x = .01, y = .81, hjust = 0, size = 10.5,
               fontface = "bold", color = period_colors[1]) +
    draw_label("At and after rollout", x = .155, y = .81, hjust = 0, size = 10.5,
               fontface = "bold", color = period_colors[2]) +
    draw_label("Cohort average", x = .341, y = .81, hjust = 0, size = 10.5,
               fontface = "bold", color = period_colors[3]) +
    draw_label("Shading shows pointwise 95% state-clustered intervals.", x = .515, y = .81,
               hjust = 0, size = 10, color = ink) +
    draw_label(paste("Left axes give months relative to rollout. Pre-rollout changes use adjacent months. Estimates from month 0 use month -1 as the baseline.",
                     "Right axes give rollout month and year. Blank positions have no cohort. Some cohorts have only one treated state, so their intervals need caution.",
                     "Shopping outcomes are proportions. All channels enter the score. Targets follow the ERS Liberal Food Plan. Income proxies identify potential SNAP eligibility.", sep = "\n"),
               x = .01, y = .33, hjust = 0, size = 9.4, lineheight = 1.23, color = "#3D5365")
  plot_grid(heading, plot_grid(plotlist = panels, ncol = 1), note,
            ncol = 1, rel_heights = c(.072, .83, .098))
}

# The column number in the subtitle links each figure to Table 2.
figure1 <- make_figure("g_low130", "Column (2)   |   Income below 130% of the federal poverty level")
figure1_state <- make_figure("g_state_income", "Column (3)   |   Income below the state eligibility threshold")

# Save a high-resolution image for slides and a vector PDF for printing.
save_figure <- function(plot, name) {
  ggsave(str_c("output/replication/figures/", name, ".png"), plot, width = 12, height = 12, dpi = 240, bg = "white")
  ggsave(str_c("output/replication/figures/", name, ".pdf"), plot, width = 12, height = 12, device = grDevices::pdf,
         useDingbats = FALSE, bg = "white")
}
save_figure(figure1, "figure1_federal")
save_figure(figure1_state, "figure1_state")
