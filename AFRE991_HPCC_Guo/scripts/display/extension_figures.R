# Figures 2–5 use the same colors for the federal and state rules ------------
ink <- "#142F40"
muted <- "#456073"
green <- "#006954"
orange <- "#A64216"
pale <- "#E9EFF1"
gray <- "#536875"
model_label <- c(g_low130 = "Federal income cutoff", g_state_income = "State income cutoff")
model_color <- c(g_low130 = "#006F65", g_state_income = "#925028")
number <- function(x) sprintf("%+.3f", x)
# Pass the name, plot and dimensions to export(). ggsave() uses the same
# resolution for Figures 2–6.
export <- function(name, plot, w = 12, h = 7.5) {
  ggsave(file.path("output/extension/figures", paste0(name, ".png")), plot = plot, width = w,
         height = h, dpi = 170, bg = "white", device = ragg::agg_png)
}

# Use one theme for labels and spacing. Match colors by the model names
# so a cutoff keeps the same color across panels.
theme_fig <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(size = 17, face = "bold", colour = ink),
        plot.subtitle = element_text(size = 11, colour = muted, margin = margin(5, 0, 12, 0)),
        plot.caption = element_text(colour = muted, hjust = 0, size = 9, margin = margin(9, 0, 0, 0)),
        plot.title.position = "plot", plot.caption.position = "plot",
        axis.text = element_text(colour = ink), panel.grid.minor = element_blank(),
        strip.text = element_text(colour = ink, face = "bold", hjust = 0, size = 11),
        legend.position = "top", legend.justification = "left", legend.title = element_blank(),
        panel.grid.major.y = element_blank(), plot.margin = margin(12, 18, 10, 15))
scale_group <- function() scale_colour_manual(values = model_color, labels = model_label)

# Figure 2. Sort categories by their Table 3 positions. Use the same dodge
# for each point and its interval so the two income rules stay aligned.
spending <- c("sweet", "core", "protein_food", "produce", "grain", "dairy", "oil", "meats")
pd <- position_dodge(width = .54)
forest <- effects %>% filter(outcome %in% spending) %>%
  mutate(label = fct_reorder(label, -position)) %>%
  ggplot(aes(x = estimate, y = label, colour = model)) +
  geom_vline(xintercept = 0, linetype = 2, colour = muted) +
  geom_errorbar(aes(xmin = lower, xmax = upper), position = pd, orientation = "y", width = .10, linewidth = .75) +
  geom_point(position = pd, size = 2.7) + scale_group() + theme_fig +
  labs(title = "Changes in the household grocery budget", y = NULL, x = "Percentage points",
       subtitle = "Average effects of SNAP OPP with 95% confidence intervals",
       caption = "NielsenIQ 2018–2021  •  All grocery purchases. Intervals use state-level multiplier draws. Categories can overlap.")
export("figure2_spending", forest, 11.2, 6.6)


# Figure 3. facet_wrap() gives each outcome a panel. free_x lets the scale
# change with the units, while the vertical line always marks zero.
primary <- c("density50", "sweet", "core", "dga_index")
titles <- c(density50 = "Protein density  ·  g per 1,000 kcal", sweet = "Sweetened products  ·  pp",
            core = "Processed snacks and drinks  ·  pp", dga_index = "Three-component index  ·  points")
primary_data <- effects %>% filter(outcome %in% primary) %>%
  mutate(outcome = factor(outcome, levels = primary), model = factor(model, levels = rev(models)))
coef <- ggplot(primary_data, aes(estimate, model, colour = model)) +
  geom_vline(xintercept = 0, colour = muted, linetype = 2) +
  geom_errorbar(aes(xmin = lower, xmax = upper), orientation = "y", width = .12, linewidth = .8) +
  geom_point(size = 3.3) + facet_wrap(~outcome, scales = "free_x", labeller = as_labeller(titles)) +
  scale_y_discrete(labels = c(g_low130 = "Federal", g_state_income = "State")) +
  scale_group() + theme_fig + theme(legend.position = "none", panel.spacing = unit(1.6, "lines")) +
  labs(title = "Do the new measures move together?", x = "Average treatment effect", y = NULL,
       subtitle = "NielsenIQ 2018–2021  •  Estimates and 95% confidence intervals under two income definitions",
       caption = "Protein and index require at least 50% of grocery dollars with usable nutrient labels. Spending shares use the full score sample.")
export("figure3_extension", coef, 11.4, 6)

# Figure 4. Event studies for the four extension outcomes
# Before rollout, each point compares adjacent months. From month 0 onward,
# each point compares with month −1. Intervals are pointwise 95% intervals.
# Set the factor levels to keep the same order as Figure 3. Put the
# dashed line halfway between the last pre-month and the rollout month.
evt <- events %>% filter(outcome %in% primary) %>% mutate(outcome = factor(outcome, levels = primary))
es <- ggplot(evt, aes(event, estimate, colour = model, group = model)) +
  geom_hline(yintercept = 0, colour = gray, linewidth = .42) +
  geom_vline(xintercept = -.5, colour = gray, linetype = 2) +
  geom_linerange(aes(ymin = lower, ymax = upper), position = position_dodge(.38), alpha = .68) +
  geom_point(size = 1.4, position = position_dodge(.38)) +
  scale_x_continuous(breaks = seq(-5, 20, 5)) + scale_group() +
  facet_wrap(~outcome, scales = "free_y", labeller = as_labeller(titles)) + theme_fig +
  labs(x = "Months relative to state rollout", y = NULL, title = "Before and after SNAP online purchasing began",
       subtitle = "The dashed line marks rollout. Each point shows a monthly estimate with a pointwise 95% interval.",
       caption = "NielsenIQ 2018–2021  •  Pre-period estimates compare adjacent months. Later estimates use the month before rollout as the baseline.")
export("figure4_event_study", es, 12, 7.8)


# Figure 5. Label coverage varies by category and release year
# Use all grocery purchases before applying the 50% rule. Darker cells mean
# that usable labels cover a larger share of category spending in that year.
# Take the eight selected categories from by_category. geom_tile() uses
# matched_pct for the fill and geom_text() prints that value in each cell.
cover_plot <- by_category %>%
  filter(category %in% c("red_meat", "poultry", "eggs", "whole_grain", "fruit", "sweets", "fish", "other_veg")) %>%
  mutate(name = recode(category, red_meat = "Red meat", poultry = "Poultry", eggs = "Eggs",
                       whole_grain = "Whole grains", fruit = "Whole fruit", sweets = "Sweets", fish = "Seafood",
                       other_veg = "Other vegetables"), name = fct_reorder(name, matched_pct)) %>%
  ggplot(aes(factor(panel_year), name, fill = matched_pct)) +
  geom_tile(width = .98, height = .96) +
  geom_text(aes(label = sprintf("%.1f%%", matched_pct), colour = matched_pct > 56), size = 4.3) +
  scale_fill_gradient(low = "#F0F4F3", high = "#005349", limits = c(0, 100)) +
  scale_colour_manual(values = c("FALSE" = ink, "TRUE" = "white")) +
  theme_fig + theme(legend.position = "none", panel.grid = element_blank()) +
  labs(title = "Which foods have usable protein labels?", x = NULL, y = NULL,
       subtitle = "Percentage of spending with a usable label, by release year and original food group",
       caption = "NielsenIQ 2018–2021  •  Selected categories before restricting household-months. Darker cells indicate higher coverage.")
export("figure5_coverage", cover_plot, 10, 5.6)
