# Keep the same purchases and SNAP rollout dates as in the replication.
# Use the 2025–2030 guidelines to reconsider how to measure the basket.
# Only the copy called extension will change.

# 1. Define spending shares and label coverage -------------------------------
# Start with the months that have a USDA score. Use all grocery dollars
# as the denominator here, including foods outside the 24 groups. A share
# of 5 means $5 out of every $100 spent.
extension <- df %>%
  mutate(
    scored = is.finite(usda_score) & grocery_usd > 0 & !bad_price,
    # Divide the dollars with usable labels by total grocery spending.
    label_share = if_else(scored, 100 * label_dollars / grocery_usd, NA_real_),
    # all_of(food_tags) selects the dollar columns by name. across()
    # repeats the same calculation with .x standing for one column at a time.
    across(all_of(food_tags), ~ if_else(scored, 100 * .x / grocery_usd, NA_real_)),
    # Add up protein and calories on the same items before taking the ratio.
    # For example, 60 g in 2,000 kcal gives 30 g per 1,000 kcal.
    density_any = if_else(scored & energy > 0 & label_dollars > 0, 1000 * protein_g / energy, NA_real_),
    # If $60 of a $100 basket has usable labels, keep the protein ratio
    # for both cutoffs. With only $40 covered, keep it for density25 only.
    density25 = if_else(label_share >= 25, density_any, NA_real_),
    density50 = if_else(label_share >= 50, density_any, NA_real_),
    # Among scored months, code a usable density50 as 100 and a missing one
    # as 0. A one-unit change in the average equals one percentage point.
    retained = if_else(scored, as.numeric(is.finite(density50)) * 100, NA_real_),
    year = month %/% 100L
  )

# Check the shares before running the models. core includes two parts,
# items also flagged as sweet (overlap) and the rest (common).
stopifnot(all(between(extension$label_share[extension$scored], 0, 100 + 1e-7)),
          all(extension$core[extension$scored] <= extension$broad[extension$scored] + 1e-7),
          max(abs(extension$core - extension$common - extension$overlap), na.rm = TRUE) < 1e-7,
          all(extension$linked_lines <= extension$lines), all(extension$energy >= 0))
for (tag in food_tags) stopifnot(all(between(extension[[tag]][extension$scored], 0, 100 + 1e-7)))

# 2. Build the two indices using 2018 as the reference year ------------------
# Put grams per 1,000 kcal and spending shares on the same scale. Subtract
# the 2018 mean and divide by the 2018 SD for each component.
components <- c("density50", "protein_food", "sweet", "core", "common")
# Loop over column names. The rows returned by map_dfr() give one mean,
# SD and available count per component for the selected sample.
reference_stats <- function(data, sample) {
  map_dfr(components, function(k) {
    x <- data[[k]]
    tibble(sample, variable = k, available = sum(is.finite(x)), center = mean(x, na.rm = TRUE),
           scale = sd(x, na.rm = TRUE))
  })
}

# For the spending index use all scored months in 2018. For the protein
# density index use only 2018 months that meet the 50% rule. Keep both
# sets of reference values so the same scale applies in later years.
ref <- bind_rows(reference_stats(filter(extension, year == 2018, scored), "all"),
                 reference_stats(filter(extension, year == 2018, is.finite(density50)), "matched"))
stopifnot(all(ref$scale > 0))

# Find exactly one reference row. .data$sample is the column in ref and
# .env$sample is the argument passed to the function.
z_score <- function(x, variable, sample) {
  r <- ref %>% filter(.data$variable == .env$variable, .data$sample == .env$sample)
  stopifnot(nrow(r) == 1)
  (x - r$center) / r$scale
}
extension <- extension %>%
  mutate(
    # Give the three z scores equal weight. Add protein density and
    # subtract the sweetened and processed shares. With the other two
    # fixed, a one SD increase in protein raises the index by one third.
    dga_index = (z_score(density50, "density50", "matched") - z_score(sweet, "sweet", "matched") -
                   z_score(core, "core", "matched")) / 3,

    # Regular soda can lower both spending components. Replace core with common
    # to count a purchase flagged by both rules only once.
    no_overlap = (z_score(density50, "density50", "matched") - z_score(sweet, "sweet", "matched") -
                    z_score(common, "common", "matched")) / 3,

    # Replace protein density with the budget share of basic protein foods.
    # This version also covers months with little nutrition information.
    food_index = (z_score(protein_food, "protein_food", "all") - z_score(sweet, "sweet", "all") -
                    z_score(core, "core", "all")) / 3,

    # The _matched columns keep the original values only where density50
    # is available. This puts the USDA and protein estimates on the same months.
    # Use .names to add these columns alongside the originals for Table 3D.
    across(c(usda_score, healthy_score, unhealthy_score, sweet, core),
           ~ if_else(is.finite(density50), .x, NA_real_), .names = "{.col}_matched")
  )
# Both indices should average zero in their respective 2018 samples.
stopifnot(abs(mean(extension$dga_index[extension$year == 2018], na.rm = TRUE)) < 1e-8,
          abs(mean(extension$food_index[extension$year == 2018], na.rm = TRUE)) < 1e-8,
          all(is.finite(extension$dga_index) == is.finite(extension$density50)))


# 3. Select the outcomes for Table 3 -----------------------------------------
# Each row links a variable to a label, a unit and a panel. Use the row
# number to keep this order after the regressions. Here pp means percentage
# points. For example, sweet measures the share spent on likely sweetened
# items. NielsenIQ only reports total sugar, so grams added are unknown.
outcome_key <- tribble(
  ~outcome,           ~label,                                     ~unit,     ~block,
  "usda_score",       "USDA score",                               "points",  "A",
  "healthy_score",    "Healthy subscore",                         "points",  "A",
  "unhealthy_score",  "Less-healthy subscore",                    "points",  "A",
  "density50",        "Protein in labeled purchases",             "g/1,000 kcal", "B",
  "sweet",            "Likely sweetened foods and drinks",        "pp",      "B",
  "core",             "Selected processed snacks and drinks",     "pp",      "B",
  "dga_index",        "Three-component index",                    "index",   "B",
  "protein_food",     "Selected basic protein foods",              "pp",      "C",
  "produce",          "Fresh and selected frozen produce",        "pp",      "C",
  "grain",            "Selected whole-grain products",            "pp",      "C",
  "dairy",            "Plain milk and identified plain yogurt",    "pp",      "C",
  "oil",              "Olive oil",                               "pp",      "C",
  "meats",            "Selected processed meats",                 "pp",      "C",
  "regular_soda",     "Likely sweetened soft drinks",              "pp",      "C",
  "snack",            "Chips, cookies and candy",                 "pp",      "C",
  "usda_score_matched",      "USDA score",                       "points",  "D",
  "healthy_score_matched",   "Healthy subscore",                 "points",  "D",
  "unhealthy_score_matched", "Less-healthy subscore",            "points",  "D",
  "sweet_matched",           "Likely sweetened foods and drinks", "pp",      "D",
  "core_matched",            "Selected processed snacks and drinks", "pp",   "D",
  "density_any",      "Protein with any positive coverage",       "g/1,000 kcal", "E",
  "density25",        "Protein with at least 25% coverage",       "g/1,000 kcal", "E",
  "broad",            "Broader processed categories",             "pp",      "E",
  "sweet_module",     "Sweet categories using modules alone",     "pp",      "E",
  "overlap",          "Spending flagged by both rules",           "pp",      "E",
  "no_overlap",       "Index without double counting",            "index",   "E",
  "food_index",       "Index using protein food spending",       "index",   "E",
  "label_share",      "Share of dollars with usable labels",      "pp",      "F",
  "retained",         "Probability of reaching 50% coverage",     "pp",      "F"
) %>% mutate(position = row_number())


# 4. Estimate the extension under both income rules ---------------------------
# setdiff() leaves out the six outcomes already estimated in Step 2.
# Use the same regression function for the new ones. For a matched outcome,
# both months of a comparison must have usable protein data.
additional <- setdiff(outcome_key$outcome, outcomes)
new_fits <- estimate_set(extension, additional)
# map2() pairs the two lists in order. For example, bind the old and new
# overall estimates together, then do the same for the event estimates.
fits <- map2(replication, new_fits, bind_rows)
events <- fits$event %>% filter(outcome %in% outcome_key$outcome)
comparison_counts <- fits$audit %>% filter(outcome %in% outcome_key$outcome)

# Adjust the three main p-values together. The .by argument starts a new
# Holm adjustment for each income rule. Leave the other tests unadjusted.
primary <- c("density50", "sweet", "core")
adjustment <- fits$overall %>% filter(outcome %in% primary) %>%
  mutate(holm_p = p.adjust(p, method = "holm"), .by = model) %>%
  select(model, outcome, holm_p)

# For each rule m, .data[[m]] picks its treatment column. A positive value
# identifies households that enter treatment. Average their available months
# from −6 to −1, giving each household-month equal weight in Figure 6.
description <- map_dfr(models, function(m) {
  treated_pre <- extension %>% filter(.data[[m]] > 0L, between(event_month, -6L, -1L))
  map_dfr(outcome_key$outcome, function(v) {
    values <- treated_pre[[v]]
    tibble(model = m, outcome = v, pre_mean = mean(values, na.rm = TRUE),
           pre_sd = sd(values, na.rm = TRUE), pre_months = sum(is.finite(values)))
  })
})
# The label depends only on the outcome. Means and adjusted p-values
# depend on both the outcome and the cutoff, so use two keys for those joins.
effects <- fits$overall %>%
  filter(outcome %in% outcome_key$outcome) %>%
  left_join(outcome_key, by = "outcome") %>%
  left_join(adjustment, by = c("model", "outcome")) %>%
  left_join(description, by = c("model", "outcome")) %>% arrange(position, model)

# Keep the estimates, event paths and sample counts behind the tables and plots.
write_csv(effects, "output/extension/details/estimates.csv")
write_csv(events, "output/extension/details/event_study.csv")
write_csv(comparison_counts, "output/extension/details/comparison_counts.csv")
write_csv(by_category, "output/extension/details/coverage_by_category.csv")
write_csv(by_year, "output/extension/details/coverage_by_year.csv")
write_csv(ref, "output/extension/details/reference_2018.csv")


# 5. Check how the choice of USDA targets affects the scores (Table 4A) ------
# Recalculate the effects with different targets. The household purchases,
# dates and comparison weights stay the same.
source("scripts/analysis/alternative_targets.R")


# 6. Compare the indices on the same observations (Table 4B) ----------------
# First keep the original spending index but restrict it to the matched months.
# Next use 2018 means and standard deviations from those matched months.
# Subtract this version from the density index. The sweetened and snack terms
# cancel, leaving the difference between the two ways of measuring protein.
extension <- extension %>% mutate(
  food_fixed = if_else(is.finite(density50), food_index, NA_real_),
  food_rebased = if_else(is.finite(density50),
    (z_score(protein_food, "protein_food", "matched") -
     z_score(sweet, "sweet", "matched") - z_score(core, "core", "matched")) / 3, NA_real_),
  density_minus_food = dga_index - food_rebased,
  # Check for overlapping products in the spending index as well.
  food_no_overlap = (z_score(protein_food, "protein_food", "all") -
                      z_score(sweet, "sweet", "all") - z_score(common, "common", "all")) / 3
)
# expand_grid() makes eight rows, one for each cutoff and index variant.
# pmap_dfr() runs the model for each row and stacks the overall effects.
extra <- c("food_fixed", "food_rebased", "density_minus_food", "food_no_overlap")
comp <- expand_grid(model = models, outcome = extra) %>%
  pmap_dfr(function(model, outcome) estimate_one(model, outcome, extension)$overall)
# Add the two original indices back to the four variants and put them
# in the order used in Table 4B.
contrast <- bind_rows(effects %>% filter(outcome %in% c("food_index", "dga_index")) %>%
                        select(all_of(names(comp))), comp) %>%
  arrange(model, match(outcome, c("food_index", "food_fixed", "food_rebased", "dga_index",
                                  "density_minus_food", "food_no_overlap")))

write_csv(contrast, "output/extension/details/index_comparison.csv")


# 7. Export Tables 3–4 and Figures 2–6 ---------------------------------------
# Make the tables first. The last two scripts draw Figures 2–5 and then
# the two versions of Figure 6.
source("scripts/display/extension_tables.R")
source("scripts/display/extension_figures.R")
source("scripts/display/food_pyramid.R")
message("Extension complete. See output/extension/")
