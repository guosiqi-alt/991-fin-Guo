# Compare two measures of grocery purchases around the state rollout of online SNAP.
# In RStudio, set the working directory to the project root or 3_extension and source this file.
library(tidyverse)
library(did)
library(DRDID)

project <- normalizePath(getwd())
if (basename(project) == "3_extension") project <- dirname(project)
out <- file.path(project, "3_extension")
source(file.path(out, "03_prepare_extension.R"), local = TRUE)
inputs <- prepare_extension(project)
sample_did <- inputs$sample
states <- inputs$states
write_csv(inputs$baseline, file.path(out, "baseline_scales.csv"))

# 1. Define the outcomes and income groups.
# The first three rows answer the main question. The other rows show components
# and how the estimates change with different definitions or shorter follow-up.
labels <- tribble(
  ~outcome,                 ~label,
  "usda_score",             "Thrifty Food Plan score (points)",
  "selected_pct",           "Fruit, vegetable and whole-grain spending (percentage points)",
  "difference_z",           "Spending-share effect minus TFP effect (2018 standard deviations)",
  "tfp_z",                  "Thrifty Food Plan score (2018 standard deviations)",
  "selected_z",             "Selected spending share (2018 standard deviations)",
  "fruit_pct",              "Fruit share",
  "vegetable_pct",          "Vegetable share",
  "whole_grain_pct",        "Whole-grain share",
  "no_potato_pct",          "Selected share excluding potatoes",
  "mapped_pct",             "Selected share of classified grocery dollars",
  "coverage95_pct",         "Selected share in months with at least 95% coverage",
  "regular_dairy_pct",      "Regular dairy share",
  "protein_foods_pct",      "Protein foods share",
  "whole_milk_pct",         "Whole milk share of all groceries",
  "whole_among_milk_pct",   "Whole milk share among milk purchases with known fat content",
  "whole_milk_to2020_pct",  "Whole milk share of all groceries through 2020"
)
outcomes <- labels$outcome
income_flags <- c(low130 = "low130_2018", state_income = "state_income_2018")
stopifnot(all(outcomes %in% names(sample_did)))

# Use the same 1,999 sets of state-level random signs as Script 2.
set.seed(991)
multipliers <- matrix(sample(c(-1, 1), 1999L * length(states), replace = TRUE),
                      ncol = length(states))

# 2. Compare each rollout cohort with controls using the month before rollout as the baseline.
fit_dr <- function(y1, y0, D, covariates, i.weights, ...) {
  # The model combines a treatment probability model with a model of changes for controls.
  # inffunc asks for each household's contribution to uncertainty in the effect estimate.
  fit <- DRDID::drdid_imp_panel(y1, y0, D, covariates, i.weights = i.weights, inffunc = TRUE)
  # A failed treatment probability fit stops the calculation before the estimate reaches the table.
  if (fit$ps.flag == 2L) stop("Inverse probability tilting failed for this comparison.")
  fit
}

# One cell means one income model, outcome, rollout cohort and comparison month.
estimate_cell <- function(pair, outcome, cohort, month, verify) {
  # Read the outcome for month -1 and for the comparison month. The comparison month can also be before rollout.
  x <- pair %>% transmute(hh_id, state, treated, prior_order, change_order,
                          y0 = .data[[paste0("prior_", outcome)]], y1 = .data[[outcome]]) %>%
    # A household must have a usable value in both months to contribute a change.
    filter(is.finite(y0), is.finite(y1)) %>% arrange(hh_id)

  # Keep policy histories represented in both groups. A missing control history
  # for any treated household makes this contrast unsupported.
  # For each combination of initial order and change in order, count treated households and controls.
  support <- x %>% group_by(prior_order, change_order) %>%
    summarise(n_treated = sum(treated), n_control = sum(!treated), .groups = "drop")
  # Record calendar time, time since rollout, and the number of matched treated households.
  info <- tibble(outcome = outcome, g = cohort, t = month, event = month - cohort,
                 treated_pairs = sum(x$treated))
  # If a treated policy history has no controls, keep a missing estimate in the audit.
  if (!any(x$treated) || !any(!x$treated) || any(support$n_treated > 0 & support$n_control == 0)) {
    return(list(cell = mutate(info, att = NA_real_, package_error = NA_real_)))
  }
  # semi_join keeps households whose policy history is present on both sides.
  x <- semi_join(x, filter(support, n_treated > 0, n_control > 0),
                 by = c("prior_order", "change_order"))

  # Keep independent covariates only. For example, both order variables are
  # constant before COVID. In those comparisons the model needs only an intercept.
  # Build the model columns from the initial stay-at-home indicator and its change.
  design <- model.matrix(~ prior_order + change_order, data = x)
  # The QR decomposition identifies which columns add independent information.
  rank <- qr(design)
  design <- design[, rank$pivot[seq_len(rank$rank)], drop = FALSE]
  # Give every paired household weight one. ATT is the average effect on the treated group.
  fit <- fit_dr(x$y1, x$y0, as.integer(x$treated), design, rep(1, nrow(x)))

  # Independent did check on three prespecified comparisons per income definition.
  # The two package periods represent g-1 and t. The first-treatment group is 2,
  # and never-treated controls are coded 0, as required by did::att_gt().
    # Leave the check missing on the cells where the second calculation is not requested.
  error <- NA_real_
  if (verify) {
    # Reuse the independent covariates from the first fit. R adds the intercept in a formula.
    columns <- setdiff(colnames(design), "(Intercept)")
    formula <- if (length(columns)) reformulate(columns) else ~ 1
    # Give each paired household a temporary ID for this two-period package check.
    long <- x %>% mutate(id = row_number(), first_treat = if_else(treated, 2L, 0L)) %>%
      # Reshape the two outcome columns into two observations per household.
      pivot_longer(c(y0, y1), names_to = "when", values_to = "value") %>%
      mutate(period = if_else(when == "y0", 1L, 2L))
    # Ask did to call the same estimator so the two point estimates are comparable.
    check <- suppressMessages(did::att_gt(yname = "value", tname = "period", idname = "id", gname = "first_treat",
                         data = as.data.frame(long), panel = TRUE, xformla = formula,
                         control_group = "nevertreated", base_period = "universal",
                         est_method = fit_dr, bstrap = FALSE, cband = FALSE))
    # Compare the period-two estimate to the direct fit and stop if the difference exceeds tolerance.
    error <- abs(fit$ATT - check$att[check$t == 2L])
    stopifnot(length(error) == 1L, error < 1e-7)
  }

  # Add household contributions within states so the standard error can allow dependence within a state.
  state_scores <- x %>% mutate(score = fit$att.inf.func / nrow(x)) %>% group_by(state) %>%
    summarise(score = sum(score), .groups = "drop") %>% mutate(g = cohort, t = month, outcome = .env$outcome)
  # Return the estimated effect and its state contributions together for pooling later.
  list(cell = mutate(info, att = fit$ATT, package_error = error), scores = state_scores)
}


# 3. Average the estimates across cohorts and calculate state-clustered intervals.
# Weight each post-rollout cell by the number of households in that cohort.
# Within one cohort this gives each supported post-rollout month equal weight.
pool <- function(cells, scores, roster) {
  # Attach the number of distinct households in each cohort to every included estimate for that cohort.
  cells <- left_join(cells, count(roster, g, name = "households"), by = "g")
  # Sum the weights over the included cells. A cohort with several months appears several times.
  total <- sum(cells$households)
  # This is the average reported for the selected set of cohort-month cells.
  average <- weighted.mean(cells$att, cells$households)

  # Combine the state contributions using the same weights as the point estimate.
  sampling <- scores %>% inner_join(select(cells, g, t, households), by = c("g", "t")) %>%
    group_by(state) %>% summarise(s = sum(score * households / total), .groups = "drop")
  # This term accounts for uncertainty in each cohort's share of the sample.
  weight_change <- cells %>% group_by(g) %>%
    summarise(change = sum(att - average) / total, .groups = "drop")
  # Allocate that part to states using their household counts within each cohort.
  weights <- roster %>% count(state, g) %>% inner_join(weight_change, by = "g") %>%
    group_by(state) %>% summarise(w = sum(n * change), .groups = "drop")
  # Add the two contributions for each state. A missing contribution on either side counts as zero here.
  influence <- tibble(state = states) %>% left_join(sampling, by = "state") %>%
    left_join(weights, by = "state") %>% transmute(value = replace_na(s, 0) + replace_na(w, 0)) %>% pull(value)
  # The combined state contributions should sum to zero, apart from rounding.
  stopifnot(abs(sum(influence)) < 1e-6)

  # An uncertainty interval needs variation across more than one contributing state.
  se <- if (nrow(sampling) > 1L && sum(abs(influence)) > 1e-12) {
    # Apply all sets of random signs to the state contributions and take the SD of the resulting values.
    sd(drop(multipliers %*% influence))
  } else NA_real_
  # Use a normal critical value for a pointwise 95% interval. A household can appear in several pairs.
  tibble(estimate = average, se = se, lower = average - qnorm(.975) * se,
         upper = average + qnorm(.975) * se, treated_pairs = sum(cells$treated_pairs))
}

# Verify the overall point estimate with did's simple aggregation of the same cells.
# The temporary package object is used for the point estimate only.
check_overall <- function(cells, roster, estimate) {
  # One row per cohort carries the number of households as its weight for this check.
  counts <- roster %>% count(g, name = ".w") %>% mutate(id = row_number(), time = min(cells$t))
  # Tell did which columns and periods describe these stored estimates.
  params <- did::DIDparams(yname = "y", tname = "time", idname = "id", gname = "g",
                           data = as.data.frame(counts), control_group = "nevertreated",
                           true_repeated_cross_sections = FALSE, bstrap = FALSE, cband = FALSE,
                           tlist = sort(unique(c(cells$t, cells$g))), glist = sort(unique(cells$g)), panel = TRUE)
  # Wrap the existing estimates in the format did expects. The zero matrix is for the point-estimate check only.
  object <- did::MP(group = cells$g, t = cells$t, att = cells$att, V_analytical = NULL, se = NULL,
                    c = NULL, inffunc = matrix(0, nrow(counts), nrow(cells)), n = nrow(counts), DIDparams = params)
  # Simple aggregation weights the supplied effects by cohort size.
  checked <- did::aggte(object, type = "simple", bstrap = FALSE, cband = FALSE)$overall.att
  # The check should differ only by floating-point rounding.
  stopifnot(abs(estimate - checked) < 1e-10)
  checked
}


# 4. Estimate each outcome under both income definitions. 
# flag names the income column and model is the short name used in the output.
estimate_model <- function(flag, model) {
  # Drop unknown baseline income groups before assigning the comparison groups.
  data <- sample_did %>% filter(!is.na(.data[[flag]])) %>%
    # g is the rollout month for a below-cutoff household treated during the study. Controls get zero.
    mutate(g = if_else(.data[[flag]] == 1L & rollout_2018 <= 48L, rollout_2018, 0L))
  # Above-cutoff households and eligible households in states adopting after the
  # study period are controls. The reference month is always the month before rollout.
  # Store a small table for each calendar month to avoid searching the whole panel for every pair.
  months <- data %>% nest(.by = t) %>% arrange(t)
  # Name the tables by month number so a cohort's reference month can be looked up directly.
  month_data <- set_names(months$data, months$t)
  # Work through the distinct positive rollout months in chronological order.
  cohorts <- data %>% filter(g > 0) %>% distinct(g) %>% arrange(g) %>% pull(g)

  estimates <- map(cohorts, function(cohort) {
    message(model, " — rollout cohort ", cohort, " (January 2018 = 1)")
    # Take only the cohort of interest and the controls in the reference month.
    reference <- month_data[[as.character(cohort - 1L)]] %>% filter(g %in% c(0L, cohort)) %>%
      # Give all baseline outcomes a prior_ prefix so both values survive the household join.
      select(hh_id, prior_order = stay_home, all_of(outcomes)) %>% rename_with(~ str_c("prior_", .x), all_of(outcomes))
    # Keep available comparison months in the window and omit the reference month itself.
    comparison_months <- intersect(months$t, cohort + setdiff(-6:20, -1L))
    map(comparison_months, function(month) {
      # Select the same two groups in the comparison month.
      pair <- month_data[[as.character(month)]] %>% filter(g %in% c(0L, cohort)) %>%
        # Joining on the household ID keeps only households observed in both months.
        inner_join(reference, by = "hh_id") %>%
        # change_order is the difference between the two months' stay-at-home indicators.
        mutate(treated = g == cohort, change_order = stay_home - prior_order)
      # These three comparisons also receive the independent did check defined above.
      verify <- (cohort == min(cohorts) && month == cohort) ||
        (cohort == 28L && month == 29L) || (cohort == 29L && month == 31L)
      # Fit one effect per outcome. Flatten the lists from the month and cohort loops afterward.
      map(outcomes, ~ estimate_cell(pair, .x, cohort, month, verify))
    }) %>% list_flatten()
  }) %>% list_flatten()

  # Stack all cell records for the audit, then stack their available state contributions separately.
  audit <- map(estimates, "cell") %>% list_rbind()
  scores <- map(estimates, "scores") %>% list_rbind()
  map(outcomes, function(v) {
    # Each outcome can have a different number of observed household-months.
    rows <- data %>% filter(is.finite(.data[[v]]))
    # Count each household once when building its cohort's weight.
    roster <- rows %>% distinct(hh_id, state, g)
    # The overall average includes supported comparisons from rollout month onward.
    cells <- audit %>% filter(outcome == v, is.finite(att))
    post <- cells %>% filter(event >= 0L)
    # Keep this outcome's state contributions for its standard errors.
    contributions <- scores %>% filter(outcome == v)
    combine <- function(z) pool(z, contributions, roster)
    # Reuse the pooling function for all cells sharing an event month or a rollout cohort.
    by_time <- function(z, key) {
      z %>% group_by(index = .data[[key]]) %>% group_modify(~ combine(.x)) %>% ungroup()
    }

    # Store the pooled effect, the number of observed rows, and the checks on the underlying estimates.
    overall <- combine(post) %>% mutate(sample_rows = nrow(rows),
      package_att = check_overall(post, roster, estimate), checks = sum(is.finite(cells$package_error)),
      skipped = sum(audit$outcome == v & is.na(audit$att)))
    # At least one supported comparison must pass the independent check for this outcome.
    stopifnot(overall$checks > 0L)
    # Save the overall, event-month and cohort estimates as numerical tables.
    list(overall = overall, event = by_time(cells, "event"), cohort = by_time(post, "g")) %>%
      map(~ mutate(.x, outcome = v, income_definition = model))
  # Turn the outcome-by-outcome results into three tables named overall, event and cohort.
  }) %>% list_transpose(simplify = FALSE) %>% map(list_rbind)
}

fits <- imap(income_flags, estimate_model)
effects <- map(fits, "overall") %>% list_rbind() %>% left_join(labels, by = "outcome")
stopifnot(nrow(effects) == length(outcomes) * length(income_flags),
          all(is.finite(effects$se)), all(effects$se > 0))

# 5. Save full-precision estimates and a short table for class.
# The third row for each income definition tests the difference between the two standardized effects.
write_csv(effects, file.path(out, "extension_estimates.csv"))
map(fits, "event") %>% list_rbind() %>% rename(event_month = index) %>%
  write_csv(file.path(out, "extension_event_estimates.csv"))
map(fits, "cohort") %>% list_rbind() %>% rename(rollout_month_index = index) %>%
  write_csv(file.path(out, "extension_cohort_estimates.csv"))

display <- effects %>%
  filter(outcome %in% c("usda_score", "selected_pct", "difference_z")) %>%
  transmute(`Income definition` = recode(income_definition,
              low130 = "Federal 130% FPL", state_income = "State income cutoff"),
            Outcome = label, ATT = sprintf("%.3f", estimate), SE = sprintf("%.3f", se),
            `95% CI` = sprintf("[%.3f, %.3f]", lower, upper))
write_csv(display, file.path(out, "extension_table.csv"))
write_lines(c(
  "<!doctype html><html lang='en'><head><meta charset='utf-8'><title>Extension estimates</title>",
  "<style>body{font:16px Georgia,serif;max-width:65rem;margin:2rem auto}table{border-collapse:collapse}td,th{padding:.5rem;text-align:left;border-bottom:1px solid #aaa}</style></head><body>",
  "<h1>SNAP online purchasing and household grocery spending</h1>",
  as.character(knitr::kable(display, format = "html")),
  "<p>ATT is the average estimated effect on the treated group. Both outcomes use the same household-months within each income definition. The paired difference uses 2018 standard deviations. Intervals are pointwise 95% intervals from state-level multiplier draws.</p></body></html>"
), file.path(out, "extension_table.html"))
print(display, n = Inf, width = Inf)
