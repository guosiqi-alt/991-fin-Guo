
# Reproduce Table 1, Table 2 and two income-proxy versions of Figure 1.

# All input and output paths below start from the current working directory.
# In the submission, the cleaned RDS is one folder above this script and the policy CSV is beside it.
# With 2_replicate as my working directory, the read_rds() line expects a copy of the panel there alongside the policy CSV.
folder <- getwd()


# 1. Read the cleaned panel and the monthly policy indicator
# tidyverse handles the data and plots. did checks the estimates, and DRDID fits them.
library(tidyverse)
library(did)
library(DRDID)
# Tested with did 2.1.2 and DRDID 1.2.2. 

# Build the results path once so the tables and both figures go to the same place.
out <- file.path(folder, "results")
# This creates the folder when needed and stays quiet when it already exists.
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Each panel row describes one household in one calendar month.
panel <- read_rds(file.path(folder, "analysis_panel_2018_2021.rds")) %>% as_tibble()
# Each policy row describes one state in one month, so many households can share it.
policy <- read_csv(file.path(folder, "stay_home_state_month.csv"), show_col_types = FALSE)

# The left column gives the variable name in the data. The right gives its table label.
labels <- tribble(
  ~outcome,              ~Outcome,
  # The first three rows cover qualifying online grocery trips and their shares of grocery spending and trips.
  "any_online",          "Propensity to shop online",
  "online_spend_share",  "Online expenditure share",
  "online_trip_share",   "Online trip share",
  # The next three compare food spending shares with Thrifty Food Plan targets.
  "usda_score",          "USDA score",
  "healthy_score",       "Healthy subscore",
  "unhealthy_score",     "Unhealthy subscore"
# Save the order here so the outcomes stay in the same order after joins and reshaping.
) %>% mutate(position = row_number())
# Keep the six variable names together so the functions can work through them in a loop.
outcomes <- labels$outcome

# Stop if a variable is missing or if a household-month occurs twice.
stopifnot(all(outcomes %in% names(panel)), !anyDuplicated(select(panel, hh_id, month)),
          # Expect one policy row per state-month across the 50 states and DC and four years.
          nrow(policy) == 51L * 48L, !anyDuplicated(select(policy, state, month)),
          # Every stay-at-home indicator must be either zero or one.
          all(policy$stay_home %in% 0:1))
# Month 0 is the state's rollout. A household-month in month -1 falls just before rollout.
window <- panel %>% filter(between(event_month, -6L, 20L))


# 2. Table 1. Describe the full event-window sample and its annual income groups ---
# A household with an indeterminate income bracket still contributes to the full sample.
# I use the same calculation for each column group in Table 1.
describe <- function(data, group) {
  # map_dfr repeats the calculation for each outcome and stacks the rows in one table.
  map_dfr(outcomes, function(v) {
    # Double brackets read the column whose name is stored in v.
    x <- data[[v]]
    # The observation count includes every row in the group. Each mean and SD uses its available values.
    tibble(outcome = v, group = group, observations = nrow(data),
           mean = mean(x, na.rm = TRUE), SD = sd(x, na.rm = TRUE))
  })
}

# The order here sets the left-to-right order of the three groups in the display.
groups <- c("Full sample", "At or below 130% FPL", "Above 130% FPL")
# Compute the full-sample column first, then repeat on either side of the annual cutoff.
summary1 <- bind_rows(
  describe(window, groups[1]),
  describe(filter(window, low130_annual == 1L), groups[2]),
  describe(filter(window, low130_annual == 0L), groups[3])
# Add the printed names and keep group order by making it an ordered set of factor levels.
) %>% left_join(labels, by = "outcome") %>% mutate(group = factor(group, levels = groups))

# Four decimal places are for display. All calculations above use the original precision.
four <- function(x) sprintf("%.4f", x)
# Stack the six outcome rows and one row of group sizes before making the table wide.
table1 <- bind_rows(
  # transmute keeps only the named columns and formats their values for printing.
  summary1 %>% transmute(position, Outcome, group, mean = four(mean), SD = four(SD)),
  # Each group's size repeats across outcomes. distinct keeps it once for the bottom row.
  summary1 %>% distinct(group, observations) %>%
    transmute(position = 7L, Outcome = "Observations", group,
              # Put the count under Mean and leave the neighboring SD cell empty.
              mean = scales::comma(observations, accuracy = 1), SD = "")
# Sort by outcome and group before making a pair of columns for each group.
) %>% arrange(position, group) %>%
  # names_glue inserts the group name and statistic into each column heading.
  pivot_wider(names_from = group, values_from = c(mean, SD), names_vary = "slowest",
              names_glue = "{group} {.value}") %>% select(-position)


# 3. Table 2. Define the policy window, stable households and treatment groups
# Oxford C6M. One means a general stay-at-home requirement applied on at least one
# day of the month. A recommendation alone is zero. Join by state AND calendar month.
# The state-month CSV is derived from the Oxford COVID-19 Government Response Tracker:
# https://github.com/OxCGRT/covid-policy-dataset/blob/main/documentation_and_codebook.md
# state_2018 is available for baseline households whose state stayed the same across observed years.
sample_did <- window %>% filter(!is.na(state_2018)) %>%
  rename(state = state_2018) %>%
  # Each panel row should match at most one policy row. Duplicate matches would inflate the sample.
  left_join(select(policy, state, month, stay_home), by = c("state", "month"),
            relationship = "many-to-one") %>%
  # Turn YYYYMM into a running month number. January 2018 is 1 and December 2021 is 48.
  mutate(t = 12L * (month %/% 100L - 2018L) + month %% 100L)
# Check that every household-month has a policy value and that both rollout clocks agree.
stopifnot(!anyNA(sample_did$stay_home),
          all(sample_did$event_month == sample_did$t - sample_did$rollout_2018))

# These two model labels point to the two baseline income columns. Both approximate eligibility.
income_flags <- c(low130 = "low130_2018", state_income = "state_income_2018")
# Fix the order so a state always lines up with the same column of random draws.
states <- sort(unique(sample_did$state))
# The seed makes the random draws for the standard errors repeatable.
set.seed(991)
# Shared state draws keep the dependence between estimates from different months.
# Each row is one draw and each column one state. The same state's observations get the same sign.
multipliers <- matrix(sample(c(-1, 1), 1999L * length(states), replace = TRUE),
                      ncol = length(states))


# 4. Estimate the change from month g-1 to t for one rollout cohort g
# Use one row per household with the outcome observed in both months. Household
# differencing absorbs fixed household and state factors for these nonmovers.
# Comparing the same calendar months removes shocks common to all households.
# fit_dr uses the paper's inverse probability tilting and weighted least squares.
# y0 is the reference outcome, y1 is the comparison outcome, and D marks the treated group.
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
  # A two-month package check has no separate pre-trend test. Figure 1 uses all event months.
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


# 5. Combine the cohort-month estimates and compute state-clustered intervals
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


# 6. Run the same analysis for the federal and state income proxies 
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
    # Only supported estimates enter the averages. Table 2 uses rollout month and later.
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
    # Table 2 uses the overall estimate. Figure 1 uses the event-month and cohort summaries.
    list(overall = overall, event = by_time(cells, "event"), cohort = by_time(post, "g")) %>%
      map(~ mutate(.x, outcome = v, income_definition = model))
  # Turn the outcome-by-outcome results into three tables named overall, event and cohort.
  }) %>% list_transpose(simplify = FALSE) %>% map(list_rbind)
}

# imap runs the function for each income column and passes its matching model name.
fits <- imap(income_flags, estimate_model)
# Collecting one named component stacks the matching tables from the two income models.
collect <- function(component) map(fits, component) %>% list_rbind()
effects <- collect("overall")
# Six outcomes times two models gives twelve overall estimates, each with a positive finite standard error (SE).
stopifnot(nrow(effects) == 12L, all(is.finite(effects$se)), all(effects$se > 0))
# Save the numeric estimates before rounding or adding significance stars.
write_csv(effects, file.path(out, "table2_estimates.csv"))


# 7. Format Tables 1 and 2 and export each as CSV and HTML
# The first three outcomes go under shopping and the remaining three under healthfulness.
panels <- c("Online grocery shopping", "Healthfulness of food-at-home purchases")
# Keep the original paper's column numbers so the models can be compared side by side.
model_names <- c("Main model", "Federal low-income cutoff", "State gross-income cutoff")
model_headers <- paste0("(", 1:3, ") ", model_names)

coef_rows <- effects %>%
  # Bring in the printed outcome names and their intended order.
  left_join(labels, by = "outcome") %>%
  # Divide each estimate by its SE, then compute the two-sided normal p-value.
  mutate(p = 2 * pnorm(-abs(estimate / se)),
         stars = case_when(p < .01 ~ "***", p < .05 ~ "**", p < .10 ~ "*", TRUE ~ ""),
         # Append stars to the estimate and enclose the standard error in parentheses.
         coefficient = str_c(four(estimate), stars), SE = str_c("(", four(se), ")")) %>%
  select(position, Outcome, income_definition, coefficient, SE) %>%
  # Stack the estimate and standard error into two rows for each outcome.
  pivot_longer(c(coefficient, SE), names_to = "statistic", values_to = "value") %>%
  # Odd row numbers hold coefficients and the following even rows hold their standard errors.
  mutate(position = 2L * position - as.integer(statistic == "coefficient"),
         Outcome = if_else(statistic == "SE", "(SE)", Outcome)) %>%
  select(-statistic)

# Use the online indicator's number of observed household-months for each model's observations row.
count_rows <- effects %>% filter(outcome == "any_online") %>%
  transmute(position=13L, Outcome="Observations", income_definition, value=scales::comma(sample_rows, accuracy = 1))

# Append the observation counts and put the two estimated models into separate columns.
table2 <- bind_rows(coef_rows, count_rows) %>%
  pivot_wider(names_from = income_definition, values_from = value) %>%
  arrange(position) %>%
  # A dash in column (1) means SNAP participation is unavailable. The blank SE cell belongs to that dash.
  transmute(Outcome, main = if_else(Outcome == "(SE)", "", "—"), low130, state_income) %>%
  rename_with(~ model_headers, -Outcome)

# Escape characters that HTML could mistake for markup when printing the table text.
escape_html <- function(x) str_replace_all(x, c("&" = "&amp;", "<" = "&lt;"))
# A header can cover several columns, such as one income group above its mean and SD.
header_row <- function(labels, spans = rep(1L, length(labels))) {
  paste0("<tr>", paste0("<th colspan='", spans, "'>", escape_html(labels), "</th>", collapse = ""), "</tr>")
}

# This helper builds a formatted HTML table and also saves the same display values in a CSV.
write_paper_table <- function(tab, header, title, file, notes, sections, se_rows = integer()) {
  n <- ncol(tab)
  # Turn each input row into a single line of HTML.
  lines <- map_chr(seq_len(nrow(tab)), function(i) {
    # Insert a full-width section heading only at the row numbers listed in sections.
    section <- if (i %in% sections) str_glue("<tr class='section'><th colspan='{n}'>{panels[match(i, sections)]}</th></tr>") else ""
    # Leave the left label blank on a standard-error row and select a style for this row.
    label <- if (i %in% se_rows) "" else tab[[1]][i]
    type <- case_when(i %in% se_rows ~ "se", i == nrow(tab) ~ "obs", TRUE ~ "result")
    # The first column supplies the row label. Wrap each remaining value in a table cell.
    values <- tab[i, -1] %>% map_chr(~ escape_html(.x[[1]]))
    cells <- str_c("<td>", values, "</td>", collapse = "")
    # Join the optional heading, row label and values into the finished row.
    str_glue("{section}<tr class='{type}'><th scope='row'>{escape_html(label)}</th>{cells}</tr>")
  })

  # These style rules set spacing, borders and print layout for the displayed table.
  css <- "body{max-width:85rem;margin:3rem auto;padding:0 1.5rem;color:#182022;font:16px/1.4 Georgia,serif}h1{font-size:1.3rem}main{overflow-x:auto}table{width:100%;border-collapse:collapse;border-block:2px solid #333;font-variant-numeric:tabular-nums}thead{border-bottom:1px solid #333}th,td{padding:.32em .55em}thead th{text-align:center;vertical-align:bottom}tbody th{text-align:left;font-weight:normal;min-width:10em}td{text-align:center;white-space:nowrap}.section th{font-weight:bold;background:#f0f2f2;padding-top:.6em}.se td{padding-top:0;color:#333}.obs{border-top:1px solid #999}p{max-width:100ch;font-size:.94em}@page{size:landscape;margin:12mm}@media print{body{margin:0;padding:0;font-size:10pt}main{overflow:visible}table{break-inside:avoid}}"
  # Combine the title, column headers, body, notes and source into a standalone document.
  doc <- c("<!doctype html><html lang='en'><head><meta charset='utf-8'>",
    paste0("<title>", title, "</title><style>", css, "</style></head><body><h1>", title, "</h1>"),
    "<main><table><thead>", header, "</thead><tbody>", lines, "</tbody></table></main>",
    paste0("<p>", escape_html(notes), "</p>"),
    "<p>Source: NielsenIQ Consumer Panel, 2018&ndash;2021. Table format follows <a href='https://doi.org/10.1002/aepp.13528'>Kuan et al. (2025)</a>.</p></body></html>")
  # Derive the CSV name from the HTML name so both versions have the same stem.
  write_csv(tab, file.path(out, str_replace(file, "[.]html$", ".csv")))
  write_lines(doc, file.path(out, file))
}

# Table 1 has two header rows. Each of the three sample groups spans a mean and an SD.
write_paper_table(table1,
  c(header_row(c("", groups), c(1, 2, 2, 2)),
    header_row(c("", rep(c("Mean", "Std. dev."), 3)))),
  "TABLE 1. Summary statistics.", "table1.html",
  c("The window runs from six months before through 20 months after state rollout. Shopping outcomes are proportions. 
    The remaining outcomes are score points.",
    "The paper separates SNAP participants and nonparticipants. 
    Nielsen groups use annual income brackets relative to 130% of the federal poverty guideline (FPL). 
    The full sample includes unclassifiable brackets. 
    Observation counts include all household-months in each group; each outcome uses its available values."),
  # Start the shopping section at outcome 1 and the healthfulness section at outcome 4.
  sections = c(1L, 4L))

# Table 2 groups the two income definitions under the alternative treatment groups heading.
write_paper_table(table2,
  c(header_row(c("", "Main model", "Alternative treatment groups"), c(1, 1, 2)),
    header_row(c("", "", model_names[-1])), header_row(c("Dependent variable", "(1)", "(2)", "(3)"))),
  "TABLE 2. Estimated average treatment effects of SNAP OPP on key dependent variables with robustness checks.",
  "table2.html",
  c("Columns (2) and (3) use baseline 2018 income as a proxy. 
    Actual SNAP participation and EBT use are unobserved. 
    Column (1) is shown with a dash because the main model requires observed SNAP participation.",
    "Parentheses give state-clustered standard errors. 
    Stars use two-sided normal tests with standard errors from state multiplier draws. * p < 0.10, ** p < 0.05, *** p < 0.01. Shopping estimates are in proportion units. Multiply by 100 for percentage points.",
    "Observations count household-months entering each income model before outcome-specific pairing and support restrictions. The observation row uses the online purchase indicator. See table2_estimates.csv for outcome-specific counts. The estimates adjust for Oxford statewide stay-at-home orders. Check the pre-rollout estimates in Figure 1 when interpreting post-rollout effects."),
  # Outcomes have two rows each here, so the second section starts at row 7.
  sections = c(1L, 7L), se_rows = seq(2L, 12L, 2L))


# 8. Figure 1. Plot event months and rollout cohorts for each income model
# Draw the same figure twice, using one income definition at a time.
figure1 <- function(group, group_title) {
  # Figure 1 uses the three shopping outcomes and the full USDA score.
  outcomes <- c(any_online = "Any online grocery purchase",
                online_spend_share = "Online grocery spending share",
                online_trip_share = "Online grocery trip share",
                usda_score = "USDA score")
  # The left column pools cohorts at the same time since rollout.
  event <- fits[[group]]$event %>% rename(event = index) %>% filter(outcome %in% names(outcomes))
  # The right column pools supported post-rollout months within each cohort.
  cohort <- fits[[group]]$cohort %>% rename(g = index) %>% filter(outcome %in% names(outcomes))

  # Order the two horizontal axes chronologically and give shopping effects in percentage points.
  # Keep the event-month labels in numeric order when ggplot uses a discrete axis.
  event_axis <- as.character(-6:20)
  # Match the 48 running month numbers to calendar dates for the cohort labels.
  months <- seq(as.Date("2018-01-01"), by = "month", length.out = 48)
  cohort_axis <- format(months[sort(unique(cohort$g))], "%b %y")
  # One ordered list accommodates the event-month labels on the left and calendar labels on the right.
  axis_order <- c(event_axis, cohort_axis)
  columns <- c("Months from state rollout", "State rollout cohort")

  # Scale the estimates and both interval limits together. USDA score units stay unchanged.
  format_panel <- function(x) {
    x %>% mutate(across(c(estimate, lower, upper), ~ .x * if_else(outcome == "usda_score", 1, 100)),
                 # Factor levels keep the four outcomes, two panels and x-axis labels in order.
                 outcome = factor(outcome, levels = names(outcomes)),
                 panel = factor(panel, levels = columns), x = factor(x, levels = axis_order))
  }

  # Draw separate ribbons and lines on either side of month -1 and across gaps in support.
  e <- event %>% filter(event != -1) %>% arrange(outcome, event) %>%
    # Split the series on either side of the reference month.
    mutate(period = if_else(event < -1, "Before", "After")) %>%
    group_by(outcome, period) %>%
    # Compare each month with the preceding month. A gap starts a new line segment.
    mutate(segment = cumsum(event != lag(event, default = first(event) - 1L) + 1L)) %>%
    # A segment with a single estimate needs its own interval instead of a ribbon.
    group_by(outcome, period, segment) %>% mutate(run_length = n()) %>% ungroup() %>%
    mutate(panel = columns[1], x = as.character(event)) %>% format_panel()
  # Give each cohort estimate a calendar label and apply the same units as on the left.
  h <- cohort %>% mutate(panel = columns[2], x = format(months[g], "%b %y")) %>% format_panel()

  # Include all event months on the axis, even when a month has no estimated effect.
  # Make all combinations of outcome and event month to reserve space on the x-axis.
  axis_frame <- crossing(outcome = levels(e$outcome), x = event_axis) %>%
    mutate(outcome = factor(outcome, levels = names(outcomes)), x = factor(x, levels = axis_order),
           panel = factor(columns[1], levels = columns))
  # The open circle at month -1 is a reference value fixed at zero.
  reference <- filter(axis_frame, x == "-1")

  # Make one letter label for each of the eight combinations of outcome and panel.
  tags <- crossing(outcome = factor(names(outcomes), levels = names(outcomes)),
                   panel = factor(columns, levels = columns)) %>%
    mutate(tag = sprintf("(%s)", letters[row_number()]))
  # Add units beside the outcome names so each row can be read on its own.
  row_titles <- setNames(paste0(unname(outcomes), "\n",
                               c(rep("Percentage points", 3), "Score points")), names(outcomes))
  # Reuse the two colors for lines, points and ribbons throughout the figure.
  colors <- c(Before = "#286899", After = "#AA422D")
  # Only runs with two or more estimates can be connected.
  connected <- filter(e, run_length > 1L)

  ggplot() +
    # Invisible layers hold the axis positions, including months with no supported estimate.
    geom_blank(data = axis_frame, aes(x = x, y = 0)) +
    geom_blank(data = h, aes(x = x, y = 0)) +
    # Draw the zero-effect line across both columns.
    geom_hline(yintercept = 0, linewidth = .35, linetype = "dashed", colour = "grey45") +
    # The vertical divider falls between the reference month and rollout month.
    geom_vline(data = distinct(reference, panel), aes(xintercept = match("-1", event_axis) + .5),
               linewidth = .35, linetype = "dotted", colour = "grey50") +

    # Shading shows the interval around consecutive event-month estimates.
    geom_ribbon(data = connected, aes(x, ymin = lower, ymax = upper, fill = period,
                                      group = interaction(period, segment)), alpha = .18) +
    # Connect estimates only within the same side of rollout and the same uninterrupted segment.
    geom_line(data = connected, aes(x, estimate, colour = period,
                                    group = interaction(period, segment)), linewidth = .5) +
    # Use a bar for an isolated interval and a point for each estimated event-month effect.
    geom_linerange(data = filter(e, run_length == 1L, is.finite(lower)), aes(x, ymin = lower, ymax = upper, colour = period)) +
    geom_point(data = e, aes(x, estimate, colour = period), size = 1.45) +
    # Use a hollow point for the normalized baseline so it can be distinguished from an estimate.
    geom_point(data = reference, aes(x, y = 0), shape = 21, fill = "white", size = 2.4) +
    # Show each cohort's post-rollout average as a point with its own interval when available.
    geom_errorbar(data = filter(h, is.finite(lower)), aes(x, ymin = lower, ymax = upper), width = .24, colour = colors[["After"]]) +
    geom_point(data = h, aes(x, estimate), size = 1.9, colour = colors[["After"]]) +
    # Place each panel letter in its upper left corner.
    geom_text(data = tags, aes(x = -Inf, y = Inf, label = tag), hjust = -.35, vjust = 1.25,
              size = 3.2, fontface = "bold", colour = "#36474F") +

    # Put one outcome in each row. The columns have different x-axes and each row has its own y-scale.
    facet_grid(rows = vars(outcome), cols = vars(panel), scales = "free", switch = "y",
               labeller = labeller(outcome = as_labeller(row_titles))) +
    # Label selected event months and all cohorts to keep the two axes legible.
    scale_x_discrete(breaks = c("-6", "-3", "0", "4", "8", "12", "16", "20", cohort_axis)) +
    # Leave room above estimates and apply the same palette to the line and fill scales.
    scale_y_continuous(expand = expansion(mult = c(.09, .18))) +
    scale_colour_manual(values = colors) + scale_fill_manual(values = colors) +

    # Add the model name, units and interval interpretation to the figure text.
    labs(title = "Figure 1. Average treatment effects on treated group of SNAP OPP",
         subtitle = paste("NielsenIQ Consumer Panel, 2018–2021  | ", group_title),
         x = NULL, y = NULL,
         caption = paste("Blue marks pre-rollout months, red marks post-rollout months, and the open circle marks the reference month (−1).",
                         "Shading and bars show pointwise 95% state-clustered intervals where estimable.",
                         "Groups use 2018 income. SNAP participation is unobserved. Cohort averages give equal weight to supported post-rollout months.",
                         sep = "\n")) +
    # Adjust spacing and rotate the month labels so adjacent dates stay readable.
    theme_minimal(base_size = 10) +
    theme(legend.position = "none", panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
          panel.spacing = grid::unit(1.1, "lines"), strip.text = element_text(face = "bold"),
          strip.text.y.left = element_text(angle = 0, hjust = 1, size = 8.5),
          axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
          plot.title = element_text(face = "bold", size = 15),
          plot.caption = element_text(hjust = 0, size = 8), plot.caption.position = "plot")
}

# These display titles also supply the short model names used in the PNG filenames.
titles <- c(low130 = "Federal income proxy (130% of the poverty guideline)",
            state_income = "State gross-income proxy")
# iwalk passes the title and the matching model name to each call.
iwalk(titles, function(title, model) {
  plot <- figure1(model, title)
  # Save each figure at the same size, resolution and white background.
  ggsave(file.path(out, str_c("figure1_", model, ".png")), plot = plot,
         width = 12, height = 10, units = "in", dpi = 200, bg = "white")
})
# Print the results directory after both tables and figures have been written.
message("Tables and figures saved in ", out)
