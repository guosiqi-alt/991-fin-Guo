# Table 4A. Hold the sample fixed and vary the household targets --------------
# Use the ERS household shares from Table 2 as the baseline. Compare them
# with one set of shares for everyone (A2) and the 2021 household plan (TFP).
scores <- c("usda_score", "healthy_score", "unhealthy_score")
# Use the Table 1 window for descriptive means and standard deviations.
windows <- between(df$event_month, -6L, 20L)
target_names <- c(ers = "ERS Liberal by household", a2 = "A2 average for everyone",
                  tfp = "2021 TFP by household")
# Build the column name from the score and the target. For example,
# healthy_score_tfp uses the Thrifty Food Plan. The ERS score has no suffix.
compare_target <- function(model, outcome, target) {
  tag <- if (target == "ers") outcome else paste0(outcome, "_", target)
  # The two columns must have scores on exactly the same rows of df.
  # Pull the matching ERS estimate from Table 2 by model and outcome.
  same <- is.finite(df[[outcome]])
  stopifnot(identical(same, is.finite(df[[tag]])))
  baseline <- filter(rep_effects, .data$model == .env$model, .data$outcome == .env$outcome)
  stopifnot(nrow(baseline) == 1)
  # The change from ERS is zero by definition for the original estimates.
  if (target == "ers") {
    current <- baseline
    change <- 0
    change_se <- 0
  } else {
    alt <- estimate_one(model, tag, df)
    # Check dates, sample counts and cohort weights against the original fit.
    old <- filter(replication$audit, .data$model == .env$model, .data$outcome == .env$outcome)
    fields <- c("g", "t", "base", "status", "treated", "controls_used", "weight")
    stopifnot(identical(old[fields], alt$audit[fields]),
              alt$overall$observations == baseline$observations)
    current <- alt$overall %>% mutate(outcome = .env$outcome)
    # Each state contributes to both estimates. Subtract its ERS contribution
    # from its alternative contribution before calculating the standard error
    # of the difference. This keeps the two estimates paired.
    original_if <- filter(replication$contributions, .data$model == .env$model, .data$outcome == .env$outcome)
    stopifnot(identical(original_if$state, alt$contributions$state))
    delta <- alt$contributions$influence - original_if$influence
    change <- current$estimate - baseline$estimate
    params <- did::DIDparams(yname = "outcome", tname = "period", idname = "id", gname = "g",
                             data = data.frame(state = original_if$state, period = 1L,
                                             id = seq_along(delta)), n = length(delta),
                             tlist = 1:48, glist = sort(unique(old$g)), control_group = "nevertreated",
                             panel = TRUE, true_repeated_cross_sections = FALSE, bstrap = FALSE,
                             cband = FALSE, biters = 1999L)
    # delta is the first column passed to mboot(), so se[1] gives the
    # standard error for the change in the ATT.
    set.seed(991)
    change_se <- did::mboot(cbind(delta, original_if$influence), params)$se[1]
  }
  # Use the Table 1 window to describe the score itself. change_from_ers
  # compares the estimated effects of rollout under the two targets.
  y <- df[[tag]][windows & same]
  current %>% mutate(target = unname(target_names[target]), mean = mean(y), sd = sd(y),
                     valid = length(y), .after = outcome) %>%
    mutate(change_from_ers = change, change_se = change_se,
           change_p = if (change_se > 0) 2 * pnorm(-abs(change / change_se)) else NA_real_)
}
# Run the three scores under two cutoffs and three targets. pmap_dfr()
# passes one combination at a time and stacks the 18 rows.
comparison <- expand_grid(outcome = scores, model = models, target = names(target_names)) %>%
  pmap_dfr(compare_target)

# Table 4A displays the healthy subscore. Keep all three scores in the CSV.
comparison %>%
  select(-joint_pre_p, -planned) %>%
  write_csv("output/extension/details/target_comparison.csv")
