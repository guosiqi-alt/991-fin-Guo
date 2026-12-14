# Kuan et al. (2025), NielsenIQ replication --------------------------------
# Column (1) needs the SNAP survey, which NielsenIQ does not have. Run
# column (2) with the federal cutoff and column (3) with the state cutoff.
models <- c("g_low130", "g_state_income")
# Match a month number to its calendar date for Figure 1. The labels below
# also set the order of the six outcomes in Tables 1 and 2.
calendar <- seq(as.Date("2018-01-01"), by = "month", length.out = 48)
labels <- tribble(
  ~outcome,             ~label,
  "any_online",         "Propensity to shop online",
  "online_spend_share", "Online expenditure share",
  "online_trip_share",  "Online trips share",
  "usda_score",         "USDA score",
  "healthy_score",      "Healthy subscore",
  "unhealthy_score",    "Unhealthy subscore"
) %>% mutate(position = row_number())
outcomes <- labels$outcome
groups <- c("Full sample", "Below 130% FPL", "At or above 130% FPL")


# 1. Table 1 uses the available months around each state's launch -------------
# Keep available months from six months before rollout through month 20.
# This filter applies to Table 1 only. The full column includes households
# whose income bracket overlaps the cutoff.
window1 <- df %>%
  filter(between(event_month, -6L, 20L)) %>%
  select(low130, all_of(outcomes))

# For each outcome v, x[[v]] pulls the corresponding column. Count all
# household-months in observations and the usable ones in valid. na.rm
# lets each mean and SD use all the data available for that outcome.
describe_group <- function(x, group_name) {
  map_dfr(outcomes, function(v) {
    y <- x[[v]]
    tibble(group = group_name, outcome = v, observations = nrow(x),
           valid = sum(is.finite(y)), mean = mean(y, na.rm = TRUE), sd = sd(y, na.rm = TRUE))
  })
}

# Call the same function three times. bind_rows() stacks the results and
# the factor levels keep the full sample first in the table.
stats1 <- bind_rows(
  describe_group(window1, groups[1]),
  describe_group(filter(window1, low130 == 1L), groups[2]),
  describe_group(filter(window1, low130 == 0L), groups[3])
) %>% left_join(labels, by = "outcome") %>% mutate(group = factor(group, levels = groups))
rm(window1)
write_csv(stats1, "output/replication/details/table1_statistics.csv")


# 2. Table 2 and Figure 1 use the same six outcome regressions ---------------
# Start again from df. Each cohort needs controls observed in the same
# two calendar months, even if those months fall outside a control state's
# own Table 1 window. A household can miss other months.
source("scripts/analysis/group_time_att.R")
# estimate_set() runs six outcomes under each cutoff. The three views
# below all come from those same 12 regressions.
replication <- estimate_set(df, outcomes)

# Use $overall for Table 2. Figure 1 uses $event for months since launch
# and $cohort for states that launched in the same calendar month.
rep_effects <- replication$overall %>%
  select(model, outcome, estimate, se, lower, upper, p, observations, households,
         states, cohorts, comparisons)
write_csv(rep_effects, "output/replication/details/table2_estimates.csv")
write_csv(replication$event, "output/replication/details/figure1_event.csv")
write_csv(replication$cohort, "output/replication/details/figure1_cohort.csv")


# 3. Format the tables and plot the event and cohort estimates ---------------
# Format the estimates already in memory. The CSVs in details keep the
# extra decimal places for checking the results.
source("scripts/display/replication_tables.R")
source("scripts/display/replication_figure.R")
message("Replication complete. See output/replication/")
