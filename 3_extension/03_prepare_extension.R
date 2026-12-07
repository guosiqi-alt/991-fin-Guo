# Prepare the existing household-month data for the dietary guidelines comparison.
# Script 4 calls this function. All paths start from the project root.
library(tidyverse)

prepare_extension <- function(project) {
  panel <- read_rds(file.path(project, "dga_extension_panel_2018_2021.rds")) %>%
    as_tibble()
  policy <- read_csv(file.path(project, "2_replicate", "stay_home_state_month.csv"),
                     show_col_types = FALSE) %>% select(state, month, stay_home)
  stopifnot(!anyDuplicated(select(panel, hh_id, month)),
            nrow(policy) == 51L * 48L, !anyDuplicated(select(policy, state, month)),
            all(policy$stay_home %in% 0:1))

  # Each row is one household's grocery purchases in one month.
  # The score measures how closely spending matches the Thrifty Food Plan.
  # The spending share is dollars spent on fruit, vegetables and whole grains per $100 of groceries.
  # The saved panel already contains these food groups and the milk measures.
  stable <- panel %>%
    filter(!is.na(state_2018)) %>%
    rename(state = state_2018) %>%
    mutate(t = 12L * (month %/% 100L - 2018L) + month %% 100L,
           event_month = t - rollout_2018)

  # Use the same 2018 households and months to put both measures on a common scale.
  # This reference uses the full baseline year, before restricting to the rollout window.
  baseline <- stable %>%
    filter(month %/% 100L == 2018L, !is.na(low130_2018),
           is.finite(usda_score), is.finite(selected_pct)) %>%
    summarise(tfp_mean = mean(usda_score), tfp_sd = sd(usda_score),
              share_mean = mean(selected_pct), share_sd = sd(selected_pct),
              household_months = n())
  stopifnot(baseline$tfp_sd > 0, baseline$share_sd > 0)

  # Match Script 2's window for both treated and comparison households.
  # Record all states here so the same seed gives Script 2's state multiplier draws.
  window <- stable %>% filter(between(event_month, -6L, 20L))
  states <- sort(unique(window$state))

  # Compare the two outcomes for the same households and months.
  # A household can change its grocery spending mix without changing its total food budget.
  sample <- window %>%
    filter(is.finite(usda_score), is.finite(selected_pct)) %>%
    left_join(policy, by = c("state", "month"), relationship = "many-to-one") %>%
    mutate(tfp_z = (usda_score - baseline$tfp_mean) / baseline$tfp_sd,
           selected_z = (selected_pct - baseline$share_mean) / baseline$share_sd,
           difference_z = selected_z - tfp_z,
           # Descriptions changed in 2021. This check uses milk purchases through 2020.
           whole_milk_to2020_pct = if_else(month <= 202012L, whole_milk_pct, NA_real_))
  stopifnot(nrow(sample) > 0, !anyNA(sample$stay_home))
  list(sample = sample, states = states, baseline = baseline)
}
