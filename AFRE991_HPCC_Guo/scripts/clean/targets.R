# USDA ERS Economic Information Bulletin 102, Tables A.1 and A.2.
# https://ers.usda.gov/sites/default/files/_laserfiche/publications/43680/33405_eib102.pdf
# Combine ERS weekly costs into the 24 categories in the paper. Keep coffee
# and tea. The paper reports average shares in Appendix A2, so the household
# targets are reconstructed from the age and sex schedules.
ers_costs <- function(groups) {
  raw <- read_csv("data/ers_costs.csv", show_col_types = FALSE)
  stopifnot(nrow(raw) == 15L, !anyNA(raw), !anyDuplicated(raw$person))
  # Combine related ERS items, then use all_of(groups) to put the columns
  # in the same order as the household spending data.
  plan <- raw %>%
    mutate(whole_grain = wg_bread + wg_cereal + wg_snack,
           fat_condiment = oil + condiment,
           regular_dairy = regular_dairy + milk_dessert,
           soup = wet_soup + dry_soup) %>%
    select(all_of(groups))
  # Check the sum against the published total. A few cents can come from
  # rounding the separate food costs.
  stopifnot(max(abs(rowSums(plan)-raw$total)) < .031, min(as.matrix(plan)) >= 0)
  # The ERS file lists children, males and females. Switch the last two
  # sets of rows to match the plan numbers used below.
  plan[c(1:5, 11:15, 6:10),]
}

# Ages 1–11 use the same schedule for boys and girls within each age band.
# From age 12, rows 6–10 apply to females and 11–15 to males. Adult schedules
# start at 19 in ERS and 20 in the 2021 Thrifty Food Plan.
make_targets <- function(members, costs, groups, teen_max) {
  # cut() numbers the age groups in order. For example, a 14-year-old
  # falls in group 7. Use row 7 for a girl and row 12 for a boy.
  members %>%
    mutate(age_group = cut(age, breaks = c(0, 1, 3, 5, 8, 11, 13, teen_max, 50, 70, 115),
                           labels = FALSE),
           plan = if_else(sex == "male" & age >= 12, age_group + 5L, age_group)) %>%
    filter(!is.na(plan), !is.na(sex)) %>%
    # Use the row number as the plan ID. The join adds a cost for each of
    # the 24 food groups to every member with a valid age and sex.
    left_join(mutate(costs, plan = row_number()), by = "plan", relationship = "many-to-one") %>%
    dtplyr::lazy_dt() %>%
    # Add the costs across people within each household. Keep a target only
    # when the number of matched members equals the reported household size.
    group_by(household_code, panel_year, purchase_year, household_size) %>%
    summarise(matched = n(), across(all_of(groups), sum), .groups = "drop") %>%
    as_tibble() %>% filter(matched == household_size) %>%
    # pick() selects just the 24 cost columns for the total. Divide each
    # group by that total. A member with a larger plan gets more weight.
    mutate(total = rowSums(pick(all_of(groups))), across(all_of(groups), ~.x/total)) %>%
    select(household_code, panel_year, purchase_year, all_of(groups))
}
