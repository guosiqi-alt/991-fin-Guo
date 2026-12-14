# 1. Build each household's grocery basket ------------------------------------
# Combine groceries from online and in-store trips. Purchases without a usable
# nutrition label still count toward grocery spending and the USDA scores.
extra_cols <- c(food_tags, "label_dollars", "energy", "protein_g", "lines", "linked_lines")
monthly_basket <- function(trips, files, products) {
  # Read the pieces for one batch and stack them. The product list contains
  # only groceries. Match both keys so each purchase line appears once.
  items <- map(files, read_rds) %>% list_rbind() %>%
    inner_join(products, by = c("upc", "code"), relationship = "many-to-one") %>%
    select(-upc, -code) %>%
    mutate(covered = is.finite(grams) & is.finite(kcal) & is.finite(quantity) & quantity > 0)

  # Keep separate totals by food group and label availability for Figure 5.
  # lazy_dt() lets data.table handle the grouped sums. as_tibble() brings
  # the result back for the next join.
  audit <- items %>% dtplyr::lazy_dt() %>%
    group_by(category, covered) %>%
    summarise(dollars = sum(dollars), lines = n(), .groups = "drop") %>%
    as_tibble()

  # Start with one row per item and sum by trip. max(perishable) is 1
  # as soon as one item is perishable. lowest flags a negative net price.
  receipts <- items %>%
    dtplyr::lazy_dt() %>%
    group_by(trip_code_uc) %>%
    summarise(spending = sum(dollars), fresh = max(perishable),
              lowest = min(dollars), .groups = "drop") %>%
    as_tibble() %>%
    mutate(grocery = TRUE, bad = !is.finite(spending) | lowest < 0)

  # Join back to all reported trips. A trip with no food match gets zero
  # grocery dollars. For an online retailer with a perishable item, count
  # all grocery dollars on the receipt as online spending.
  totals <- trips %>%
    left_join(receipts, by = "trip_code_uc", relationship = "one-to-one") %>%
    mutate(grocery = coalesce(grocery, FALSE),
           online = online_store & coalesce(fresh == 1, FALSE),
           spending = if_else(grocery, spending, 0),
           online_spending = if_else(online, spending, 0),
           bad = coalesce(bad, FALSE)) %>%
    dtplyr::lazy_dt() %>%
    group_by(household_code, month) %>%
    # sum() counts TRUE values, so each qualifying trip contributes once.
    summarise(grocery_trips = sum(grocery), online_trips = sum(online),
              grocery_usd = sum(spending), online_usd = sum(online_spending),
              bad_price = max(bad), .groups = "drop") %>%
    as_tibble()

  # First match each trip to a household and month. Then match each item
  # to its trip. pos now gives the row in totals for every purchase line.
  key <- paste(totals$household_code, totals$month)
  trip_to_month <- match(paste(trips$household_code, trips$month), key)
  pos <- trip_to_month[match(items$trip_code_uc, trips$trip_code_uc)]
  stopifnot(!anyNA(pos))
  # rowsum() groups the values by pos. The row names give the positions
  # to fill in out. A recorded month with no groceries keeps its zero.
  monthly_sum <- function(values) {
    out <- numeric(length(key))
    parts <- rowsum(values, pos, reorder = FALSE)
    out[as.integer(rownames(parts))] <- parts[, 1]
    out
  }
  # A TRUE flag keeps the full line price and FALSE gives zero. Repeat
  # this for each spending category. For protein and calories multiply the
  # per-package value by the quantity, using the same covered items for both.
  for (tag in food_tags) totals[[tag]] <- monthly_sum(items$dollars * items[[tag]])
  totals$label_dollars <- monthly_sum(items$dollars * items$covered)
  totals$lines <- monthly_sum(rep(1, length(pos)))
  totals$linked_lines <- monthly_sum(as.numeric(items$covered))
  totals$energy <- monthly_sum(if_else(items$covered, items$quantity * items$kcal, 0))
  totals$protein_g <- monthly_sum(if_else(items$covered, items$quantity * items$grams, 0))
  items <- items %>% select(trip_code_uc, dollars, category)

  # Use all shopping channels for the USDA score. Only assigned items get
  # a column below. The total grocery dollars above still include every food.
  basket <- items %>%
    filter(!is.na(category)) %>%
    left_join(select(trips, trip_code_uc, household_code, month),
              by = "trip_code_uc", relationship = "many-to-one") %>%
    dtplyr::lazy_dt() %>%
    group_by(household_code, month, category) %>%
    summarise(amount = sum(dollars), .groups = "drop") %>%
    as_tibble() %>%
    # Set all 24 levels before pivot_wider(). names_expand keeps a column
    # even if nobody in the batch bought from that group.
    mutate(category = factor(category, levels = food_groups)) %>%
    pivot_wider(names_from = category, values_from = amount,
                names_expand = TRUE, values_fill = 0)

  # The left join keeps the months with no classified foods. Fill their
  # missing group amounts with zero before adding across columns.
  monthly <- totals %>%
    left_join(basket, by = c("household_code", "month"), relationship = "one-to-one") %>%
    mutate(bad_price = as.logical(bad_price),
           across(all_of(food_groups), ~ replace_na(.x, 0)))
  list(baskets = monthly, audit = audit)
}


# 2. Save a temporary summary per year to limit memory use --------------------
annual_path <- function(y) file.path(work, paste0("grocery_", y, ".rds"))
annual_baskets <- function(y) {
  message(y, " - Classifying scanned groceries")
  folder <- batch_folder(y)
  # Use the same product lookup for all 24 batches in this release.
  products <- products_for_year(y, modules, bridge, nutrients)
  trip_list <- readRDS(file.path(folder, "trips.rds"))
  monthly <- list()
  for (b in batches) {
    if (b %% 6 == 1) message(y, " - Household batch ", b, " of 24")
    # Match batch b to the same set of trips by name. Save the basket and
    # the coverage totals together for each batch.
    files <- list.files(file.path(folder, b), full.names = TRUE)
    monthly[[b]] <- monthly_basket(trip_list[[as.character(b)]], files, products)
  }
  # Pull the baskets out of each list and stack them. Add up the smaller
  # coverage tables by category and label status within the year.
  annual <- map_dfr(monthly, "baskets") %>% mutate(panel_year = y)
  by_food <- map_dfr(monthly, "audit") %>%
    summarise(dollars = sum(dollars), lines = sum(lines), .by = c(category, covered)) %>%
    mutate(panel_year = y)
  # Check that grouping by food or by household gives the same dollars and lines.
  stopifnot(abs(sum(by_food$dollars)-sum(annual$grocery_usd)) < .05,
            sum(annual$lines) == sum(by_food$lines))
  saveRDS(list(data = annual, audit = by_food), annual_path(y), compress = FALSE)
}
walk(years, annual_baskets)

# 3. Measure nutrition label coverage ---------------------------------------------
rm(nutrients, bridge, modules)
invisible(gc())
# Count unclassified groceries in the coverage totals as well.
by_food <- map_dfr(years, ~ readRDS(annual_path(.x))$audit) %>%
  mutate(category = replace_na(category, "unassigned"))
# dollars[covered] selects spending with usable labels. The same function
# gives annual or category totals depending on the group_by() below.
coverage_totals <- function(data) {
  data %>% summarise(spending = sum(dollars), matched = sum(dollars[covered]),
                     matched_pct = 100 * matched/spending, n_lines = sum(lines),
                     lines_pct = 100 * sum(lines[covered])/n_lines, .groups = "drop")
}
by_category <- by_food %>% group_by(panel_year, category) %>% coverage_totals()
by_year <- by_food %>% group_by(panel_year) %>% coverage_totals()


annual <- map(years, ~ readRDS(annual_path(.x))$data)
stopifnot(all(abs(by_year$spending-map_dbl(annual, ~ sum(.x$grocery_usd))) < .05))

# 4. Build recommended shares for each household -----------------------------
# The main score uses household targets from the ERS Liberal Food Plan.
# For Table 4, also calculate scores using the same A2 shares for everyone
# and household-specific 2021 Thrifty Food Plan shares.
source("scripts/clean/targets.R")
ers <- ers_costs(food_groups)
# Match the order of the food groups before comparing columns. A2 gives
# one target per category for all households.
a2 <- read_csv("data/a2.csv", show_col_types = FALSE) %>% arrange(match(category, food_groups))
stopifnot(identical(a2$category, food_groups), near(sum(a2$paper_target), 100))


# Use the purchase year for age, even if a trip falls just outside the release
# year. When two releases overlap, score_month() uses the later roster.
roster_years <- annual %>%
  map(~ distinct(.x, household_code, panel_year, purchase_year = month %/% 100L)) %>%
  list_rbind() %>%
  left_join(panel, by = c("household_code", "panel_year"), relationship = "many-to-one")

# Stack the roster so each row represents one person. For member_1_birth,
# the first part of the name identifies member_1 and .value creates the
# birth column. The same pattern brings in that person's sex code.
members <- roster_years %>%
  select(household_code, panel_year, purchase_year, household_size,
         ends_with("_birth"), ends_with("_relationship_sex")) %>%
  mutate(male_head_relationship_sex = 1L, female_head_relationship_sex = 2L) %>%
  pivot_longer(
    cols = c(ends_with("_birth"), ends_with("_relationship_sex")),
    names_to = c("person", ".value"),
    names_pattern = "(.*)_(birth|relationship_sex)$"
  ) %>%
  filter(!is.na(birth)) %>%
  mutate(
    age = purchase_year - as.integer(str_sub(birth, 1, 4)),
    sex = case_when(relationship_sex %in% c(1, 3, 5) ~ "male",
                    relationship_sex %in% c(2, 4, 6) ~ "female")
  )

# For example, if two plans assign $8 and $4 to fruit and their weekly
# budgets are $70 and $30, the household target is (8 + 4) / (70 + 30).
# The last argument gives the oldest age in the teen group for each plan.
targets <- make_targets(members, ers, food_groups, 18)
tfp_targets <- make_targets(members, tfp, food_groups, 19)
stopifnot(max(abs(rowSums(targets[food_groups])-1)) < 1e-9,
          max(abs(rowSums(tfp_targets[food_groups])-1)) < 1e-9)

rm(roster_years, members)
invisible(gc())


# 5. Calculate the monthly outcomes using one calendar month at a time ------------
# Use the 13 healthy groups for one subscore and the other 11 for the second.
healthy <- c("coffee_tea", "dark_green", "eggs", "fish", "fruit", "legumes",
             "lower_fat_dairy", "nuts_seeds", "other_veg", "potato", "poultry",
             "red_orange", "whole_grain")

# Score = 1 / sum of squared gaps between actual and recommended shares.
# Both subscores keep the full basket denominator. A higher score means a
# closer fit to the target, including for the less-healthy groups.
score <- function(squared_gaps, groups, valid) {
  # Select the relevant columns and add the squared gaps across each row.
  # Leave a score missing if the distance is zero or the basket is invalid.
  distance <- rowSums(squared_gaps[, groups, drop = FALSE])
  if_else(valid & is.finite(distance) & distance > 0, 1 / distance, NA_real_)
}

score_month <- function(m) {
  x <- map(annual, ~ filter(.x, month == m)) %>% list_rbind()

  # If a month spans two releases, add the dollars and trips before
  # calculating shares. Use the later panel_year for the household roster.
  if (anyDuplicated(x$household_code)) {
    x <- x %>%
      dtplyr::lazy_dt() %>%
      group_by(household_code) %>%
      summarise(panel_year = max(panel_year), bad_price = any(bad_price),
                across(c(grocery_trips, online_trips, grocery_usd, online_usd,
                         all_of(food_groups), all_of(extra_cols)), sum), .groups = "drop") %>%
      as_tibble()
  }

  # Start both target joins from the same household keys. This puts each
  # target on the same row as that household's spending.
  keys <- x %>%
    select(household_code, panel_year) %>%
    mutate(purchase_year = m %/% 100L)
  align <- function(benchmark) {
    keys %>% left_join(benchmark, by = c("household_code", "panel_year", "purchase_year"),
                       relationship = "many-to-one") %>% select(all_of(food_groups)) %>% as.matrix()
  }

  # Each row is a basket and each column is a food group. rowSums() gives
  # the amount assigned to the 24 groups for each household.
  spending <- as.matrix(select(x, all_of(food_groups)))
  target_shares <- align(targets)
  tfp_shares <- align(tfp_targets)
  mapped <- rowSums(spending)

  # Use two denominators here. With $100 spent, $95 classified and $19 on
  # fruit, coverage is 95/100 and the fruit share is 19/95 = 20%. If the
  # target is 15%, the fruit term in the score is (0.20 − 0.15)^2.
  actual_shares <- spending / mapped
  coverage <- if_else(x$grocery_usd > 0, mapped / x$grocery_usd, NA_real_)
  # Require at least 90% classified, valid prices and complete targets for
  # both plans. The small tolerance allows for rounding at exactly 90%.
  valid <- is.finite(coverage) & coverage >= 0.90 - 1e-10 & !x$bad_price &
    is.finite(rowSums(target_shares)) & is.finite(rowSums(tfp_shares))
  stopifnot(all(coverage[valid] <= 1+1e-8))

  # Use all 24 columns for the USDA score. setdiff() picks the 11 columns
  # outside the healthy group for the other subscore.
  three_scores <- function(gaps) {
    tibble(usda_score = score(gaps, food_groups, valid),
           healthy_score = score(gaps, healthy, valid),
           unhealthy_score = score(gaps, setdiff(food_groups, healthy), valid))
  }
  # Keep the ERS scores for Table 2. The suffixes _tfp and _a2 identify the
  # two alternative sets of scores for Table 4.
  main <- three_scores((actual_shares - target_shares)^2)
  sensitivity <- three_scores((actual_shares - tfp_shares)^2) %>%
    rename_with(~paste0(.x, "_tfp"))
  # sweep(..., 2, ...) subtracts one A2 target per column from every row.
  # Divide by 100 because the A2 file reports percentages.
  published <- three_scores(sweep(actual_shares, 2, a2$paper_target/100, "-")^2) %>%
    rename_with(~paste0(.x, "_a2"))
  stopifnot(identical(is.finite(main$healthy_score), valid),
            identical(is.finite(published$healthy_score_a2), valid),
            identical(is.finite(sensitivity$healthy_score_tfp), valid))
  # A reported month with no online trip gets any_online = 0. No trip
  # record means there is no row. Divide online dollars by grocery dollars
  # and online trips by grocery trips only when the denominator is positive.
  shopping <- x %>%
    transmute(
      household_code, panel_year, month = m,
      grocery_trips, online_trips, grocery_usd, online_usd, bad_price,
      across(all_of(extra_cols)),
      mapped_share = coverage,
      any_online = as.integer(online_trips > 0),
      online_spend_share = if_else(grocery_usd > 0 & !bad_price,
                                   online_usd / grocery_usd, NA_real_),
      online_trip_share = if_else(grocery_trips > 0, online_trips / grocery_trips, NA_real_)
    )
  bind_cols(shopping, main, sensitivity, published)
}

# Collect each calendar month once. Run score_month() for each one and
# stack the rows after combining any overlap between releases.
months <- sort(unique(unlist(map(annual, "month"))))
monthly_outcomes <- map_dfr(months, score_month)
rm(annual, targets, tfp_targets)
invisible(gc())


# 6. Merge the monthly outcomes, income and policy dates into df --------------
# The stay-at-home variable equals one if a statewide requirement applied
# on at least one day of the month. Match by state and calendar month.
policy <- read_csv("data/stay_home_state_month.csv", show_col_types = FALSE) %>%
  select(state, month, stay_home)

location <- panel %>%
  select(household_code, panel_year, state, start_month, rollout)

# Exclude interstate movers first. Louisiana, Montana and Alaska launched
# after 2021, so nonmovers there are controls even if income is missing.
# Elsewhere, leave an unclear income group as NA. Households below the
# cutoff enter at rollout and those at or above the cutoff are controls.
cohort <- function(eligible, rollout, n_states) {
  case_when(
    n_states != 1L ~ NA_integer_,
    rollout > 48L ~ 0L,
    is.na(eligible) ~ NA_integer_,
    eligible == 1L ~ rollout,
    TRUE ~ 0L
  )
}

# The join keys change with the data. Residence can change by panel year,
# the income group is fixed by household and stay_home varies by state
# and month. match() gives each household one numeric ID for all years.
df <- monthly_outcomes %>%
  left_join(location, by = c("household_code", "panel_year"), relationship = "many-to-one") %>%
  left_join(income, by = "household_code", relationship = "many-to-one") %>%
  left_join(policy, by = c("state", "month"), relationship = "many-to-one") %>%
  mutate(
    hh_id = match(household_code, sort(unique(household_code))),
    t = as.integer(month_id(month)),
    # May 2020 is month 29 in Michigan. Both groups have event_month = 0
    # that month. A treated household has g = 29 and a control has g = 0.
    event_month = t - rollout,
    g_low130 = cohort(low130, rollout, n_states),
    g_state_income = cohort(state_income, rollout, n_states)
  ) %>%
  select(hh_id, month, t, panel_year, state, start_month, rollout, event_month,
         low130, state_income, g_low130, g_state_income, stay_home,
         any_online, online_spend_share, online_trip_share,
         usda_score, healthy_score, unhealthy_score,
         everything(), -household_code) %>%
  arrange(hh_id, t)


# Require one row per observed household-month and a valid state policy match.
stopifnot(!anyDuplicated(df[c("hh_id", "t")]), !anyNA(df$stay_home),
          !anyNA(df$rollout), all(df$online_trips <= df$grocery_trips))
rm(monthly_outcomes, panel, income, location, policy, by_food)
invisible(gc())
