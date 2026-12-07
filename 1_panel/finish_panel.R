# Script 1, continued. Process calendar years after combining overlapping annual releases.

# I use tidyverse for the joins and reshaping. dtplyr speeds up the large grouped sums.
library(tidyverse)
library(dtplyr)

# The main preparation script sets SNAP_TIDY so both scripts use the same project folder.
home <- Sys.getenv("SNAP_TIDY", getwd())
# work holds the annual inputs made earlier. data holds the smaller files for analysis.
work <- file.path(home, "work")
dat <- file.path(home, "data")
# These four releases cover the study period. The next file supplies the state and income lookups.
years <- 2018:2021
source(file.path(home, "policy_constants.R"))


# 1. Link the annual roster to state rollout and income thresholds.
# Each name in roll is a launch date and each entry lists the states that started that month.
# Split the state abbreviations into separate rows. mi counts months from January 2018 as month 1.
rollout <- imap_dfr(roll, ~ tibble(state = str_split_1(.x, " "), start = mi(as.integer(.y))))
# There must be exactly one start date for each of the 50 states and DC.
stopifnot(nrow(rollout) == 51L, !anyDuplicated(rollout$state))

income_flag <- function(lo, hi, cutoff) {
  # Nielsen reports income in brackets. Code 1 if the whole bracket is at or below the cutoff,
  # 0 if it is entirely above, and NA if it crosses the cutoff or cannot be classified.
  case_when(hi <= cutoff ~ 1L, lo > cutoff ~ 0L, .default = NA_integer_)
}

roster <- function(y) {
  # Read the household roster saved for this release. Each retained household has one row per release.
  read_rds(file.path(work, paste0("hh_", y, ".rds"))) %>%
    # Keep the fields for state, income and family size, plus the member fields needed for the food plan.
    select(household_code, panel_year, fips_state_code, household_income, household_size,
           age_and_presence_of_children, matches("^(male_head|female_head|member_[1-7])_birth$"),
           matches("^member_[1-7]_relationship_sex$")) %>%
    # Keep birth fields as text to extract the year later. Leave the household identifier unchanged
    # and give the other selected fields a common integer type across releases.
    mutate(across(ends_with("_birth"), as.character),
           across(-c(household_code, ends_with("_birth")), as.integer))
}

# Apply the same roster function to each release and stack the resulting rows.
h <- map_dfr(years, roster) %>%
  # Find the state code in fips and take the abbreviation at that same position in states.
  mutate(state = states[match(fips_state_code, fips)],
         # The reported income code gives the lower bound. One dollar below the next bound gives the upper end.
         lo = inc[match(household_income, codes)], hi = inc[match(household_income, codes) + 1L] - 1,
         # Use i to pick the year's dollar amounts. extra counts members beyond the first person.
         i = panel_year - 2017L, extra = household_size - 1L,
         # Start with the one-person poverty guideline and add the listed amount for each additional member.
         # Alaska and Hawaii have separate schedules. The last line covers the other states and DC.
         poverty = case_when(
           state == "AK" ~ c(15180,15600,15950,16090)[i] + extra*c(5400,5530,5600,5680)[i],
           state == "HI" ~ c(13960,14380,14680,14820)[i] + extra*c(4970,5080,5150,5220)[i],
           .default = c(12140,12490,12760,12880)[i] + extra*c(4320,4420,4480,4540)[i]),
         # pct records the state gross-income cutoff as a percentage of the poverty guideline.
         pct = case_when(
           # Leave Maine and New York unclassified for this measure. The code also excludes New Hampshire
           # when the household's child-status code is outside the values listed here.
           state %in% c("ME","NY") ~ NA_real_,
           state == "NH" & !age_and_presence_of_children %in% c(1:7, 9) ~ NA_real_,
           # In New Hampshire code 9 gets 130 percent. Codes 1 through 7 reach the 185 percent group below.
           state == "NH" & age_and_presence_of_children == 9 ~ 130,
           # States listed together use the same percentage. Any state still unmatched gets 130 percent.
           state %in% str_split_1("CA DE DC FL HI MD MA MI MT NV NC ND WA WI", " ") ~ 200,
           state %in% str_split_1("AZ CT NJ OR RI VT NH", " ") ~ 185,
           state %in% c("IL","MN","NM","TX") ~ 165, state %in% c("IA","PA") ~ 160,
           .default = 130),
         # Compare the same income bracket to two cutoffs. Neither flag records actual SNAP enrollment.
         low130 = income_flag(lo, hi, 1.30 * poverty),
         state_income = income_flag(lo, hi, pct * poverty / 100)) %>%
  # Attach the state's rollout month to each annual roster row, retaining the roster rows.
  left_join(rollout, by = "state")
# Stop if a household has two records in one release or if any state lacks a rollout month.
stopifnot(!anyDuplicated(select(h, household_code, panel_year)), !anyNA(h$start))

# Count distinct states over the releases in which each household appears. Keep those seen in one state.
stable <- h %>% group_by(household_code) %>% summarise(stable=n_distinct(state)==1L,.groups="drop") %>% filter(stable)
# Keep 2018 characteristics only for those households. semi_join tests membership without adding columns.
baseline <- h %>% filter(panel_year == 2018) %>% semi_join(stable, by="household_code") %>%
  # Rename the baseline fields so they remain distinct from the current year's characteristics.
  select(household_code, state_2018=state, rollout_2018=start, low130_2018=low130,
         state_income_2018=state_income)


# 2. Build a spending target for each household from its roster.
# Target rows are child age bands, then female and male age bands from age 12.
# Read the Thrifty Food Plan (TFP) table as a numeric matrix for row and column calculations.
bench <- read_csv(file.path(home,"tfp_targets.csv"), show_col_types=FALSE) %>% as.matrix()
# Use the target column names to fix the order of the food groups in every spending calculation.
groups <- colnames(bench)
# Mark the groups included in the healthy subscore. The complementary groups form the other subscore.
healthy <- groups %in% str_split_1("coffee_tea dark_green eggs fish fruit legumes lower_fat_dairy nuts_seeds other_veg potato poultry red_orange whole_grain"," ")
# The lookup must contain 15 age and sex rows and 24 food-group columns.
stopifnot(identical(dim(bench),c(15L,24L)))

targets <- function(dem,y) {
  # Start each household with zero target amounts in every group and zero members assigned to a target.
  b <- matrix(0,nrow(dem),length(groups))
  counts <- integer(nrow(dem))

  # Go through the male head, the female head and up to seven other recorded household members.
  for (i in 1:9) {
    # Select the birth field for this roster position. Subtract birth year from calendar year to approximate age.
    field <- c("male_head_birth","female_head_birth",paste0("member_",1:7,"_birth"))[i]
    age <- y - as.integer(str_sub(dem[[field]],1,4))
    # For the two head positions, the field name supplies sex. Use the relationship code for other members.
    sex <- if(i<=2) rep(i,nrow(dem)) else {
      code <- dem[[paste0("member_",i-2,"_relationship_sex")]]
      # The listed odd codes map to male and the listed even codes to female. All other codes stay missing.
      case_when(code %in% c(1,3,5) ~ 1L, code %in% c(2,4,6) ~ 2L, .default=NA_integer_)
    }

    # cut uses intervals closed on the right. For example, ages 2 and 3 share a row. Age 0 is outside these breaks.
    band <- as.integer(cut(age,breaks=c(0,1,3,5,8,11,13,19,50,70,115),labels=FALSE))
    # The first five rows apply to both sexes. For males age 12 and older, move five rows down in the target table.
    band <- if_else(!is.na(sex) & sex==1L & band>5L, band+5L, band)
    # Add this member's 24 target amounts only when both age band and sex are available. Count each member used.
    ok <- !is.na(band) & !is.na(sex)
    b[ok,] <- b[ok,,drop=FALSE]+bench[band[ok],,drop=FALSE]
    counts <- counts + ok
  }

  # Divide by the household total to turn its combined target amounts into 24 target expenditure shares.
  b <- b / rowSums(b)
  # An incomplete roster could give an inaccurate target. Set the whole row to missing unless all members count.
  b[is.na(dem$household_size) | counts!=dem$household_size,] <- NA_real_
  # Return one row of target shares for each row of dem, in the same order.
  b
}


# 3. Score each calendar month. Overlap between releases contributes to the same month.
# Each annual file contains monthly trip totals in m and spending by food group in cats.
releases <- map(years, ~ read_rds(file.path(work,paste0("release_",.x,".rds"))))
# Use household and calendar month for purchases. Use household and release year for annual demographics.
key <- c("household_code","month")
dk <- c("household_code","panel_year")

# Stack the m tables and collapse rows that refer to the same household and calendar month.
monthly <- map_dfr(releases,"m") %>% group_by(across(all_of(key))) %>%
  # Add the trip counts and dollar amounts. Where releases overlap, use the later release to look up the roster.
  summarise(panel_year=max(panel_year), across(c(grocery_trips,online_trips,grocery_usd,online_usd),sum),
            # Carry forward a price problem if any contributing release flagged one.
            bad_price=any(bad_price),.groups="drop") %>%
  # any_online is 1 if the household had at least one qualifying online grocery trip that month.
  mutate(any_online=as.numeric(online_trips>0),
         # Online dollars are a share of all grocery dollars. Leave the share missing if spending is zero or prices are flagged.
         online_spend_share=if_else(grocery_usd>0 & !bad_price,online_usd/grocery_usd,NA_real_),
         # Divide qualifying online trips by grocery trips for the trip share. A month with no grocery trips has no trip share.
         online_trip_share=if_else(grocery_trips>0,online_trips/grocery_trips,NA_real_))
# The panel as a whole should span 48 months. An online grocery trip must also count as a grocery trip.
stopifnot(n_distinct(monthly$month)==48L,all(monthly$online_trips<=monthly$grocery_trips))

score_year <- function(y) {
  # Print the year being processed so the progress of this step is visible.
  message("Scoring calendar year ",y)
  # Integer division extracts the year from YYYYMM. Sort the monthly rows before aligning targets and purchases.
  d <- monthly %>% filter(month %/% 100L == y) %>% arrange(household_code,month)
  # Get one roster row per household and release year used this calendar year. Number those rows.
  dem <- d %>% distinct(across(all_of(dk))) %>% left_join(h,by=dk) %>% mutate(rown=row_number())
  # Look up the roster row for each household-month. Several months from one household can use the same roster row.
  idx <- d %>% select(all_of(dk)) %>% left_join(select(dem,all_of(dk),rown),by=dk) %>% pull(rown)
  # Calculate each roster's target once. Index the result so row i is the target for purchase row i in d.
  target <- targets(dem,y)[idx,,drop=FALSE]

  # Read the category totals for this calendar year from every release, since the release boundaries can overlap.
  wide <- map_dfr(releases, ~ filter(.x$cats,month %/% 100L==y)) %>%
    # Sum dollars by household, calendar month and food category. Groups missing from the lookup do not enter the targets.
    lazy_dt() %>% group_by(household_code,month,category) %>% summarise(usd=sum(usd),.groups="drop") %>%
    # Give category the same 24 levels as the benchmark before reshaping the data.
    as_tibble() %>% mutate(category=factor(category,levels=groups)) %>%
    # Make one column per food group. Include groups absent for the entire year and fill absent purchases with zero.
    pivot_wider(id_cols=all_of(key), names_from=category, values_from=usd, names_expand=TRUE, values_fill=0)

  # Keep all household-months and put their spending columns in the same order as the target matrix.
  obs <- d %>% select(all_of(key)) %>% left_join(wide,by=key) %>% select(all_of(groups)) %>% as.matrix()
  # Replace missing or nonfinite category amounts with zero, then add the 24 columns to get mapped spending.
  obs[!is.finite(obs)] <- 0
  total <- rowSums(obs)
  # Coverage is the fraction of all grocery dollars accounted for by the 24 categories. It needs positive grocery spending.
  coverage <- if_else(d$grocery_usd>0,total/d$grocery_usd,NA_real_)

  # Divide each category by mapped spending, subtract its target share, and square the gap.
  delta <- (obs/total-target)^2
  # Use a score only when prices passed the earlier check and at least 90 percent of spending was mapped.
  # The small allowance around 0.90 avoids rejecting a value because of numerical rounding.
  ok <- is.finite(coverage) & coverage >= .90-1e-10 & !d$bad_price
  score <- function(cols) {
    # Sum the squared gaps over the selected columns. Each group still uses its share of the full mapped basket.
    v <- rowSums(delta[,cols,drop=FALSE])
    # Take the reciprocal so closer alignment gives a higher score. A zero or nonfinite gap sum leaves the score missing.
    if_else(ok & is.finite(v) & v>0,1/v,NA_real_)
  }

  # Retain dollar amounts for the separate guidelines analysis.
  # Prefix the observed spending columns with usd_ to distinguish dollar amounts from shares and scores.
  amounts <- as_tibble(obs) %>% rename_with(~ paste0("usd_",.x))
  # Keep the monthly trip results and mapped spending together. Compute scores for all groups and the two subsets.
  bind_cols(d,amounts) %>% mutate(mapped_usd=total,mapped_share=coverage,
        usda_score=score(rep(TRUE,length(groups))),healthy_score=score(healthy),unhealthy_score=score(!healthy))
}


# Stack the four scored years. A household-month stays in the panel even when its food-plan score is missing.
d <- map_dfr(years, score_year) %>%
  # The first join adds this release's rollout and income flag. The second adds fixed 2018 fields where available.
  # Households absent in 2018 or observed in more than one state keep missing baseline fields.
  left_join(select(h,all_of(dk),start,low130),by=dk) %>% left_join(baseline,by="household_code") %>%
  # Replace the original household code with its position in the sorted list of distinct codes for the analysis file.
  mutate(hh_id=match(household_code,sort(unique(household_code))),
         # Subtract the state's rollout month from the purchase month index. Zero marks launch and negative values come before it.
         # Keep the annual federal income flag separately from its 2018 counterpart and order the panel by household and month.
         event_month=mi(month)-start,low130_annual=low130) %>% arrange(hh_id,month)
# Save the link between the original and study identifiers in work, separate from the class analysis file.
d %>% distinct(household_code,hh_id) %>% write_rds(file.path(work,"study_ids.rds"))

# List the 14 columns passed to the empirical analysis, in their output order.
schema <- c("hh_id","month","event_month","low130_annual","state_2018","rollout_2018",
            "low130_2018","state_income_2018","any_online","online_spend_share","online_trip_share",
            "usda_score","healthy_score","unhealthy_score")
panel <- select(d,all_of(schema))
# Require one row per study ID and month, the expected column count, and a rollout-relative month for every row.
stopifnot(!anyDuplicated(select(panel,hh_id,month)), ncol(panel)==14L, !anyNA(panel$event_month))

save_panel <- function(x,name){
  # Write a compressed R object to a temporary file in data, then rename it after writing finishes.
  dest <- file.path(dat,name)
  tmp <- tempfile(tmpdir=dat)
  write_rds(x,tmp,compress="gz")
  # Stop if the temporary file cannot be moved into its final location.
  stopifnot(file.rename(tmp,dest))
}

# This is the household-month input for Tables 1 and 2 and Figure 1.
save_panel(panel,"analysis_panel_2018_2021.rds")
# This intermediate retains broad food-group dollars and anonymous identifiers only.
# Keep total grocery dollars, mapped dollars, coverage, the price flag and each group's dollars for the extension.
budget <- d %>% select(hh_id,month,grocery_usd,mapped_usd,mapped_share,bad_price,starts_with("usd_"))
save_panel(budget,"food_group_dollars_2018_2021.rds")

# For each calendar year, count household-month rows, distinct households and rows with a usable overall TFP score.
d %>% group_by(year=month%/%100L) %>%
  summarise(months=n(),households=n_distinct(hh_id),scored=sum(is.finite(usda_score)),
            # Report the average mapped share over rows with an observed share. Write the summary to the checks folder.
            mean_mapped_share=mean(mapped_share,na.rm=TRUE),.groups="drop") %>%
  write_csv(file.path(home,"checks","coverage.csv"))
# Record the R session and package versions with the checks, then print the completion message.
writeLines(capture.output(sessionInfo()),file.path(home,"checks","preparation_session.txt"))
message("Saved the replication panel and food-group dollars.")
