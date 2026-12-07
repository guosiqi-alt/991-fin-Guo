
# Keep the state and income lookups here so every release uses the same definitions.
# mi() puts a calendar month on one timeline. In a YYYYMM number, integer division by 100
# gives the year and the remainder gives the month. January 2018 is month 1, so April 2019 is month 16.
mi <- function(x) 12L * (x%/%100L - 2018L) + x%%100L


# Each list name is the first month of the SNAP Online Purchasing Pilot in the states listed beside it.
# States on the same line can have different dates. Only states inside the same quoted string share a start month.
# For example, New York starts in April 2019. finish_panel.R splits the strings into one row per state.
roll <- list(`201904` = "NY", `202001` = "WA", `202003` = "AL OR IA", `202004` = "NE FL CA KY AZ", 
    `202005` = "ID NC DC MO TX NM VT WV WI CO MD MN NJ MA MI VA", `202006` = "GA IL TN CT IN OH NV OK PA RI WY NH SD", 
    `202007` = "DE", `202008` = "SC UT ND KS MS", `202009` = "HI", `202010` = "AR", `202103` = "ME", 
# Louisiana, Montana and Alaska start after the last purchase month in December 2021.
# I keep their actual start dates so the analysis can recognize a rollout outside the sample.
    `202202` = "LA", `202203` = "MT", `202306` = "AK")


# fips contains official numeric state identifiers. The gaps are intentional. The 1 stands for Alabama,
# 2 for Alaska and 4 for Arizona. I keep the codes in the same order as the abbreviations below.
fips <- c(1, 2, 4, 5, 6, 8, 9, 10, 12, 13, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 
    29, 30, 31, 32, 33, 34, 35, 36, 37, 38, 39, 40, 41, 42, 44, 45, 46, 47, 48, 49, 50, 51, 53, 
    54, 55, 56, 11)

# state.abb is R's built-in list for the 50 states. I append DC to match the final FIPS code, 11.
# For example, looking up 26 in fips and taking the same position in states gives MI.
states <- c(state.abb, "DC")


# codes are Nielsen household income categories. Each code gets its dollar range from its position in inc.
codes <- c(3, 4, 6, 8, 10, 11, 13, 15, 16, 17, 18, 19, 21, 23, 26, 27)

# inc gives the lower dollar limit of each bracket and one extra endpoint for the last bracket.
# For example, code 4 covers $5,000 through $7,999 because the next bracket starts at $8,000.
# 1e+05 means $100,000. Inf leaves the top bracket open. A bracket that spans an eligibility cutoff
# is left unclassified later because the household's exact income is unknown.
inc <- c(0, 5000, 8000, 10000, 12000, 15000, 20000, 25000, 30000, 35000, 40000, 45000, 50000, 60000, 
    70000, 1e+05, Inf)
