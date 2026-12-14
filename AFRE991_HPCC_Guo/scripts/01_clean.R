# 1. Read 2018–2021 from the original NielsenIQ archives ---------------------
# The 2021 files have different names and product codes. Read each year
# separately and use the same column names before combining the years.
options(readr.num_threads = 2L)
data.table::setDTthreads(2L)
# Load the functions here. The purchase files are read in section 5.
source("scripts/clean/purchases.R")

# The master file supplies product and retailer codes for 2018–2020.
years <- 2018:2021
archives <- file.path(raw_dir, c("Master_Files2004-2020.tgz",
                                 paste0("Consumer_Panel_Data_", years, ".tgz")))
# file.exists() checks all five paths. The ! picks out any missing files.
missing_files <- archives[!file.exists(archives)]
if (length(missing_files)) {
  stop("Missing NielsenIQ archives in raw_dir\n", paste(basename(missing_files), collapse = "\n"))
}
# Record sizes and modification times for the check at the end.
original <- file.info(archives)[, c("size", "mtime")]


# Keep temporary files in work. tempfile() gives each run a different
# folder name so cleanup only affects the copies from this run.
scratch_dir <- file.path(base_dir, "work")
dir.create(scratch_dir, showWarnings = FALSE, mode = "0700")
work <- tempfile("snap_", tmpdir = scratch_dir)
dir.create(work, mode = "0700")
unpack <- function(path, folder, names_needed) {
  # Use the path inside the archive to select the files. exdir tells R
  # where to put the copies.
  members <- file.path(folder, names_needed)
  utils::untar(path, files = members, exdir = work)
  stopifnot(all(file.exists(file.path(work, members))))
}

master_dir <- "nielsen_extracts/HMS/Master_Files/Latest"
unpack(archives[1], master_dir, c("products.tsv", "retailers.tsv"))

for (y in years) {
  message("Unpacking ", y)
  folder <- file.path("nielsen_extracts", "HMS", y, "Annual_Files")
  # List the 2018 filenames first. Some copies start with 2018/ directly.
  if (y == 2018) {
    entries <- utils::untar(archives[2], list = TRUE)
    if ("2018/panelists_2018.tsv" %in% entries) folder <- "2018"
  }
  # The 2021 archive includes its own product, retailer and nutrition files.
  if (y < 2021) {
    needed <- paste0(c("panelists_", "trips_", "purchases_", "products_extra_"), y, ".tsv")
  } else {
    needed <- c("panelist.tsv", "trip.tsv", "purchase.tsv", "retailer.tsv",
                "productdesc.tsv", "producthierarchy.tsv", "productattributes.tsv")
  }
  archive <- file.path(raw_dir, paste0("Consumer_Panel_Data_", y, ".tgz"))
  unpack(archive, folder, needed)
}

# Use each filename as a key. For example, paths[["trip.tsv"]] returns
# the full path to that file, even though it sits several folders down.
paths <- list.files(work, pattern = "[.]tsv$", recursive = TRUE, full.names = TRUE)
names(paths) <- basename(paths)
stopifnot(length(paths) == 21, !anyDuplicated(names(paths)))


# 2. Stack the four panelist files --------------------------------------------
# Keep households with a positive Magnet factor for better coverage of fresh
# foods. The factor only determines which households enter this step.
read_panel <- function(y) {
  file <- if (y < 2021) paste0("panelists_", y, ".tsv") else "panelist.tsv"
  # Read as text first to keep leading zeros in household IDs.
  hh <- read_tsv(paths[[file]], col_types = cols(.default = "c"),
                 na = c("", "NA", "NULL"), quote = "") %>%
    rename_with(tolower)

  # Before 2021 the two IDs end in _cd. In rename(), the new name goes first.
  if (y < 2021) {
    hh <- hh %>% rename(household_code = household_cd, fips_state_code = fips_state_cd)
  }

  # matches() picks the birth and sex fields for the roster. Keep the ID
  # and birth fields as text and use across() to convert the other columns.
  hh %>%
    filter(as.numeric(projection_factor_magnet) > 0) %>%
    select(household_code, panel_year, fips_state_code, household_income,
           household_size, age_and_presence_of_children,
           matches("^(male_head|female_head|member_[1-7])_birth$"),
           matches("^member_[1-7]_relationship_sex$")) %>%
    mutate(across(-c(household_code, ends_with("_birth")), as.integer))
}

# For 202005, %/% 100 gives 2020 and %% 100 gives 5. Counting from January
# 2018, May 2020 is month 29. A gap of one month stays one across New Year.
month_id <- function(month) 12L * (month %/% 100L - 2018L) + month %% 100L

states <- read_csv("data/state_rules.csv", show_col_types = FALSE) %>%
  mutate(rollout = as.integer(month_id(start_month)))

# map_dfr() runs read_panel() once per year and stacks the rows. Match the
# state FIPS code to one row of policy data. Many households can share a
# state, but two matching policy rows would duplicate a household-year.
panel <- map_dfr(years, read_panel) %>%
  left_join(states, by = c("fips_state_code" = "fips"), relationship = "many-to-one")

stopifnot(!anyDuplicated(select(panel, household_code, panel_year)), !anyNA(panel$rollout))


# 3. Define the two income groups once for each household ---------------------
# Use the 2020 report of 2018 income with the 2018 household size. Keep this
# classification fixed over time. low130 uses 130% of the federal poverty
# guideline and state_income uses the state cutoff. Both proxy for SNAP
# eligibility. The panel does not confirm who received benefits.
income_codes <- read_csv("data/income_codes.csv", show_col_types = FALSE)

# household_income is a bracket code. Join on the code to get both dollar limits.
income18 <- panel %>%
  filter(panel_year == 2020) %>%
  select(household_code, income_code = household_income) %>%
  left_join(income_codes, by = "income_code", relationship = "many-to-one")

# Start with the one-person guideline and add an amount per extra member.
# Alaska and Hawaii have separate poverty guidelines.
size18 <- panel %>%
  filter(panel_year == 2018) %>%
  mutate(
    extra = household_size - 1,
    poverty18 = case_when(
      state == "AK" ~ 15180 + 5400 * extra,
      state == "HI" ~ 13960 + 4970 * extra,
      TRUE ~ 12140 + 4320 * extra
    ),
    # New Hampshire uses 185% with children and 130% without. The state
    # cutoff is missing for Maine and New York.
    state_pct = case_when(
      state == "NH" & age_and_presence_of_children %in% 1:7 ~ 185,
      state == "NH" & age_and_presence_of_children == 9 ~ 130,
      TRUE ~ state_pct
    ),
    # Convert both rules to annual dollars for a household of this size.
    limit130 = 1.30 * poverty18,
    state_limit = state_pct * poverty18 / 100
  ) %>%
  select(household_code, size18 = household_size, limit130, state_limit)

# Return 1 if even the top of the bracket is below the cutoff and 0 if the
# bottom is at or above it. A $15,000–$19,999 bracket at a $15,782 cutoff
# could go either way, so leave it as NA.
below_limit <- function(lower, upper, cutoff, n_states) {
  case_when(
    n_states != 1 ~ NA_integer_,
    upper < cutoff ~ 1L,
    lower >= cutoff ~ 0L,
    TRUE ~ NA_integer_
  )
}

# Collapse the panel to one row per household. Count states before adding
# the two baseline records, so moves across state lines are still visible.
income <- panel %>%
  group_by(household_code) %>%
  summarise(n_states = n_distinct(state), .groups = "drop") %>%
  left_join(size18, by = "household_code") %>%
  left_join(income18, by = "household_code") %>%
  mutate(low130 = below_limit(lower, upper, limit130, n_states),
         state_income = below_limit(lower, upper, state_limit, n_states))


# 4. Link trips to panelists and retailers -----------------------------------
# The trip date determines the calendar month. A release can include a few days
# from an adjacent year, so panel_year and the year of purchase can differ.
# fread() reads just the columns listed in each call. The text argument
# protects IDs and barcodes that might otherwise be read as numbers.
read_large <- function(file, columns, text = NULL) {
  data.table::fread(paths[[file]], select = columns, sep = "\t", quote = "",
                    na.strings = c("", "NA", "NULL"), nThread = 2,
                    colClasses = if (length(text)) list(character = text) else NULL,
                    showProgress = FALSE) %>%
    as_tibble()
}

# Match trips to that year's sample and retailer codes. A retailer marked
# Online Shopping still needs a perishable item for the trip to qualify.
read_trips <- function(y) {
  store_file <- if (y < 2021) "retailers.tsv" else "retailer.tsv"
  trip_file <- if (y < 2021) paste0("trips_", y, ".tsv") else "trip.tsv"

  stores <- read_large(store_file, c("retailer_code", "channel_type"))
  households <- panel %>% filter(panel_year == y) %>% select(household_code)

  # inner_join() drops trips outside that year's sample. left_join() adds
  # the store channel to each remaining trip. Check for unmatched stores below.
  trips <- read_large(trip_file, c("trip_code_uc", "household_code", "purchase_date",
                                   "retailer_code"), "household_code") %>%
    inner_join(households, by = "household_code", relationship = "many-to-one") %>%
    left_join(stores, by = "retailer_code", relationship = "many-to-one") %>%
    transmute(trip_code_uc, household_code,
              month = year(purchase_date) * 100L + month(purchase_date),
              online_store = channel_type == "Online Shopping") %>%
    filter(between(month, 201801, 202112))

  stopifnot(!anyDuplicated(trips$trip_code_uc), !anyNA(trips$online_store))
  trips
}


# 5. Keep quantities and net spending by trip and product ---------------------
# Split by household ID so all receipts for a household stay together.
# The 24 batches affect memory use only.
batches <- 1:24
batch_folder <- function(y) file.path(work, paste0("lines_", y))
save_trips <- function(y) {
  message(y, " - Linking trips and reading quantities")
  # The remainder after dividing the ID by 24 is always 0 to 23. Adding
  # one gives the same batch number for all trips by that household.
  trips <- read_trips(y) %>%
    mutate(batch = as.integer(household_code) %% length(batches) + 1L)
  folder <- batch_folder(y)
  for (b in batches) dir.create(file.path(folder, b), recursive = TRUE)
  # split_purchases() writes the lines to each batch and returns the keys
  # needed to look up products. Split the trips using the same batch IDs.
  scanned <- split_purchases(y, trips, folder)
  saveRDS(scanned, file.path(folder, "scanned.rds"), compress = FALSE)
  by_batch <- split(select(trips, -batch), trips$batch)
  saveRDS(by_batch, file.path(folder, "trips.rds"), compress = FALSE)
  message(y, " - Kept ", nrow(scanned), " distinct product keys")
}

# walk() repeats the file-writing step for each year. Read the batches
# back in monthly_panel.R after the product descriptions are ready.
walk(years, save_trips)


# 6. Attach product descriptions, food groups and nutrition labels ------------
# First define the food rules and the cross-year label match. Then build
# the nutrient lookup and product flags used for each annual file.
source("scripts/clean/food_groups.R")
source("scripts/clean/product_bridge.R")
source("scripts/clean/nutrition.R")
source("scripts/clean/products.R")


# 7. Combine purchases into one row per household and calendar month ---------
# Build df from all grocery purchases. Keep dollars, protein and calories
# as separate totals until Step 3 calculates the extension measures.
source("scripts/clean/monthly_panel.R")

# Check the archive sizes and dates, the parent folder and the snap_ prefix.
# Only the temporary copies from this run are removed.
stopifnot(identical(original, file.info(archives)[, c("size", "mtime")]),
          dirname(normalizePath(work)) == normalizePath(scratch_dir),
          startsWith(basename(work), "snap_"))
unlink(work, recursive = TRUE)
invisible(gc())

message("Cleaned panel: ", format(nrow(df), big.mark = ","), " household-months")
