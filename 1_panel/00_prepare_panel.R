# Build the 2018–2021 NielsenIQ household-month panel from the original releases.

library(tidyverse)
library(dtplyr)

Sys.umask("0077")
# Allow data.table to use up to six processing threads.
data.table::setDTthreads(6L)

# Start R in the project folder containing this script and the four supporting files.
# Save the full working-directory path so that file locations stay consistent across scripts.
home <- normalizePath(getwd())
Sys.setenv(SNAP_TIDY = home)  # finish_panel.R uses the same project folder.

# Set this path to the Consumer_Panel directory containing the master archive and year folders.
root <- "/MSU/AFRE991/Nielson/Consumer_Panel"
# Use all four annual releases, including 2018 as the baseline year.
years <- 2018:2021

# Create the output folders once. Existing folders can be reused on another run.
for (folder in c("data","work","checks","results")) dir.create(file.path(home,folder),recursive=TRUE,showWarnings=FALSE)
# Keep extracted files and intermediate tables in work. The finished panel goes in data.
work <- file.path(home,"work")
dat <- file.path(home,"data")
# Load the rules that identify groceries, perishable items, and TFP food groups.
source(file.path(home,"food_rules.R"))


# Release zero supplies the shared product and retailer dictionaries.
# All four annual archives use the year/Consumer_Panel_Data_YEAR.tgz layout.
# This helper takes a release number and returns the full paths to the files it extracts.
extract <- function(y) {
  if (y == 0) {
    # The shared archive has a different name and internal folder from the annual archives.
    archive <- file.path(root,"Master_Files2004-2020.tgz")
    prefix <- "nielsen_extracts/HMS/Master_Files/Latest"
    # The product file describes items. The retailer file identifies shopping channels.
    stems <- c("products","retailers")
  } else {
    # Insert the year into the archive name and its internal directory.
    archive <- file.path(root,y,sprintf("Consumer_Panel_Data_%d.tgz",y))
    prefix <- file.path("nielsen_extracts/HMS",y,"Annual_Files")
    # Through 2020, the three annual filenames end in the year. In 2021 the filenames change,
    # and the archive also supplies its own retailer and product descriptions.
    stems <- if(y<2021) paste0(c("panelists","purchases","trips"),"_",y) else
      c("panelist","purchase","trip","retailer","productdesc")
  }

  # Build the list of TSV paths inside the archive before unpacking it.
  members <- file.path(prefix,paste0(stems,".tsv"))
  # Check that the archive exists, extract just those members into work, and stop if tar fails.
  stopifnot(file.exists(archive),system2("tar",c("-xzf",shQuote(archive),"-C",shQuote(work),shQuote(members)))==0)
  # Return the extracted paths for the input list below.
  file.path(work,members)
}

# A single-release worker reads the manifest made by this same build.
# An empty setting runs the whole project. A year here processes that one release.
worker <- Sys.getenv("SNAP_BUILD_RELEASE", "")
if (nzchar(worker)) {
  # For a single-year run, check the requested year and reuse the paths already recorded.
  stopifnot(as.integer(worker) %in% years)
  files <- read_csv(file.path(home,"checks","inputs.csv"),show_col_types=FALSE)$path
} else {
  # For the full run, extract the shared files first and then each year. Flatten the paths into one vector.
  files <- unlist(map(c(0L,years),extract),use.names=FALSE)
}

# Each input must exist and have a unique filename so I can look it up by name.
stopifnot(all(file.exists(files)),!anyDuplicated(basename(files)))
# Use short filenames as names and keep their full paths as the values.
names(files) <- basename(files)
# Save the filenames, paths, and file sizes from the full run for later checks.
if (!nzchar(worker)) write_csv(tibble(file=names(files),path=unname(files),bytes=file.size(files)),file.path(home,"checks","inputs.csv"))


# fread supplies a fast TSV reader. All transformations use tidyverse verbs.
# dtplyr executes the largest grouped operations without making extra copies.
# The reader takes a filename, an optional list of columns, and any ID columns to keep as text.
read_niq <- function(name, fields=NULL, ids=NULL) {
  # Look up the file path and read tab-separated fields. select limits the columns loaded into memory.
  as_tibble(data.table::fread(files[[name]],sep="\t",quote="",select=fields,
     # Keeping an ID such as a UPC as text preserves its leading zeros.
     colClasses=if(length(ids)) list(character=ids) else NULL,
     # Treat blank fields, NA, and NULL as missing. Return a tibble for the later joins.
     na.strings=c("","NA","NULL"),nThread=6L,showProgress=FALSE))
}

# A module is a narrow product category. These fields record its code and its place in the food hierarchy.
keys <- c("product_module_code","department_descr","product_group_descr","product_module_descr")
# Read the barcode, its version, its product description, and the module information together.
master <- read_niq("products.tsv",c("upc","upc_ver_uc",keys,"upc_descr"),"upc")
# A barcode and version together must identify one master record. Duplicate keys could multiply purchases in a join.
stopifnot(!anyDuplicated(select(master,upc,upc_ver_uc)))

# Tied module descriptions retain the first one in the source file.
# Count each combination of module code and descriptions. Keep its first source row for breaking ties.
dictionary <- master %>% mutate(row_id=row_number()) %>% lazy_dt() %>% group_by(across(all_of(keys))) %>%
  summarise(freq=n(), first_row=min(row_id),.groups="drop")
# Sort by frequency, then source order, and keep the most common set of descriptions for each module.
dictionary <- dictionary %>% as_tibble() %>% arrange(desc(freq),first_row) %>% distinct(product_module_code,.keep_all=TRUE) %>% select(all_of(keys))
# Keep a smaller barcode lookup and use the same product-description name as the 2021 release.
master <- master %>% select(upc,upc_ver_uc,product_module_code,product_descr=upc_descr)


# Process one release at a time so the purchase lines for all four years are never needed in memory together.
annual <- function(y) {
  # Print the release and start time so I can follow progress on the cluster.
  message("Processing release ",y," at ",Sys.time())
  
  # The 2018–2020 and 2021 releases use different file and column names.
  old <- y<2021
  # nm takes an old and a new filename stem and returns the one for the current release.
  nm <- function(a,b) if(old) paste0(a,"_",y,".tsv") else paste0(b,".tsv")

  # Read the household roster, keep the ID as text, and make column names lowercase.
  h <- read_niq(nm("panelists","panelist"),ids=if(old)"Household_Cd" else "household_code") %>% rename_with(tolower)
  # Give the household and state identifiers the same names across releases.
  if(old) h <- rename(h, household_code=household_cd,fips_state_code=fips_state_cd)
  # Check that each household appears once in this release and that its panel year is correct.
  stopifnot(all(h$panel_year==y),!anyDuplicated(h$household_code))
  # Keep households with a positive Magnet projection factor. This selects the sample without weighting purchases.
  h <- filter(h,projection_factor_magnet>0)
  # Save this roster for the later income, state, and household composition calculations.
  write_rds(h,file.path(work,paste0("hh_",y,".rds")))

  # Use the shared retailer lookup through 2020 and the release-specific lookup in 2021.
  retailer <- read_niq(if(old)"retailers.tsv" else "retailer.tsv",c("retailer_code","channel_type"))
  # One channel record per retailer keeps the trip count unchanged when I attach the channel.
  stopifnot(!anyDuplicated(retailer$retailer_code))

  # Read one record per shopping trip, including the household, purchase date, and retailer.
  trips <- read_niq(nm("trips","trip"),c("trip_code_uc","household_code","purchase_date","retailer_code"),c("trip_code_uc","household_code")) %>%
    # A semi_join keeps only trips from households in the selected roster, without adding roster columns.
    semi_join(select(h,household_code),by="household_code") %>%
    # Turn the purchase date into a calendar-month code, for example 2019-08-14 becomes 201908.
    mutate(month=as.integer(str_remove(str_sub(as.character(purchase_date),1,7),"-"))) %>%
    # Keep dates from January 2018 through December 2021. Attach the channel to each trip by retailer.
    filter(between(month,201801L,202112L)) %>% left_join(retailer,by="retailer_code") %>%
    # Flag trips recorded in the Online Shopping channel. The grocery and perishable checks come later.
    transmute(trip_code_uc,household_code,month,online=channel_type=="Online Shopping")
  # Check that trip IDs remain unique and every trip has a known online flag.
  stopifnot(!anyDuplicated(trips$trip_code_uc),!anyNA(trips$online))

  # The older purchase files contain a barcode version. The 2021 file supplies the product module instead.
  k <- if(old)"upc_ver_uc" else "product_module_code_hms"
  # Read the purchase identifiers, line price, and coupon. lazy_dt defers the large table operations.
  p <- read_niq(nm("purchases","purchase"),c("trip_code_uc","upc",k,"total_price_paid","coupon_value"),c("upc","trip_code_uc")) %>% lazy_dt() %>%
    # Keep lines from the selected trips. compute() runs the queued steps and keeps the filtered table for reuse.
    semi_join(lazy_dt(select(trips,trip_code_uc)),by="trip_code_uc") %>% compute()
  # In 2021, create a numeric module code with the same column name as in the lookup.
  if(!old) p <- p %>% mutate(product_module_code=as.integer(product_module_code_hms))
  # Choose the two item keys for this year, either UPC and version or UPC and module.
  ky <- c("upc",if(old) k else "product_module_code")

  # Classify each distinct item once. Its label will be joined back to every matching purchase line.
  items <- p %>% select(all_of(ky)) %>% distinct() %>% as_tibble()
  if(old) {
    # For 2018–2020, attach the master description and module using both UPC and version.
    items <- left_join(items,master,by=ky)
  } else {
    # For 2021, read the product descriptions separately and preserve leading zeros in the UPC.
    md <- read_niq("productdesc.tsv",c("upc","product_module_code","product_descr","year"),"upc") %>%
      # Keep the requested release year and use the same module-code type on both sides of the join.
      filter(year==y) %>% mutate(product_module_code=as.integer(product_module_code)) %>%
      # Keep the first description row for each UPC and module so the join does not duplicate items.
      distinct(upc,product_module_code,.keep_all=TRUE)

    # Prepare a backup description for UPCs whose module does not give a usable match.
    fallback <- md %>% filter(!is.na(product_descr)) %>% group_by(upc) %>%
      # Keep a backup only if all available nonmissing descriptions for that UPC agree.
      summarise(nd=n_distinct(product_descr),txt=first(product_descr),.groups="drop") %>% filter(nd==1)
    # Try the UPC and module first. coalesce uses the UPC-only backup when the first description is missing.
    items <- items %>% left_join(filter(md,!is.na(product_module_code)),by=ky) %>%
      left_join(fallback,by="upc") %>% mutate(product_descr=coalesce(product_descr,txt))
  }

  # Attach the module descriptions and apply food_rules.R. Keep the item keys and the three classification fields.
  items <- items %>% left_join(dictionary,by="product_module_code") %>% classify_items() %>%
    select(all_of(ky),food,category,perishable)

  # A purchase row represents a line total. Repeated UPCs stay in the basket.
  # Return the item labels to each purchase line and keep the lines classified as food.
  q <- p %>% inner_join(lazy_dt(items),by=ky) %>% filter(food==1L) %>%
    # Net spending is the line price less the coupon. A missing coupon contributes zero to this calculation.
    mutate(net=as.double(total_price_paid)-coalesce(as.double(coupon_value),0)) %>%
    # Sum net dollars by trip and food category. Flag any negative or nonfinite line amount.
    group_by(trip_code_uc,category) %>% summarise(usd=sum(net),bad=any(!is.finite(net)|net<0),
      # Record whether the group contains a perishable item. Keep these grouped results for both monthly tables.
      perish=any(perishable==1L),.groups="drop") %>% compute()
  # Release the large purchase and item tables once the smaller trip-category table is ready.
  rm(p,items);gc()

  # Collapse the food categories to one record per grocery trip, including food with no assigned TFP group.
  totals <- q %>% group_by(trip_code_uc) %>%
    # Sum grocery dollars and carry the price and perishability flags across categories. Mark each food trip with one.
    summarise(usd=sum(usd),bad=any(bad),perish=any(perish),foodtrip=1L,.groups="drop")

  # Start from all selected trips so a trip without a grocery purchase is retained.
  m <- lazy_dt(trips) %>% left_join(totals,by="trip_code_uc") %>%
    # A trip without a matching food record contributes zero grocery dollars and zero grocery trips.
    mutate(usd=if_else(is.na(foodtrip),0,usd),foodtrip=coalesce(foodtrip,0L),
      # Count an online grocery trip only when the channel is online and at least one food item is perishable.
      qual=online & coalesce(perish,FALSE),bad=coalesce(bad,FALSE)) %>%
    # Within each household and month, count grocery trips and qualifying online grocery trips.
    group_by(household_code,month) %>% summarise(grocery_trips=sum(foodtrip),online_trips=sum(qual),
      # Sum all grocery dollars on qualifying online trips, including shelf-stable items bought on those trips.
      # Keep a monthly flag if any food line had a bad price.
      grocery_usd=sum(usd),online_usd=sum(usd[qual]),bad_price=any(bad),.groups="drop") %>%
    # Keep the release year as well as the calendar month because annual files can overlap at year boundaries.
    as_tibble() %>% mutate(panel_year=y)

  # For TFP spending, keep only items that received a food category. Other food still counts in grocery dollars.
  cats <- q %>% filter(!is.na(category)) %>%
    # Use the trip ID to attach the household and purchase month to each trip-category total.
    inner_join(lazy_dt(select(trips,trip_code_uc,household_code,month)),by="trip_code_uc") %>%
    # Sum spending within each household, month, and TFP category.
    group_by(household_code,month,category) %>% summarise(usd=sum(usd),.groups="drop") %>% as_tibble()

  # Save both pieces together. m contains trip and spending totals, and cats contains food-group dollars.
  write_rds(list(m=m,cats=cats),file.path(work,paste0("release_",y,".rds")))
  # Print a completion time for this release after its intermediate file has been written.
  message("Finished ",y," at ",Sys.time())
}


# A single-release run ends after saving that release. The full run continues to build the final panel.
if (nzchar(worker)) {
  annual(as.integer(worker))
} else {
  # Repeat the same preparation for 2018 through 2021 in order.
  walk(years,annual)
  # Combine the releases, construct the household outcomes, and write the cleaned files.
  source(file.path(home,"finish_panel.R"))
}
