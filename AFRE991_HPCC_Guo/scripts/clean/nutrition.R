# 1. Convert package sizes into servings --------------------------------------
# Drop exact copies first. Checking duplicated() from both ends removes
# all rows of a UPC with conflicting records. The purchase can still enter
# spending even if its nutrition information cannot be used.
one_upc <- function(x) {
  x %>% distinct() %>%
    filter(!is.na(upc), !duplicated(upc), !duplicated(upc, fromLast = TRUE))
}

# For a label such as 12 GRAM, str_extract() keeps 12 only if the unit
# matches. A blank or a different unit gives NA.
amount <- function(x, unit) {
  as.numeric(str_extract(x, paste0("^[0-9]+[.]?[0-9]*(?= ", unit, "$)")))
}

# A serving count can refer to one can or the whole pack. Use package size
# when possible. For 12 cans of 12 fl oz and a 355 mL serving, the number
# of servings is about (12 × 29.57 / 355) × 12 = 12.
package_servings <- function(size, metric, count, multi) {
  grams <- coalesce(amount(size, "OUNCE") * 28.349523,
                    amount(size, "POUND") * 453.59237, amount(size, "GRAM"))
  ml <- coalesce(amount(size, "FLUID OUNCE") * 29.57353,
                 amount(size, "LITER") * 1000, amount(size, "MILLILITER"))
  # Use the ratio in grams or the ratio in milliliters. coalesce() takes
  # the first available conversion.
  physical <- coalesce(grams / amount(metric, "GRAM"), ml / amount(metric, "MILLILITER")) * multi
  printed <- amount(count, "SERVING")
  # Fall back on the printed serving count for a single pack only. Keep
  # the same range of 0.25 to 250 servings for either calculation.
  case_when(
    between(physical, 0.25, 250) ~ physical,
    multi == 1 & between(printed, 0.25, 250) ~ printed,
    TRUE ~ NA_real_
  )
}

# 2. Link the 2021 nutrition labels to earlier purchases ---------------------
# For 2018–2020, require a unique older version, the same module and the
# same pack count. This assumes the recipe stayed the same across years.
make_nutrients <- function() {
  # Read the distinct product keys saved in Step 1. Keep one copy of each
  # purchased barcode across the four years.
  barcodes <- map_dfr(years, function(y) {
    readRDS(file.path(batch_folder(y), "scanned.rds")) %>% distinct(upc)
  }) %>% distinct()

  # Find the earlier version and pack count for each barcode. A code with
  # multiple versions cannot identify a single label for an earlier sale.
  message("Checking product versions")
  old <- read_large("products.tsv", c("upc", "upc_ver_uc", "product_module_code", "multi"),
                    "upc") %>%
    filter(upc %in% barcodes$upc) %>% one_upc() %>%
    transmute(upc, product_module_code, old_multi = suppressWarnings(as.numeric(multi)),
              old_version = upc_ver_uc)

  # Keep a 2021 record even if there is no older match. stable can be TRUE
  # only if the UPC and module match and the pack counts agree.
  message("Matching package descriptions")
  new <- read_large("productdesc.tsv", c("upc", "year", "product_module_code", "multi", "product_descr"),
                    c("upc", "product_module_code")) %>%
    filter(year == 2021, upc %in% barcodes$upc) %>%
    one_upc() %>%
    transmute(upc, product_module_code = suppressWarnings(as.integer(product_module_code)),
              multi = suppressWarnings(as.numeric(multi)), text21 = toupper(product_descr)) %>%
    filter(!is.na(product_module_code), !is.na(text21), between(multi, 1, 200), multi == floor(multi)) %>%
    left_join(old, by = c("upc", "product_module_code"), relationship = "one-to-one") %>%
    mutate(stable = !is.na(old_version) & coalesce(old_multi == multi, FALSE))
  rm(old)
  invisible(gc())

  # Request the label fields together so protein, calories and serving size
  # refer to the same package.
  fields <- c("upc", "year", "PROTEIN_GRAM", "CALORIES_PER_SERVING_SIZE",
              "SERVING_PER_CONTAINER", "TOTAL_SIZE", "SERVING_SIZE_METRIC",
              "SUGAR_GRAM", "FLAVOR", "FORMULATION", "MANUFACTURING_PROCESS")
  message("Reading 2021 nutrition information")
  info <- read_large("productattributes.tsv", fields, "upc") %>%
    filter(year == 2021, upc %in% new$upc) %>% one_upc() %>%
    transmute(upc, protein = amount(PROTEIN_GRAM, "GRAM"),
              calories = amount(CALORIES_PER_SERVING_SIZE, "CALORIE"),
              sugar = amount(SUGAR_GRAM, "GRAM"), FLAVOR, FORMULATION,
              MANUFACTURING_PROCESS, SERVING_PER_CONTAINER, TOTAL_SIZE, SERVING_SIZE_METRIC)
  # Missing labels, impossible ratios and zero-energy servings stay outside
  # both nutrient totals. A reported zero grams of protein is a real zero.
  message("Converting printed units")
  # Check that 4 kcal per gram of protein fits within reported calories,
  # allowing 2 kcal for rounding.
  # Convert the label to one package here. monthly_panel.R multiplies by
  # the number of packages on the receipt.
  nutrients <- new %>% left_join(info, by = "upc", relationship = "one-to-one") %>%
    mutate(servings = package_servings(TOTAL_SIZE, SERVING_SIZE_METRIC,
                                       SERVING_PER_CONTAINER, multi),
           valid = coalesce(calories > 0 & calories <= 2000 & protein >= 0 &
                             4 * protein <= calories + 2 & is.finite(servings) &
                             calories * servings <= 100000, FALSE),
           kcal = if_else(valid, calories * servings, NA_real_),
           grams = if_else(valid, protein * servings, NA_real_))

  nutrients %>% select(upc, product_module_code, old_version, stable, text21,
                       FLAVOR, FORMULATION, MANUFACTURING_PROCESS, sugar, kcal, grams)
}

# Check that every UPC occurs once and the same products supply both
# protein and calories.
nutrients <- make_nutrients()
stopifnot(!anyDuplicated(nutrients$upc),
          identical(is.finite(nutrients$grams), is.finite(nutrients$kcal)))
