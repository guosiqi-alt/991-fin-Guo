# Reading the purchase files -------------------------------------------------
# Read one million purchase lines at a time. A block follows the file order.
# A batch keeps the same households together, even across blocks.
split_purchases <- function(y, trips, folder) {
  file <- if (y < 2021) paste0("purchases_", y, ".tsv") else "purchase.tsv"
  # Match each UPC with its version through 2020 and its module in 2021.
  key <- if (y < 2021) "upc_ver_uc" else "product_module_code_hms"

  # cols_only() skips the unused fields. Read the UPC as text to keep zeros
  # at the start, then add the second key for the year being read.
  fields <- cols_only(trip_code_uc = col_integer(), upc = col_character(),
                      quantity = col_double(),
                      total_price_paid = col_double(), coupon_value = col_double())
  fields$cols[[key]] <- col_integer()

  # Use the trip code to look up the household batch. If the smallest trip
  # code is 500, codes 500 and 502 point to positions 1 and 3. Position 2
  # stays NA if trip 501 is outside the sample.
  first <- min(trips$trip_code_uc)
  index <- trips$trip_code_uc - first + 1L
  batch <- rep(NA_integer_, max(index))
  batch[index] <- trips$batch

  # read_tsv_chunked() passes the next block as x and its starting row as
  # position. Each call keeps only the lines linked to a trip in the panel.
  read_part <- function(x, position) {
    stopifnot(nrow(problems(x)) == 0, !anyNA(x$trip_code_uc))
    id <- x$trip_code_uc - first + 1L
    id[id < 1L] <- NA_integer_

    # The price already covers all units on the line. Subtract the coupon
    # once and use zero for a missing coupon. .data[[key]] reads the product
    # code from x and .env$batch[id] looks up the trip in the vector above.
    x <- x %>%
      transmute(trip_code_uc, upc, quantity, code = .data[[key]],
                dollars = total_price_paid - coalesce(coupon_value, 0),
                batch = .env$batch[id]) %>%
      filter(!is.na(batch))

    # split() sends each batch to its own folder. Use position in the filename
    # so the next block adds a file instead of replacing the previous one.
    parts <- split(select(x, -batch), x$batch)
    for (b in names(parts)) {
      write_rds(parts[[b]], file.path(folder, b, paste0(position, ".rds")))
    }
    distinct(x, upc, code)
  }

  # The callback returns just the UPC and second key. distinct() removes
  # products that turn up again in a later block.
  read_tsv_chunked(paths[[file]], callback = DataFrameCallback$new(read_part),
                   chunk_size = 1000000, col_types = fields, quote = "",
                   na = c("", "NA", "NULL"), progress = FALSE) %>%
    distinct(upc, code)
}


# Product descriptions -------------------------------------------------------
# One module code may have several descriptions. Sort by frequency and
# then first appearance. distinct() keeps the first row for each code.
module_names <- function() {
  labels <- c("product_module_code", "department_descr", "product_group_descr",
              "product_module_descr")
  read_large("products.tsv", labels) %>%
    mutate(row_id = row_number()) %>%
    group_by(across(all_of(labels))) %>%
    summarise(freq = n(), first_row = min(row_id), .groups = "drop") %>%
    arrange(desc(freq), first_row) %>%
    distinct(product_module_code, .keep_all = TRUE) %>%
    select(all_of(labels))
}

# Read only the product descriptions for barcodes in the purchases.
# semi_join() checks whether a UPC occurs in barcodes without adding
# columns or repeating a row for every sale.
scanned_products <- function(file, items, fields) {
  barcodes <- distinct(items, upc)
  keep_codes <- function(x, position) {
    stopifnot(nrow(problems(x)) == 0)
    semi_join(x, barcodes, by = "upc")
  }
  read_tsv_chunked(paths[[file]], callback = DataFrameCallback$new(keep_codes),
                   chunk_size = 500000, col_types = fields, quote = "",
                   na = c("", "NA", "NULL"), progress = FALSE)
}

# Keep one clear 2021 label per UPC. After removing exact duplicates,
# check repeated barcodes from both ends so every conflicting row drops.
annual_labels <- function(items) {
  fields <- cols_only(upc = "c", year = "i", department = "c", super_category = "c",
                      category = "c", sub_category = "c", segment = "c")
  hierarchy <- scanned_products("producthierarchy.tsv", items, fields) %>%
    filter(year == 2021) %>%
    transmute(upc, annual_department = str_to_upper(department),
              annual_group = str_to_upper(super_category),
              annual_module = str_squish(str_c(coalesce(category, ""),
                                               coalesce(sub_category, ""),
                                               coalesce(segment, ""), sep = " "))) %>%
    distinct() %>%
    filter(!duplicated(upc), !duplicated(upc, fromLast = TRUE))

  # Translate 2021 department names into the earlier categories. Keep a usable
  # original classification whenever one exists.
  items %>% left_join(hierarchy, by = "upc") %>%
    mutate(
      legacy_unknown = is.na(department_descr) | department_descr %in% c("MAGNET DATA", "UNCLASSIFIED"),

      annual_food = case_when(
        annual_department %in% c("FROZEN", "FROZEN FOOD", "FROZEN FOODS") ~ "FROZEN FOODS",
        annual_department %in% c("DAIRY", "REFRIGERATED DAIRY") ~ "DAIRY",
        annual_department %in% c("PRODUCE", "FRESH PRODUCE") ~ "FRESH PRODUCE",
        annual_department %in% c("DELI", "DELICATESSEN") ~ "DELI",
        annual_department %in% c("MEAT", "PACKAGED MEAT", "FRESH MEAT") ~ "PACKAGED MEAT",
        annual_department == "SEAFOOD" ~ "PACKAGED MEAT",
        annual_department == "BAKERY" ~ "DRY GROCERY",
        annual_department == "GROCERY" & !is.na(annual_group) &
          !str_detect(annual_group, "NUTRITION|SUPPLEMENT|COMBINATION PACK") ~ "DRY GROCERY",
        annual_department %in% c("DRY GROCERY", "GROCERY FOOD") ~ "DRY GROCERY"),
      recovered = legacy_unknown & !is.na(annual_food),
      department_descr = if_else(recovered, annual_food, department_descr),
      product_group_descr = if_else(recovered, annual_group, product_group_descr),
      product_module_descr = if_else(recovered, annual_module, product_module_descr))
}

describe_products <- function(items, y, modules) {
  if (y < 2021) {
    # In the old files match the UPC and its version first. The resulting
    # module code links the product to its department and group.
    fields <- cols_only(upc = "c", upc_ver_uc = "i", product_module_code = "i",
                        upc_descr = "c")
    products <- scanned_products("products.tsv", items, fields) %>%
      rename(code = upc_ver_uc, product_descr = upc_descr)
    items <- items %>%
      left_join(products, by = c("upc", "code"), relationship = "many-to-one") %>%
      left_join(modules, by = "product_module_code")
  } else {
    # In 2021 the second key is the module. A text code like DEFA has no
    # numeric counterpart. A UPC alone is useful only if descriptions agree.
    fields <- cols_only(upc = "c", year = "i", product_module_code = "c",
                        product_descr = "c")
    products <- scanned_products("productdesc.tsv", items, fields) %>%
      filter(year == 2021, !is.na(product_descr)) %>%
      transmute(upc, code = suppressWarnings(as.integer(product_module_code)),
                product_descr) %>%
      distinct()

    # Keep a UPC and module pair only when it gives one description. Build
    # a second list for barcodes with just one description across modules.
    pairs <- products %>%
      filter(!is.na(code)) %>%
      add_count(upc, code) %>%
      filter(n == 1) %>%
      select(-n)

    backup <- products %>%
      distinct(upc, text = product_descr) %>%
      filter(!duplicated(upc), !duplicated(upc, fromLast = TRUE))

    # Try the two-key match first. coalesce() takes the UPC-only text when
    # the first description is missing.
    items <- items %>%
      left_join(pairs, by = c("upc", "code")) %>%
      left_join(backup, by = "upc") %>%
      mutate(product_descr = coalesce(product_descr, text), product_module_code = code) %>%
      left_join(modules, by = "product_module_code") %>%
      annual_labels()
  }

  items
}
