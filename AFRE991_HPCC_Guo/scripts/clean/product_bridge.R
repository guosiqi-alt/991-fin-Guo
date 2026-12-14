# 1. Match abbreviated labels to longer descriptions across Nielsen releases ----
# Some of the older descriptions only give a short name. Match the same
# UPC and module across years for milk, yogurt, bread and cereal. The extra
# text helps identify the product. Keep the price and date from the receipt.
bridge_modules <- c(1344L, 1348L, 3592L, 3603L, 3612L, 3625L, 4000L)

read_labels <- function() {
  # Select the same seven modules in both releases. Rename the two text
  # fields so they can be compared after the join.
  old <- read_large("products.tsv", c("upc", "upc_descr", "product_module_code"), "upc") %>%
    filter(product_module_code %in% bridge_modules) %>%
    rename(legacy = upc_descr)

  recent <- read_large("productdesc.tsv", c("upc", "product_descr", "product_module_code", "year"),
                       c("upc", "product_module_code")) %>%
    filter(year == 2021, product_module_code %in% as.character(bridge_modules)) %>%
    transmute(upc, product_module_code = as.integer(product_module_code), recent = product_descr)

  # Use fat and ingredient claims to distinguish dairy and whole-grain products.
  fields <- c("upc", "year", "FAT_PRESENCE_CLAIM", "TOTAL_FAT_GRAM", "SERVING_SIZE_METRIC",
              "STRATEGIC_INGREDIENT_PRESENCE_CLAIM")
  attributes <- read_large("productattributes.tsv", fields, "upc") %>%
    filter(year == 2021, upc %in% recent$upc)

  build_bridge(old, recent, attributes)
}

build_bridge <- function(old, recent, attributes) {
  # distinct() removes identical rows. add_count() counts the descriptions
  # still tied to a UPC and module. Keep the pair only when n equals one.
  unique_module <- function(x) {
    x %>% filter(!is.na(upc)) %>% distinct() %>%
      add_count(upc, product_module_code) %>% filter(n == 1) %>% select(-n)
  }
  # Keep a blank older label as an empty string. After the join, NA means
  # there was no unique older match. An empty string means the key matched
  # but the text was missing.
  old <- unique_module(mutate(old, legacy = coalesce(legacy, "")))
  recent <- unique_module(recent) %>% filter(!is.na(recent))
  # Check the claims separately. Here the only matching field is UPC.
  attr_one <- attributes %>%
    distinct(upc, FAT_PRESENCE_CLAIM, TOTAL_FAT_GRAM, SERVING_SIZE_METRIC,
             STRATEGIC_INGREDIENT_PRESENCE_CLAIM) %>%
    add_count(upc) %>% filter(n == 1) %>% select(-n)
  # Start with the 2021 labels and add the older description and claims.
  # Mark the matched rows before filling missing text with empty strings.
  bridge <- recent %>%
    left_join(old, by = c("upc", "product_module_code"), relationship = "one-to-one") %>%
    left_join(attr_one, by = "upc", relationship = "many-to-one") %>%
    mutate(
      matched = !is.na(legacy),
      legacy = toupper(coalesce(legacy, "")), recent = toupper(recent),
      fat_claim = coalesce(FAT_PRESENCE_CLAIM, ""),
      grain_claim = coalesce(STRATEGIC_INGREDIENT_PRESENCE_CLAIM, ""),
      # Read fat and serving weight only when both are in grams. For example,
      # 2 g of fat in a 160 g serving gives 100 × 2 / 160 = 1.25%.
      fat = as.numeric(str_extract(TOTAL_FAT_GRAM, "^[0-9.]+(?= GRAM$)")),
      serving = as.numeric(str_extract(SERVING_SIZE_METRIC, "^[0-9.]+(?= GRAM$)")),
      yogurt_fat = if_else(product_module_code %in% c(3603L, 3612L) &
                             serving > 0 & fat >= 0 & fat <= serving, 100*fat/serving, NA_real_)
    ) %>%
    select(upc, product_module_code, matched, legacy, recent, fat_claim, grain_claim, yogurt_fat)
  stopifnot(!anyDuplicated(bridge[c("upc", "product_module_code")]))
  bridge
}
