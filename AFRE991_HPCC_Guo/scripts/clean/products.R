# 1. Identify products before aggregating any purchases ------------------------
# The numbers below are NielsenIQ product module codes. Use the same rules
# in all four years for the extension. The selected snack and drink groups
# cover part of the processed foods in the basket.
dga_tags <- function(x) {
  # Search the item name, extra description, flavor and formula together.
  # A word such as DIET may appear in only one of these fields.
  id <- x$product_module_code
  words <- toupper(paste(x$product_descr, x$detail, x$flavour, x$formula))
  has <- function(pattern) grepl(pattern, words, perl = TRUE)
  module <- toupper(coalesce(x$product_module_descr, ""))
  # Start with drinks, candy, cookies and desserts. Use the exclusions
  # below to separate diet drinks, water and pure juice.
  diet <- id %in% c(1553, 1533, 1536) |
    has("\\b(DIET|DT|UNSWEETENED|UNSWT|ZERO SUGAR|SUGAR FREE|NO ADDED SUGAR|NO SUGAR|SGR FR|SGR FREE|ZERO CALORIE|SUGARFREE|SUGAR-FREE|ZERO SGR|NO SGR|S/F)\\b")
  soft <- id %in% c(1484, 1553) &
    !has("CLUB SODA|SELTZER|SPARKLING WATER|SODA WATER|UNSWEETENED WATER|MINERAL WATER")
  punch <- id %in% c(1041, 1042) & !has("100 ?(%|PCT|PERCENT)|PURE JUICE")
  candy <- id %in% c(1491:1494, 1497, 1498, 1501, 1511, 1533, 1536, 1617, 1618)
  cookie <- id %in% c(1362, 1611, 466)
  dessert <- id %in% c(2672, 2675, 2671, 1721, 2665, 4004:4007, 4012, 1610, 1606, 2648)
  soda_zero <- soft & has("\\b(ZERO|ZR|ZRO|DIETETIC)\\b")
  # SUGAR_GRAM reports total sugar. Use product type and text to flag
  # likely sources of added sugar. Drop diet items and labels with zero
  # sugar. is.na() keeps a missing sugar value from ruling out a match.
  sweet <- (soft | punch | candy | cookie | dessert) & !diet & !soda_zero &
    (is.na(x$sugar) | x$sugar > 0)
  # Identify chips for the main measure and meats and meals for the broader one.
  chips <- id %in% c(1318, 1323:1326, 1662)
  meats <- id %in% c(3572, 3574, 3576:3578, 1619, 1629, 1630, 3617, 3618, 1689, 449, 463) &
    grepl("SAUSAGE|FRANK|LUNCHMEAT|COLD CUT|BACON", module)
  ready <- id %in% c(2631, 3616, 2628, 2629, 1265, 1340) |
    grepl("^ENTREES.*FROZEN|^ENTREES-REFRIGERATED", module)
  # core combines five flags with |, so a product only has to match one.
  # broad adds ready meals, selected processed meats and frozen desserts.
  core <- (soft | punch | candy | cookie | chips)
  broad <- core | ready | meats | id %in% c(2672, 2675, 2671, 1721, 2665, 1360, 1341)
  # Exclude prepared or flavored versions from the basic food groups below.
  simple <- !has("BREADED|BATTERED|NUGGET|FRIED|SAUSAGE|CANDIED|CHOCOLATE|GLAZED|MARINATED|SMOKED|BACON|MEATBALL|HOT DOG|SWEETENED|DRESSING|SALAD KIT|IN SAUCE|WITH SAUCE|MEAL KIT")
  # Count spending on basic protein foods only if simple is TRUE. A breaded
  # chicken product can still add grams of protein to the separate nutrient
  # measure if the nutrition label is usable.
  meat <- id %in% c(455, 464, 1628, 3561, 6078, 2680, 2681, 2687, 2688, 2689, 2691)
  fish <- id %in% c(465, 1659, 2645, 2682, 2683, 2686, 3579, 6065)
  egg <- id %in% c(1673, 4100)
  plant <- id %in% c(1315, 1506:1509) & !has("HONEY|COATED|CANDY")
  protein_food <- (meat | fish | egg | plant) & simple
  # Exclude chips, fries and sweetened fruit from the produce group.
  produce <- (x$department_descr %in% "FRESH PRODUCE" |
                id %in% c(453, 460, 1620, 1621, 1670, 1688, 6050, 6070, 2664, 2608, 2620,
                          2630, 2636, 2640:2642, 2644)) & simple &
    !has("CHIPS|FRIES|SYRUP|JUICE|BREADING")
  # Keep whole-grain products outside the dessert and processed groups.
  grain <- x$category %in% "whole_grain" & !broad & !dessert &
    !has("FROSTED|ICED|HONEY|SUGAR|CARAMEL|CHOCOLATE|SWEETENED")
  # Plain dairy includes regular milk and plain yogurt, irrespective of fat.
  milk <- id %in% c(3625, 3626) &
    !has("VANILLA|CHOCOLATE|STRAWBERRY|SWTND|SWEETENED|FLAVORED MILK|EGGNOG")
  plain <- id %in% c(3603, 1634) & has("\\b(PLAIN|PLN|UNFLAVORED|UNSWEETENED)\\b") &
    !has("FRUIT|VANILLA|HONEY|CHOCOLATE|STRAWBERRY")
  # Regular soda can be both sweet and core. overlap keeps these shared
  # items, and common keeps the rest of core. sweet_module repeats the
  # sugar classification using only module codes.
  tibble(sweet, core, broad, overlap = sweet & core, protein_food, produce,
         grain, dairy = milk | plain, oil = id %in% 1193, meats,
         regular_soda = soft & sweet, snack = chips | cookie | candy,
         common = core & !sweet, sweet_module = id %in% c(1484, 1041, 1042) |
           ((candy | cookie | dessert) & !id %in% c(1533, 1536)))
}


# Keep the names in the same order as the tibble above. monthly_basket()
# loops over these columns and sums the dollars on flagged items.
food_tags <- c("sweet", "core", "broad", "overlap", "protein_food", "produce",
               "grain", "dairy", "oil", "meats", "regular_soda", "snack",
               "common", "sweet_module")


# 2. Match each scanned product to its description and nutrition evidence -----
# The second key is the UPC version through 2020 and module in 2021.
# Earlier nutrient matches require the same UPC, module, version and
# pack count. Keep unmatched products in the spending totals.
products_for_year <- function(y, modules, bridge, nutrients) {
  scanned <- readRDS(file.path(batch_folder(y), "scanned.rds"))
  # Attach descriptions and classify the product before adding nutrients.
  # filter(food == 1L) defines the grocery list used for both analyses.
  base <- describe_products(scanned, y, modules) %>%
    left_join(bridge, by = c("upc", "product_module_code"), relationship = "many-to-one") %>%
    classify_items() %>% filter(food == 1L) %>%
    select(upc, code, product_module_code, product_descr, department_descr,
           product_module_descr, category, perishable)
  # Through 2020, use stable to select labels and match the old UPC version.
  # Keep the annual flavor and formula only if the pair has one description.
  if (y < 2021) {
    labels <- nutrients %>% filter(stable) %>% rename(code = old_version)
    descriptive <- read_large(paste0("products_extra_", y, ".tsv"),
                               c("upc", "upc_ver_uc", "flavor_descr", "formula_descr"), "upc") %>%
      transmute(upc, code = upc_ver_uc, flavour = flavor_descr, formula = formula_descr) %>%
      distinct() %>% add_count(upc, code) %>% filter(n == 1) %>% select(-n)
    x <- base %>% left_join(labels, by = c("upc", "product_module_code", "code"),
                            relationship = "many-to-one") %>%
      left_join(descriptive, by = c("upc", "code"), relationship = "many-to-one") %>%
      mutate(detail = coalesce(text21, ""))
  } else {
    # In 2021 the module already serves as the second key. Use that year's
    # flavor and formula from the label file.
    x <- base %>% left_join(nutrients, by = c("upc", "product_module_code"),
                            relationship = "many-to-one") %>%
      mutate(flavour = FLAVOR, formula = FORMULATION, detail = "")
  }
  # Require one row per product key. Every core item must also be in broad.
  flags <- dga_tags(x)
  stopifnot(identical(names(flags), food_tags), nrow(x) == nrow(base), !anyDuplicated(x[c("upc", "code")]),
            !anyNA(flags), all(!flags$core | flags$broad))
  # For Figure 6, count regular soda under sweet only. rowSums() counts the
  # TRUE flags for each item. One means it belongs to a named group and
  # zero means it goes to other groceries. Table 3 keeps the overlap.
  display_groups <- select(flags, protein_food, produce, dairy, grain, oil, sweet, common)
  stopifnot(all(rowSums(display_groups) <= 1),
            all(flags$common == (flags$core & !flags$sweet)))
  bind_cols(select(x, upc, code, perishable, category, grams, kcal), flags)
}

# Use the target file to keep the same 24 columns in all spending matrices.
tfp <- read_csv("data/tfp_targets.csv", show_col_types = FALSE)
food_groups <- names(tfp)
# Build the module and label lookups once. products_for_year() uses
# both when it reads the scanned items for each year.
modules <- module_names()
bridge <- read_labels()
