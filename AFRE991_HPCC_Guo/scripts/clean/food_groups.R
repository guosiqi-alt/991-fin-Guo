# Use the same grocery definitions in all four years.

# Classify one row per product. The trip calculation needs food and
# perishable. The USDA score also needs a category.
classify_items <- function(x) {
  # Clean the text before matching. coalesce() replaces a missing name with
  # an empty string and toupper() makes the search case insensitive.
  D <- toupper(coalesce(x$department_descr, ""))
  # D is the department, G the product group and M the more specific module.
  G <- toupper(coalesce(x$product_group_descr, ""))
  M <- toupper(coalesce(x$product_module_descr, ""))
  item <- toupper(coalesce(x$product_descr, ""))
  # Combine module and item text. A module may say MILK and the item may
  # add the fat percentage.
  S <- paste(M, item)

  # grepl() gives one TRUE or FALSE per row. has() searches both fields.
  has <- function(p) grepl(p, S, perl = TRUE)
  # grp() searches only the group. In a pattern, | means either term,
  # so DOG FOOD|CAT FOOD picks up either description.
  grp <- function(p) grepl(p, G, perl = TRUE)

  # %in% checks the department list. as.integer() turns a match into 1.
  food <- as.integer(D %in% c("DRY GROCERY", "FROZEN FOODS", "DAIRY", "DELI", "FRESH PRODUCE", "PACKAGED MEAT"))
  # Leave ambiguous departments unclassified until the fresh-food check.
  food[D %in% c("", "MAGNET DATA", "UNCLASSIFIED")] <- NA_integer_
  # Keep fresh foods recorded with Magnet reference cards. A card labeled
  # only MEAT counts toward grocery spending even when the type is unclear.
  card <- D == "MAGNET DATA" & grepl("REFERENCE CARD|RANDOM WEIGHT", paste(G, M, item))
  fresh_card <- card & grepl("FRUIT|VEGETABLE|PRODUCE|MEAT|BEEF|PORK|POULTRY|CHICKEN|TURKEY|FISH|SEAFOOD", paste(G, M, item))
  food[fresh_card] <- 1L
  # Exclude pet food even if the department is a grocery department.
  food[grp("PET FOOD") | has("DOG FOOD|CAT FOOD") | x$product_module_code %in% c(450, 451, 454, 456,
      458, 459, 461)] <- 0L

  # Flag perishables here. A trip qualifies online later if at least one
  # grocery on the receipt has per = 1 and the retailer is online.
  per <- as.integer(D %in% c("DAIRY", "DELI", "FRESH PRODUCE", "FROZEN FOODS", "PACKAGED MEAT"))

  per[fresh_card & food %in% 1L] <- 1L

  # Use details from another year only when the product descriptions agree
  # with the link built in product_bridge.R.
  id <- x$product_module_code
  link <- coalesce(x$matched, FALSE)
  same <- link & (item == x$legacy | item == x$recent)
  use <- same | coalesce(item == x$recent, FALSE)
  words <- paste("", item, if_else(same, x$legacy, ""), if_else(same, x$recent, ""), "")
  # Match short codes as whole words so a few letters inside a brand
  # name do not change the category.
  token <- function(p) grepl(paste0(" (", p, ") "), words, perl = TRUE)
  claim <- if_else(use, x$fat_claim, "")
  wg_claim <- if_else(use, x$grain_claim, "")
  fat <- if_else(use, x$yogurt_fat, NA_real_)
  focus <- case_when(id == 4000 ~ "Fresh bread", id == 1344 ~ "Ready-to-eat cereal",
                     id == 1348 ~ "Hot cereal", id == 3625 ~ "Refrigerated milk",
                     id == 3603 ~ "Refrigerated yogurt", TRUE ~ "Other")

  # Count 2% fluid milk as lower-fat milk using the 2007 CNPP definition.
  # For yogurt, use fat as a percent of serving weight if available. When
  # that value is missing, look for a low-fat claim or description.
  milk <- id %in% c(3625L, 3592L) | M %in% c("MILK-SHELF STABLE", "DAIRY-BUTTERMILK-REFRIGERATED")
  yogurt <- id %in% c(3603L, 3612L)
  low_claim <- grepl("^(NON.?FAT|FAT FREE|LOW FAT|0 PERCENT FAT)$", claim)
  low_text <- grepl("NON.?FAT|FAT.?FREE|SKIM|LOW.?FAT|(^|[^0-9.])[01] *(%|PCT|PERCENT)", words) |
    token("SKM|FF|NF|LF|L-F|LTNF")
  milk_low <- low_text | low_claim | token("2%RF|2%|RF") |
    grepl("REDUCED(/LESS)?.?FAT|(^|[^0-9.])2 *(%|PCT|PERCENT)|BUTTERMILK", paste(words, claim, M))
  yogurt_low <- if_else(is.finite(fat), fat < 1.55, low_claim | low_text)
  whole_milk <- token("WH|W-MK") | grepl("WHOLE MILK|MILK WHOLE|FULL FAT", words)

  # A wheat label alone is inconclusive. Use the module code before
  # interpreting abbreviations such as W-W on a bread label.
  wg_text <- grepl("WHOLE.?GRAIN|WHOLE.?WHEAT|BRN RICE|BROWN RICE|OATMEAL|ROLLED OAT|SHREDDED WHEAT|STEEL.?CUT OAT",
                   paste(words, wg_claim))
  wg_code <- (id %in% 4000L & token("WW100%|W-W|G-WH|OM")) |
    (id %in% 1344L & token("SH WHT|OM|WHL WHT|WHL GRN")) |
    (id %in% 1348L & token("OM|OT|RLD OT|WHL GRN"))
  # Whole fruits and vegetables with an explicit fresh module may have
  # a short or missing product description in the earlier master file.
  fruit_names <- paste("FRESH", c("STRAWBERRIES", "APPLES", "ORANGES", "KIWI", "GRAPEFRUIT", "CRANBERRIES"))
  veg_names <- paste("FRESH", c("MUSHROOMS", "ONIONS", "CELERY", "CAULIFLOWER", "GARLIC", "RADISHES", "SPROUTS"))
  veg <- grp("VEGETABLE|FRESH PRODUCE")
  # Identify possible grains first. Whole grains need additional evidence.
  grain <- grp("BREAD|GRAIN|CEREAL|PASTA|CRACKER|FLOUR|BAKING MIX|BREAKFAST|BAKED GOOD|SNACKS") | has("BREAD|NOODLE|TORTILLA|CEREAL")

  # case_when() takes the first matching rule for each row. This is why
  # the more specific descriptions come before the broad groups.
  cat <- case_when(
    # Handle exact module names first so a flavor cannot override the food.
    G == "FRESH PRODUCE" & M %in% fruit_names ~ "fruit",
    G == "FRESH PRODUCE" & M %in% veg_names ~ "other_veg",
    M == "PRECUT FRESH SALAD MIX" & !has("SALAD KIT|DRESSING|CHICKEN|BACON") ~ "other_veg",
    M == "WATER-BOTTLED" ~ NA_character_,
    M %in% c("POPCORN - POPPED", "POPCORN - UNPOPPED") ~ "whole_grain",
    id %in% c(1323L, 1324L) & !has("SWEET POTATO") ~ "potato",
    id %in% c(4000L, 1344L, 1348L) & (wg_text | wg_code) ~ "whole_grain",
    id %in% c(4000L, 1344L, 1348L) ~ "other_grain",
    # Try the lower-fat rule first. The remaining milk and yogurt go to
    # regular_dairy.
    milk & !whole_milk & milk_low ~ "lower_fat_dairy",
    yogurt & !whole_milk & yogurt_low ~ "lower_fat_dairy",
    milk | yogurt ~ "regular_dairy",
    M %in% c("ICE CREAM - BULK", "YOGURT - FROZEN", "CHEESE - PROCESSED - CREAM CHEESE") ~ "regular_dairy",
    M == "COOKIES" & !wg_text ~ "other_grain",
    M == "COOKIES" & wg_text ~ "whole_grain",
    M == "FRESH MEAT" & token("BF|PRK|PK|LMB|VL") ~ "red_meat",
    M == "FRESH MEAT" & token("TRKY|CHKN|CHCKN|CHK") ~ "poultry",
    M %in% c("BRATWURST & KNOCKWURST", "FRANKS-COCKTAIL-REFRIGERATED") ~ "processed_meat",
    M %in% c("CROUTONS", "STUFFING PRODUCTS") ~ "other_grain",
    M %in% c("CHOCOLATE CHIPS & MORSELS", "BAKING CHOCOLATE", "FROSTING READY-TO-SPREAD") ~ "sweets",
    startsWith(M, "FRUIT JUICE") & !has("COCKTAIL|FRUIT DRINK|PUNCH|LEMONADE") ~ "juice",
    has("FISH STICKS|FISH-STICKS") ~ "entree",
    grp("SOUP") | has("BOUILLON") ~ "soup",
    grp("PREPARED FOOD|PIZZA/SNACKS") | has("ENTREE|FROZEN DINNER|MEAL KIT|SANDWICH -") ~ "entree",
    grp("^CHEESE$") | has("COTTAGE CHEESE") ~ "cheese",
    grp("BUTTER AND MARGARINE|CONDIMENT|SHORTENING|DRESSINGS, MAYO|PICKLES|SPICES") ~ "fat_condiment",
    grp("CANDY|COOKIES|SWEETENERS|SYRUPS|JAMS|ICE CREAM|PUDDING|DESSERTS") |
      has("CAKE|ICE CREAM|CANDY|DESSERT|COOKIES|ICE POP") ~ "sweets",

    # Separate pure juice from the broader soft drink category.
    grp("COFFEE|^TEA$") ~ "coffee_tea",
    grp("JUICE|SOFT DRINK|CARBONATED") & has("100 ?%|100 PCT|PURE JUICE") ~ "juice",
    grp("CARBONATED|SOFT DRINK") | has("FRUIT DRINK|LEMONADE|FRUIT PUNCH") ~ "soft_drink",
    grp("JUICE") & grepl("JUICE", item) & !grepl("COCKTAIL|DRINK|NECTAR|PUNCH", item) ~ "juice",

    grp("^MILK$") & has("BUTTERMILK|SOY MILK") ~ "lower_fat_dairy",
    grp("MILK|YOGURT|SOUR CREAM") ~ "regular_dairy",
    grp("^EGGS$") | has("EGGS-FRESH") ~ "eggs",

    # For example, turkey sausage goes to processed meat before poultry.
    has("BACON|SAUSAGE|FRANKFURT|LUNCHMEAT|COLD CUT|HOT DOG|SALAMI|BOLOGNA") ~ "processed_meat",
    grp("SEAFOOD - CANNED") | has("SEAFOOD|FISH|SALMON|TUNA|SHRIMP|TILAPIA|SARDINE") ~ "fish",
    has("POULTRY|CHICKEN|TURKEY|GAME BIRD") ~ "poultry",
    has("BEEF|PORK|VEAL|LAMB|STEAK") ~ "red_meat",
    has("PEANUT BUTTER|ALMOND BUTTER|NUT BUTTER") | G == "NUTS" ~ "nuts_seeds",

    # red_orange is the original variable name. Here it covers orange
    # vegetables only, in line with Appendix A2 and CNPP Table 3.
    has("POTATO") & !has("SWEET POTATO|POTATO CHIP") ~ "potato",
    veg & has("BROCCOLI|SPINACH|COLLARD|KALE|DARK GREEN") ~ "dark_green",
    veg & has("CARROT|PUMPKIN|SWEET POTATO|BUTTERNUT|WINTER SQUASH|YAMS") ~ "red_orange",
    veg & has("TOMATO|RED PEPPER") ~ "other_veg",
    has("LENTIL|CHICKPEA|GARBANZO|REFRIED|PINTO|BLACK BEAN|KIDNEY BEAN|BAKED BEAN|NAVY BEAN|TOFU") ~ "legumes",
    grp("^FRUIT -") |
      has("FRESH FRUIT|CUT FRESH.*FRT|FROZEN FRUIT|REFERENCE CARD FRUITS|BANANA|BLUEBERR|APPLE SAUCE") ~ "fruit",
    veg & !grp("GRAINS - DRIED") &
      (D != "FRESH PRODUCE" | has("VEGETABLE|VGTBL|HERB|LETTUCE")) ~ "other_veg",

    # Identify whole grains before the general grain category.
    grain & wg_text ~ "whole_grain",
    grain ~ "other_grain",
    grp("TABLE SYRUPS|SUGAR|GUM") ~ "sweets",
    grp("DRESSINGS/SALADS/PREP FOODS-DELI|DOUGH PRODUCTS") ~ "entree",

    # Leave a grocery without a clear match as NA. Its dollars still count
    # when checking how much of the basket could be classified.
    .default = NA_character_
  )

  # Keep the food and perishable flags even when the category is missing.
  # .env$food refers to the flag just created in this function.
  mutate(x, food = .env$food, perishable = per, category = if_else(food == 1L, cat, NA_character_),
         matched = same, focus = .env$focus)
}
