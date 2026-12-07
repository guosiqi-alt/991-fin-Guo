# Product descriptions and Nielsen department rules are held fixed across releases.

# I call this function once the purchases have Nielsen product descriptions.
# It adds three columns used later to count grocery trips and calculate food-group spending.
classify_items <- function(x) {
    # Each row in x represents an item. I use four text fields, starting with its department (D).
    # coalesce() turns missing text into an empty string, and toupper() makes case consistent.
    D <- toupper(coalesce(x$department_descr, ""))
    # G is the product group, such as CHEESE. A group is broader than a product module.
    G <- toupper(coalesce(x$product_group_descr, ""))
    # M is the module description, which gives a more specific product type within the group.
    M <- toupper(coalesce(x$product_module_descr, ""))
    # I is the item description. It can contain details such as SKIM or WHOLE WHEAT.
    I <- toupper(coalesce(x$product_descr, ""))
    # I combine module and item text so a keyword can be found in either field.
    S <- paste(M, I)

    # has() returns TRUE for each row whose combined description matches the pattern p.
    has <- function(p) grepl(p, S, perl = TRUE)
    # grp() searches only the group name. In the patterns below, | means 'or' and ^ and $ mark the start and end of the text.
    grp <- function(p) grepl(p, G, perl = TRUE)

    # A product in any of these six grocery departments starts with food = 1. Other departments start at 0.
    food <- as.integer(D %in% c("DRY GROCERY", "FROZEN FOODS", "DAIRY", "DELI", "FRESH PRODUCE", "PACKAGED MEAT"))
    # A blank department, MAGNET DATA or UNCLASSIFIED gives too little information, so I mark food as missing.
    food[D %in% c("", "MAGNET DATA", "UNCLASSIFIED")] <- NA_integer_
    # Pet-food groups, dog or cat food descriptions, and the listed module codes are excluded even if the department matched.
    food[grp("PET FOOD") | has("DOG FOOD|CAT FOOD") | x$product_module_code %in% c(450, 451, 454, 456, 
        458, 459, 461)] <- 0L

    # These five departments count as perishable for the trip rule. An online grocery trip later needs at least one such food item.
    per <- as.integer(D %in% c("DAIRY", "DELI", "FRESH PRODUCE", "FROZEN FOODS", "PACKAGED MEAT"))

    # veg flags groups that mention vegetables or fresh produce. The later rules split them into more specific categories.
    veg <- grp("VEGETABLE|FRESH PRODUCE")
    # grain flags possible grain products using both group and item descriptions. Whole grains are identified separately below.
    grain <- grp("BREAD|GRAIN|CEREAL|PASTA|CRACKER|FLOUR|BAKING MIX|BREAKFAST|BAKED GOOD|SNACKS") | has("BREAD|NOODLE|TORTILLA|CEREAL")

    # I assign one spending category per item. In case_when(), the first TRUE condition wins, so the order matters.
    # Read the condition to the left of ~ and the assigned category to its right, even when the label continues on the next line.
    # Soup and bouillon are checked first. Prepared dishes such as frozen dinners can be classified as entrees.
    cat <- case_when(grp("SOUP") | has("BOUILLON") ~ "soup", grp("PREPARED FOOD|PIZZA/SNACKS") | has("ENTREE|FROZEN DINNER|MEAL KIT|SANDWICH -") ~ 
    # An exact CHEESE group or a cottage-cheese description goes to cheese. The listed spreads, oils and dressings share a category.
        "entree", grp("^CHEESE$") | has("COTTAGE CHEESE") ~ "cheese", grp("BUTTER AND MARGARINE|CONDIMENT|SHORTENING|DRESSINGS, MAYO|PICKLES|SPICES") ~ 
    # Dessert and sweetener groups, plus descriptions such as CAKE or COOKIES, go to sweets.
        "fat_condiment", grp("CANDY|COOKIES|SWEETENERS|SYRUPS|JAMS|ICE CREAM|PUDDING|DESSERTS") | has("CAKE|ICE CREAM|CANDY|DESSERT|COOKIES|ICE POP") ~ 
    # Coffee and tea have their own category. I check for 100% or pure juice before the broader soft-drink rule.
        "sweets", grp("COFFEE|^TEA$") ~ "coffee_tea", grp("JUICE|SOFT DRINK|CARBONATED") & has("100 ?%|100 PCT|PURE JUICE") ~ 
    # A carbonated-drink group or a description such as FRUIT PUNCH can place the product in soft_drink.
        "juice", grp("CARBONATED|SOFT DRINK") | has("FRUIT DRINK|LEMONADE|FRUIT PUNCH") ~ "soft_drink", 
    # A second juice rule accepts an item labeled JUICE in a juice group if its item description omits COCKTAIL, DRINK and NECTAR.
        grp("JUICE") & grepl("JUICE", I) & !grepl("COCKTAIL|DRINK|NECTAR|PUNCH", I) ~ "juice", grp("MILK|YOGURT") & 
    # Milk or yogurt with a skim, reduced-fat or similar label goes to lower_fat_dairy. Other listed dairy goes to regular_dairy.
            has("NON.?FAT|FAT.?FREE|SKIM|LOW.?FAT|REDUCED.?FAT|[12] ?%") ~ "lower_fat_dairy", grp("MILK|YOGURT|SOUR CREAM") ~ 
    # Eggs are checked next. Processed-meat terms come before fish, poultry and red meat, so turkey sausage can match processed_meat first.
            "regular_dairy", grp("^EGGS$") | has("EGGS-FRESH") ~ "eggs", has("BACON|SAUSAGE|FRANKFURT|LUNCHMEAT|COLD CUT|HOT DOG|SALAMI|BOLOGNA") ~ 
    # Canned seafood and fish terms such as TUNA and SALMON go to fish.
            "processed_meat", grp("SEAFOOD - CANNED") | has("SEAFOOD|FISH|SALMON|TUNA|SHRIMP|TILAPIA|SARDINE") ~ 
    # The poultry rule covers chicken and turkey. The next rule looks for beef, pork and other red meats.
            "fish", has("POULTRY|CHICKEN|TURKEY|GAME BIRD") ~ "poultry", has("BEEF|PORK|VEAL|LAMB|STEAK|REFERENCE CARD MEAT") ~ 
    # Nut butters and the NUTS group go to nuts_seeds. Plain potato terms are checked before the vegetable rules.
            "red_meat", has("PEANUT BUTTER|ALMOND BUTTER|NUT BUTTER") | G == "NUTS" ~ "nuts_seeds", has("POTATO") & 
    # The potato rule skips sweet potatoes and potato chips. For vegetable-group items I then look for dark-green vegetable names.
            !has("SWEET POTATO|POTATO CHIP") ~ "potato", veg & has("BROCCOLI|SPINACH|COLLARD|KALE|DARK GREEN") ~ 
    # Carrots, pumpkins, sweet potatoes and tomatoes are among the names used for red-orange vegetables.
            "dark_green", veg & has("CARROT|PUMPKIN|SWEET POTATO|BUTTERNUT|TOMATO|RED PEPPER") ~ "red_orange", 

    # Named beans, lentils, chickpeas and tofu are grouped under legumes.
        has("LENTIL|CHICKPEA|GARBANZO|REFRIED|PINTO|BLACK BEAN|KIDNEY BEAN|BAKED BEAN|NAVY BEAN|TOFU") ~ 
    # Fruit can match a group beginning with 'FRUIT -' or a specific phrase such as FROZEN FRUIT.
            "legumes", grp("^FRUIT -") | has("FRESH FRUIT|CUT FRESH.*FRT|FROZEN FRUIT|REFERENCE CARD FRUITS|BANANA|BLUEBERR|APPLE SAUCE") ~ 
    # The remaining vegetable rule excludes dried grains. An item in FRESH PRODUCE also needs an explicit vegetable or herb term.
            "fruit", veg & !grp("GRAINS - DRIED") & (D != "FRESH PRODUCE" | has("VEGETABLE|VGTBL|HERB|LETTUCE")) ~ 
    # Within the grain items, I look for whole grain, brown rice, rolled oats and similar descriptions.
            "other_veg", grain & has("WHOLE.?GRAIN|WHOLE.?WHEAT|BRN RICE|BROWN RICE|OATMEAL|ROLLED OAT") ~ 
    # Remaining grain candidates go to other_grain. The final group rules pick up additional sweets and prepared entrees.
            "whole_grain", grain ~ "other_grain", grp("TABLE SYRUPS|SUGAR|GUM") ~ "sweets", grp("DRESSINGS/SALADS/PREP FOODS-DELI|DOUGH PRODUCTS") ~ 
    # If none of the rules match, the spending category stays missing. Such an item can still be counted as grocery spending.
            "entree", .default = NA_character_)

    # I return the original columns plus food, perishable and category. .env$food refers to the flag created in this function.
    # Only items marked food = 1 can keep a spending category. This code classifies purchases from descriptions and does not measure nutrients.
    mutate(x, food = .env$food, perishable = per, category = if_else(food == 1L, cat, NA_character_))
}
