# 1. Figure 6 shows the average pre-rollout grocery budget -----------------
# Average the monthly shares for treated households in months −6 to −1.
# Each available month counts once. A 10% share fills 10% of the triangle.
# priority sets the direction for the colors. An increase in produce and
# a decrease in sweetened items both count as moving toward the guidelines.
basket_key <- tribble(
  ~outcome,       ~name,                        ~priority,
  "protein_food", "Basic protein foods",          1,
  "produce",      "Fruit and vegetables",         1,
  "dairy",        "Plain dairy",                  1,
  "grain",        "Whole grains",                 1,
  "oil",          "Olive oil",                    1,
  "sweet",        "Likely sweetened items",      -1,
  "common",       "Other snacks and drinks",     -1,
  "other",        "Other groceries",              0
)

# Before combining estimates, check that all spending categories use the same
# sample counts, comparison months and weights.
basket_shares <- function(m) {
  inputs <- c("protein_food", "produce", "dairy", "grain", "oil", "sweet", "core", "overlap")
  rows <- effects %>% filter(model == m, outcome %in% inputs)
  stopifnot(setequal(rows$outcome, inputs), !anyDuplicated(rows$outcome),
            all(rows$unit == "pp"), n_distinct(rows$pre_months) == 1,
            n_distinct(rows$observations) == 1, n_distinct(rows$households) == 1)

  # Group by rollout month g and calendar month t. A count of one distinct
  # set of dates, sample sizes and weights means the same comparison was
  # used for all eight inputs.
  pairs <- comparison_counts %>% filter(model == m, outcome %in% inputs, event >= 0)
  checks <- pairs %>%
    group_by(g, t) %>%
    summarise(n_series = n_distinct(outcome),
              n_designs = n_distinct(base, treated, controls_available, controls_used, weight, status),
              .groups = "drop")
  stopifnot(nrow(checks) > 0, all(checks$n_series == length(inputs)),
            all(checks$n_designs == 1), all(pairs$status == "Estimated"))

  # Count regular soda under sweet only. Subtract overlap from core to
  # leave items like chips and diet soda in the other snack group.
  partition <- function(values, total) {
    v <- setNames(values, rows$outcome)
    pieces <- c(v[c("protein_food", "produce", "dairy", "grain", "oil", "sweet")],
                common = unname(v["core"] - v["overlap"]))
    c(pieces, other = total - sum(pieces))
  }
  # The shares add up to 100 and their changes add up to zero. Subtract
  # the seven named groups from each total to get other groceries. This
  # includes white bread, cheese, coffee and other foods outside the groups.
  before <- partition(rows$pre_mean, 100)
  change <- partition(rows$estimate, 0)
  stopifnot(all(before > 0), near(sum(before), 100), near(sum(change), 0))
  # Check the calculation another way. Put each outcome in a separate
  # column, subtract the overlap within each cohort-month, then take the
  # weighted average. Both approaches should give the same change.
  wide <- pairs %>% select(g, t, weight, outcome, att) %>%
    pivot_wider(names_from = outcome, values_from = att) %>%
    mutate(common = core - overlap,
           other = -(protein_food + produce + dairy + grain + oil + sweet + common))
  for (k in names(change)) {
    stopifnot(near(weighted.mean(wide[[k]], wide$weight), change[[k]]))
  }

  # Report significance only for categories with directly estimated effects.
  # Standard errors for overlapping categories cannot be subtracted.
  basket_key %>%
    left_join(select(rows, outcome, p), by = "outcome") %>%
    mutate(model = m, pre_months = first(rows$pre_months),
           share_pct = unname(before[outcome]), att_pp = unname(change[outcome]),
           source = case_when(outcome == "common" ~ "core minus overlap",
                              outcome == "other" ~ "remainder",
                              TRUE ~ "direct"),
           .before = 1)
}
basket <- map_dfr(models, basket_shares)


# 2. Match each polygon's area to its pre-rollout spending share -------------
# The triangle runs from (0, 0) to (−1, 1) and (1, 1). Its total area is 1.
# At height h the area below it is h squared. For example, a group that
# takes up the bottom 4% reaches 20% of the height. Use square roots to
# turn the spending shares into heights.
basket_shapes <- function(d) {
  s <- setNames(d$share_pct / 100, d$outcome)
  piece <- function(key, x, y) tibble(outcome = key, x = unname(x), y = unname(y))
  # Use the three shares together to find the bottom of the top band.
  # cumsum() puts the two internal boundaries in proportion to each share.
  top <- c("protein_food", "produce", "sweet")
  h <- sqrt(1 - sum(s[top]))
  cuts <- c(-1, -1 + 2 * cumsum(s[top]) / sum(s[top]))
  upper <- map_dfr(seq_along(top), function(i) {
    a <- cuts[i]
    b <- cuts[i+1]
    piece(top[i], c(a, b, b*h, a*h), c(1, 1, h, h))
  })

  # Build up from the tip. Oil comes first, then whole grains. The middle
  # section starts above both. Use area = base × height / 2 to find the
  # widths of the dairy and snack triangles.
  oil <- sqrt(s["oil"])
  grain <- sqrt(s["oil"] + s["grain"])
  mid <- (h + grain) / 2
  left <- -h + 2 * s["dairy"] / (h - mid)
  right <- h - 2 * s["common"] / (h - mid)
  # If the two side pieces would cross, divide the whole middle band
  # into three parts with widths proportional to their budget shares.
  if (left >= right) {
    keys <- c("dairy", "other", "common")
    edge <- c(-1, -1 + 2 * cumsum(s[keys]) / sum(s[keys]))
    middle <- map_dfr(seq_along(keys), function(i) {
      bounds <- edge[c(i, i + 1)]
      piece(keys[i], c(h * bounds, grain * rev(bounds)), c(h, h, grain, grain))
    })
  } else {
    middle <- bind_rows(
      piece("dairy", c(-h, left, -mid), c(h, h, mid)),
      piece("common", c(right, h, mid), c(h, h, mid)),
      piece("other", c(left, right, mid, grain, -grain, -mid), c(h, h, mid, grain, grain, mid))
    )
  }
  bind_rows(upper, middle,
    piece("grain", c(-grain, grain, oil, -oil), c(grain, grain, oil, oil)),
    piece("oil", c(-oil, oil, 0), c(oil, oil, 0))
  ) %>% mutate(model = first(d$model))
}

vertices <- map_dfr(models, function(m) basket_shapes(filter(basket, model == m)))
# Pair each corner with the next one. lead() links the last corner back
# to the first. The shoelace formula divides the sum by 2, so multiply
# by 50 to express the area as a percentage.
area_check <- vertices %>%
  group_by(model, outcome) %>%
  summarise(area_pct = 50 * abs(sum(x * lead(y, default = first(y)) -
                                     y * lead(x, default = first(x)))), .groups = "drop")
basket <- basket %>% left_join(area_check, by = c("model", "outcome"), relationship = "one-to-one")
stopifnot(nrow(basket) == 16, max(abs(basket$area_pct - basket$share_pct)) < 1e-9)
basket %>%
  select(model, outcome, name, pre_months, share_pct, area_pct, att_pp, p, source) %>%
  write_csv("output/extension/figures/figure6_shares.csv", na = "")

# 3. Show the budget shares and estimated changes side by side ----------------
# Use priority × att_pp to check direction. Give a separate color to
# an imprecise estimate or a category with no direct test.
pyramid <- function(m) {
  d <- basket %>% filter(model == m) %>%
    mutate(row = 6.50 - (row_number() - 1) * .597,
           share = sprintf("%.2f%%", share_pct),
           change = number(att_pp),
           tone = case_when(is.na(p) ~ "#705D51", p >= .05 ~ gray,
                            priority * att_pp > 0 ~ green, TRUE ~ orange),
           shade = case_when(outcome == "common" ~ "#DFD2C1", is.na(p) ~ "#F0EBE5", p >= .05 ~ "#DFE9F0",
                             priority * att_pp > 0 ~ "#B8E4D5", TRUE ~ "#F8D7BC"))
  # Join each category's values to its corners. The same rescaling applies
  # to every polygon, so the relative areas stay the same. The change in
  # percentage points appears in the right column.
  shape <- vertices %>% filter(model == m) %>%
    left_join(d, by = "outcome", relationship = "many-to-one") %>%
    mutate(x = 4.70 + 4.29*x, y = 1.82 + 5.22*y)

  # Use the average corner coordinates as a starting point for each label.
  centers <- shape %>%
    summarise(cx = mean(x), cy = mean(y), .by = outcome)
  large <- tribble(
    ~outcome,      ~title,
    "protein_food", "Protein foods",
    "produce",     "Fruit & veg.",
    "sweet",       "Likely sweetened*",
    "other",       "Other groceries"
  ) %>% left_join(centers, by = "outcome") %>%
    left_join(d, by = "outcome") %>% mutate(cx = if_else(outcome == "other", 4.70, cx),
                                          cy = if_else(outcome == "other", 5.04, cy))

  # Outside labels keep the olive oil and grain sections at their true sizes.
  small <- tribble(
    ~outcome, ~title,             ~tx,  ~ty,
    "dairy",  "Plain dairy",     1.37, 4.73,
    "common", "Other snacks*",   7.99, 4.73,
    "grain",  "Whole grains",    2.77, 2.47,
    "oil",    "Olive oil",       6.58, 2.16
  ) %>% left_join(centers, by = "outcome") %>% left_join(d, by = "outcome") %>%
    mutate(end = tx + if_else(tx < 4.7, .76, -.76))

  header <- paste0(if_else(m == "g_low130", "Federal 130% cutoff", "State income cutoff"),
                   "     /     ", format(first(d$pre_months), big.mark = ","),
                   " treated household-months before rollout")
  # Draw each group from its ordered corners. The identity scales use
  # the colors assigned above. Text and the table share the same plot.
  ggplot() +
    annotate("text", x = .42, y = 8.61, hjust = 0, size = 3.75, fontface = "bold", colour = green,
             label = "SNAP ONLINE PURCHASING     /     NIELSENIQ  2018–2021") +
    annotate("text", x = 15.56, y = 8.61, hjust = 1, size = 3.72, colour = muted, label = header) +
    annotate("text", x = .40, y = 8.05, hjust = 0, size = 7.45, fontface = "bold", colour = ink,
             label = "How did grocery budgets change after SNAP went online?") +
    annotate("text", x = .42, y = 7.49, hjust = 0, size = 4.30, colour = muted,
             label = "Area shows the average share of grocery spending in the six months before each state’s rollout.") +

    geom_polygon(data = shape, aes(x, y, group = outcome, fill = shade),
                 colour = "white", linewidth = .38) +
    scale_fill_identity() + scale_colour_identity() +
    geom_text(data = large, aes(cx, cy+.16, label = title), colour = ink, size = 4.35) +
    geom_text(data = large, aes(cx, cy-.16, label = share, colour = tone), fontface = "bold", size = 5.05) +
    # Give a few examples of other groceries without listing every item.
    annotate("text", x = 4.70, y = 4.29, colour = muted, size = 3.92, lineheight = 1.10,
             label = "Includes white bread, cheese,\ncoffee and frozen pizza") +
    geom_segment(data = small, aes(cx, cy, xend = end, yend = ty), colour = "#859DA6", linewidth = .34) +
    geom_point(data = small, aes(cx, cy, colour = tone), size = 1.25) +
    geom_text(data = small, aes(tx, ty+.15, label = title), colour = ink, size = 4.01) +
    geom_text(data = small, aes(tx, ty-.17, label = share, colour = tone), fontface = "bold", size = 4.42) +

    annotate("text", x = 9.40, y = 7.01, label = "GROCERY GROUP", hjust = 0,
             colour = muted, fontface = "bold", size = 3.6) +
    annotate("text", x = c(13.95, 15.56), y = 7.01, label = c("BEFORE", "ATT (pp)"), hjust = 1,
             colour = muted, fontface = "bold", size = 3.6) +
    annotate("segment", x = 9.40, xend = 15.56, y = 6.80, yend = 6.80, colour = ink, linewidth = .35) +
    geom_segment(data = d, aes(y = row-.296, yend = row-.296), x = 9.40, xend = 15.56,
                 colour = "#DCE4E6", linewidth = .26) +
    geom_text(data = d, aes(y = row, label = name), x = 9.40, hjust = 0, colour = ink, size = 4.04) +
    geom_text(data = d, aes(y = row, label = share), x = 13.95, hjust = 1, colour = ink, size = 4.04) +
    geom_text(data = d, aes(y = row, label = change, colour = tone),
              x = 15.56, hjust = 1, fontface = "bold", size = 4.30) +

    annotate("point", x = c(9.49, 12.65, 9.49, 12.65), y = c(1.61, 1.61, 1.26, 1.26),
             colour = c(green, orange, gray, "#705D51"), size = 2.7, shape = 15) +
    annotate("text", x = c(9.69, 12.85, 9.69, 12.85), y = c(1.61, 1.61, 1.26, 1.26),
             hjust = 0, size = 3.45, colour = ink,
             label = c("Toward guidance", "Away from guidance", "Uncertain direction", "Derived, no test")) +
    annotate("segment", x = .42, xend = 15.56, y = 1.00, yend = 1.00, colour = "#BECED1", linewidth = .32) +
    annotate("text", x = .42, y = .69, hjust = 0, size = 3.60, colour = muted,
             label = "* Sweetened snacks and drinks count only in the sweetened group. Other groceries include everything outside the seven selected groups.") +
    annotate("text", x = .42, y = .32, hjust = 0, size = 3.60, colour = muted,
             label = "ATT is the estimated change in percentage points across all shopping channels. Direction colors use unadjusted p < 0.05. Shares are rounded.") +
    coord_cartesian(xlim = c(0, 16), ylim = c(0, 9), expand = FALSE, clip = "off") +
    theme_void() + theme(plot.margin = margin(3, 3, 3, 3))
}

export("figure6_pyramid_federal", pyramid(models[1]), 14, 7.875)
export("figure6_pyramid_state", pyramid(models[2]), 14, 7.875)
