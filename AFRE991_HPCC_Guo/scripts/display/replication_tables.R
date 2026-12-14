# 1. Table 1 reports the sample means and standard deviations -----------------
four <- function(x) sprintf("%.4f", x)
counts <- function(x) scales::comma(x, accuracy = 1)

# Stack the six outcomes and the observation count. pivot_wider() gives
# each sample two columns. names_vary keeps its mean and SD together.
table1 <- bind_rows(
  stats1 %>% transmute(position, group, Outcome = if_else(position == 3, "Number of trips share", label),
                       Mean = four(mean), SD = four(sd)),
  stats1 %>% distinct(group, observations) %>%
    transmute(position = 7L, group, Outcome = "Observations", Mean = counts(observations), SD = "")
) %>%
  arrange(position, group) %>%
  pivot_wider(names_from = group, values_from = c(Mean, SD),
              names_vary = "slowest", names_glue = "{group} {.value}") %>%
  select(-position)

write_csv(table1, "output/replication/tables/table1.csv")


# 2. Table 2 reports the replication estimates --------------------------------
# Use the unrounded p-value for the stars and round only for display.
# pivot_longer() gives each estimate and its SE separate rows. For outcome
# k, the estimate goes on row 2k − 1 and the SE on row 2k.
results2 <- rep_effects %>%
  left_join(labels, by = "outcome") %>%
  mutate(stars = case_when(p < .01 ~ "***", p < .05 ~ "**", p < .10 ~ "*", TRUE ~ ""),
         coefficient = str_c(four(estimate), stars), SE = str_c("(", four(se), ")")) %>%
  select(model, position, label, coefficient, SE) %>%
  pivot_longer(c(coefficient, SE), names_to = "stat", values_to = "value") %>%
  transmute(model, row = 2L * position - as.integer(stat == "coefficient"),
            Outcome = if_else(stat == "SE", "(SE)", label), value)

# Show the number of distinct household-months for any_online. The other
# outcomes can have fewer observations. See table2_estimates.csv for each N.
sample2 <- rep_effects %>% filter(outcome == "any_online") %>%
  transmute(model, row = 13L, Outcome = "Observations", value = counts(observations))

# Spread the two income rules across columns (2) and (3). Keep a dash
# in column (1) because the SNAP survey is unavailable.
table2 <- bind_rows(results2, sample2) %>%
  pivot_wider(names_from = model, values_from = value) %>%
  arrange(row) %>%
  transmute(Outcome, "(1) Main model" = if_else(Outcome == "(SE)", "", "—"),
            "(2) Below 130% FPL" = g_low130, "(3) State income proxy" = g_state_income)

write_csv(table2, "output/replication/tables/table2.csv")


# 3. Put the two tables in the layout of the published paper ------------------
headings <- c("Online grocery shopping", "Healthfulness of food-at-home purchases")
title1 <- "Summary statistics."
title2 <- "Estimated average treatment effects of SNAP OPP on key dependent variables with robustness checks."
source_note <- "NielsenIQ Consumer Panel, 2018–2021. Replication of Kuan, Liu, Jones and Zhou (2025). Estimated household targets use Volpe and Okrent (2012), Tables A.1 and A.2, Liberal Food Plan. This reconstruction is inferred from Appendix A2."

# colspan lets each sample heading sit over its mean and SD.
header_row <- function(text, span = rep(1L, length(text))) {
  cells <- str_c("<th colspan='", span, "'>", htmltools::htmlEscape(text), "</th>")
  str_c("<tr>", str_flatten(cells), "</tr>")
}

# Build the HTML table from the same values as the CSV. map_chr() makes
# one line of HTML per row. Insert the shopping and health headings when
# the row number matches sections.
save_table <- function(tab, number, title, header, sections, notes) {
  rows <- map_chr(seq_len(nrow(tab)), function(i) {
    section <- ""
    if (i %in% sections) {
      section <- str_glue("<tr class='section'><th colspan='{ncol(tab)}'>{headings[match(i, sections)]}</th></tr>")
    }
    label <- tab[[1]][i]
    style <- case_when(label == "(SE)" ~ "se", i == nrow(tab) ~ "total", TRUE ~ "estimate")
    if (label == "(SE)") label <- ""
    # The first column holds the row label. Format the remaining entries
    # as data cells and combine them into one row.
    values <- map_chr(tab[-1], ~ .x[i])
    cells <- str_flatten(str_c("<td>", htmltools::htmlEscape(values), "</td>"))
    str_glue("{section}<tr class='{style}'><th scope='row'>{label}</th>{cells}</tr>")
  })

  css <- "
  body{margin:3rem auto;max-width:66rem;padding:0 1.6rem;color:#172c3a;font:17px/1.45 Georgia,serif}
  h1{font-size:1.42rem;line-height:1.3;margin:0 0 1.2rem}b{color:#175f68}
  h1 b{font:700 14px Arial,sans-serif;letter-spacing:.1em;margin-right:1rem}
  main{overflow:auto}table{width:100%;border-collapse:collapse;border-block:2px solid #173645;
  font-variant-numeric:tabular-nums}th,td{padding:.34rem .6rem}thead{border-bottom:1px solid}
  thead th{vertical-align:bottom;font-weight:600}thead th:first-child,tbody th{text-align:left}
  tbody th{font-weight:400;min-width:13rem}td{white-space:nowrap;text-align:center}
  .section th{font-weight:700;color:#164d57;background:#edf4f4}
  .se>*{padding-top:0;color:#435968;font-size:.95em}.total>*{border-top:1px solid #86999e;font-weight:bold}
  aside{font-size:.93rem;margin-top:1.1rem}p{margin:.52rem 0}footer{border-top:1px solid #d5dfe0;
  padding-top:.7rem;margin-top:1rem;font:14px/1.4 Arial,sans-serif;color:#445e66}a{color:inherit}
  @page{size:landscape;margin:12mm}@media print{body{margin:0;padding:0;font-size:10pt}main{overflow:visible}
  h1{font-size:13pt}h1 b,aside,footer{font-size:9pt}th,td{padding:.15rem .3rem}table{break-inside:avoid}}"

  doc <- c("<!doctype html><html lang='en'><head><meta charset='utf-8'>",
           "<meta name='viewport' content='width=device-width,initial-scale=1'>",
           str_c("<title>Table ", number, ". ", title, "</title><style>", css, "</style></head><body>"),
           str_glue("<h1><b>TABLE {number}</b>{title}</h1>"),
           "<main><table><thead>", header, "</thead><tbody>", rows, "</tbody></table></main>",
           "<aside>", str_c("<p>", htmltools::htmlEscape(notes), "</p>"), "</aside>",
           str_c("<footer>", source_note, " <a href='https://doi.org/10.1002/aepp.13528'>Original article</a></footer>"),
           "</body></html>")
  write_lines(doc, str_c("output/replication/tables/table", number, ".html"))
}

# Each call to save_table() takes the headings and notes for that table.
# The two sets of headers reflect the different column layouts.
header1 <- c(header_row(c("", groups), c(1, 2, 2, 2)),
             header_row(c("", rep(c("Mean", "Std. dev."), 3))))
notes1 <- c(
  "The sample covers months −6 through +20 around each state’s rollout, within 2018–2021. Online measures are proportions. Scores cover the entire monthly grocery basket, including in-store purchases.",
  "Income groups use 2018 income reported in 2020 and 2018 household size. FPL denotes the federal poverty level. The full sample also includes households whose income group is unknown.",
  "Observations count household-months. Each mean and standard deviation uses available values for that outcome. Higher scores indicate closer alignment with the corresponding spending targets."
)
save_table(table1, 1, title1, header1, c(1, 4), notes1)

header2 <- c(header_row(c("", "Main model", "Income-based treatment groups"), c(1, 1, 2)),
             header_row(c("", "", "Low-income (<130% FPL)", "SNAP-eligible (state income proxy)")),
             header_row(c("Dependent variable", "(1)", "(2)", "(3)")))
notes2 <- c(
  "Column (1) requires self-reported SNAP receipt, unavailable in these Nielsen files. Columns (2) and (3) use income-based eligibility proxies. Column (3) omits New York and Maine because a single state cutoff was unavailable.",
  "Controls include households at or above the cutoff and households in states that launched after 2021. Each comparison uses the same households on both dates and adjusts for state stay-at-home orders. The first three effects are in proportion units.",
  "Parentheses show state-clustered standard errors from 1,999 multiplier draws. Two-sided tests use * p < 0.10, ** p < 0.05 and *** p < 0.01.",
  "Observations count distinct household-months in the baseline and post-rollout comparisons for online shopping propensity. Sample sizes vary by outcome and are reported in output/replication/details/table2_estimates.csv."
)
save_table(table2, 2, title2, header2, c(1, 7), notes2)
