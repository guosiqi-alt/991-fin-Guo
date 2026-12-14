# 1. Table 3 reports the extension outcomes and pre-rollout tests ------------
pvalue <- function(p) if_else(p < 0.001, "<0.001", sprintf("%.4f", p))
# Format the estimate and SE in the same cell. pivot_wider() puts the
# two income rules side by side. position restores the order in Table 3.
table3 <- effects %>%
  transmute(block, position, label, unit, model,
            cell = sprintf("%+.4f (%.4f)", estimate, se)) %>%
  pivot_wider(names_from = model, values_from = cell) %>%
  arrange(position) %>% select(-position)
write_csv(table3, "output/extension/tables/table3.csv")

# Keep panels A–F in the order defined in 03_extension.R.
blocks <- c(A = "Replication on the full score sample",
            B = "New measures of grocery purchasing",
            C = "Selected grocery categories",
            D = "Same months as the protein density model",
            E = "Alternative definitions and overlap",
            F = "Does rollout predict label availability?")
fmt <- function(x) formatC(x, format = "f", digits = 3, big.mark = ",")
nfmt <- function(x) formatC(x, format = "d", big.mark = ",")
# Each call formats one model and outcome for the HTML version. The CSV
# keeps just the estimate and SE.
cell <- function(d) {
  # Flag a joint pre-rollout p-value below 0.05. The Holm p-value appears
  # only for the three main outcomes.
  flagged <- d$joint_pre_p < 0.05
  tags$td(tags$strong(sprintf("%+.4f", d$estimate)),
          tags$div(class = "ci", sprintf("[%.4f, %.4f]", d$lower, d$upper)),
          tags$div(class = "sub", paste("SE", fmt(d$se), " · p",pvalue(d$p))),
          tags$div(class = if(flagged) "warn" else "sub", paste("Joint pre p", pvalue(d$joint_pre_p))),
          if(!is.na(d$holm_p)) tags$div(class = "sub", paste("Holm p", pvalue(d$holm_p))),
          tags$div(class = "sub", paste("Pre mean", fmt(d$pre_mean), " · N",nfmt(as.integer(d$observations)))))
}
# For each panel, loop over the outcomes in order. Match the rows to
# models so the federal result always appears before the state result.
section <- function(k) {
  x <- filter(effects, block == k)
  tagList(tags$tr(tags$th(colspan = 3, class = "band", paste(k, blocks[[k]], sep = "   /   "))),
          map(unique(x$outcome), function(v) {
            d <- filter(x, outcome == v) %>% arrange(match(model, models))
            tags$tr(tags$td(tags$b(d$label[1]), tags$div(class = "sub", d$unit[1])),
                    cell(d[1,]), cell(d[2,]))
          }))
}
# Read the style sheet once. page() puts the styles, heading and table
# in the same HTML file, so it can open on its own.
css <- paste(readLines("scripts/display/tables.css", warn = FALSE), collapse = "\n")
page <- function(title, ...) {
  tags$html(lang = "en", tags$head(tags$meta(charset = "utf-8"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$title(title), tags$style(HTML(css))),
    tags$body(tags$div(class = "kicker", "SNAP Online Purchasing Pilot  /  NielsenIQ 2018–2021"),
              tags$h1(title), ...))
}

table_doc <- page("Table 3. Estimated effects on grocery purchases",
  tags$p("Estimated average effects for households classified as potentially eligible by income. Brackets give 95% confidence intervals. N counts distinct household-months used in post-rollout comparisons, including the baseline."),
  tags$p("Both columns use income proxies. The state model excludes Maine and New York. A share effect of +0.10 pp is equivalent to ten cents per $100 of grocery spending."),
  tags$table(tags$thead(tags$tr(tags$th("Outcome"), tags$th("Federal 130% cutoff"), tags$th("State income cutoff"))),
             tags$tbody(map(names(blocks), section))),
  tags$h2("How to interpret the checks"),
  tags$p("Panel B uses all scoreable months for expenditure shares. Protein and the index require at least half of spending linked to usable nutrient labels. Panel D holds that restricted sample fixed. Label coverage is an outcome in panel F because selection could change after rollout."),
  tags$p("Pre mean averages observed treated household-months from −6 to −1. The joint test examines five adjacent pre-rollout changes. Orange text marks p below 0.05. The test cannot establish parallel trends. Holm p adjusts the three component tests separately within each column."),
  tags$p("All spending shares use the full grocery denominator. The food indicators are selective proxies. The exploratory index averages three signed z scores using the 2018 reference. It is an original measure of purchases."),
  tags$p("State-level multiplier bootstrap with 1,999 draws. Sparse cohorts and the number of outcomes warrant caution. "))
save_html(table_doc, "output/extension/tables/table3.html", background = "transparent")


# 2. Table 4 separates the target and sample comparisons ---------------------
# Panel A selects the healthy subscore from the three target comparisons.
# Panel B uses the index variants in contrast. recode() gives each
# specification a row label without changing its estimate.
sensitivity <- comparison %>%
  filter(outcome == "healthy_score") %>%
  mutate(spec = recode(target, "ERS Liberal by household" = "ERS household targets",
                       "A2 average for everyone" = "Common Appendix A2 targets",
                       "2021 TFP by household" = "2021 Thrifty Food Plan"),
         panel = "A. Healthy subscore")

indices <- contrast %>%
  mutate(spec = recode(outcome, food_index = "Spending index, full sample",
           food_fixed = "Spending index, matched sample",
           food_rebased = "Spending index, matched sample and scale",
           dga_index = "Protein density index, matched sample",
           density_minus_food = "Paired difference on the matched scale",
           food_no_overlap = "Spending index, shared items counted once"),
         panel = "B. Extension indices")

# Stack the two sets of rows before spreading the cutoffs into columns.
# Use the same formatted values in the CSV and the HTML table.
table4 <- bind_rows(sensitivity, indices) %>%
  transmute(panel, spec, model, value = sprintf("%+.4f (%.4f)", estimate, se)) %>%
  pivot_wider(names_from = model, values_from = value)
write_csv(table4, "output/extension/tables/table4.csv")
# Insert the panel name once, followed by the estimates for that panel.
groups4 <- map(unique(table4$panel), function(k) {
  x <- filter(table4, panel == k)
  tagList(tags$tr(tags$th(colspan = 3, class = "band", k)),
          pmap(select(x, -panel), function(spec, g_low130, g_state_income) {
            tags$tr(tags$td(spec), tags$td(g_low130), tags$td(g_state_income))
          }))
})
sensitivity_page <- page("Table 4. Alternative targets and index definitions",
  tags$p("Estimates with state-clustered standard errors in parentheses. Each column uses an income proxy for SNAP eligibility."),
  tags$table(tags$thead(tags$tr(tags$th("Specification"), tags$th("Federal 130% cutoff"),
                                tags$th("State income cutoff"))), tags$tbody(groups4)),
  tags$p("Panel A holds purchases and households fixed and changes the recommended spending shares."),
  tags$p("Panel B averages three standardized components using 2018 as the reference year. Matched months have usable labels for at least half of grocery dollars. Row 2 retains the full-sample scale. Rows 3 and 4 use the matched sample to standardize each component."),
  tags$p("The paired difference subtracts row 3 from row 4. The last row counts products flagged by both spending rules only in the sweetened category, using the full sample."),
  tags$p("NielsenIQ Consumer Panel, 2018–2021."))
save_html(sensitivity_page, "output/extension/tables/table4.html", background = "transparent")
