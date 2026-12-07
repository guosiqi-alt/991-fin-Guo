# SNAP online purchasing and household grocery purchases

This AFRE 991 project adapts [Kuan et al. (2025)](https://doi.org/10.1002/aepp.13528) to the 2018–2021 NielsenIQ Consumer Panel. The replication estimates changes in online shopping and food purchases around each state's SNAP online rollout. The extension compares the Thrifty Food Plan score with the share of grocery dollars spent on fruit, vegetables, and whole grains.

## Start here

The scripts, public policy input, food-plan targets and references are available to everyone. Running the analysis requires authorized access to the NielsenIQ household data. The three household-level RDS files and the project's estimated tables and figures are omitted from this public repository. See the [Kilts data-use policy](https://www.chicagobooth.edu/research/kilts/research-data/nielseniq/policies) and [guidance for sharing results](https://kiltsdata.chicagobooth.edu/docs/datasets/subscriptions/data-policies/publication-review/).

| Order | Script | Input and result |
|---|---|---|
| 1 | [Build the panel](1_panel/00_prepare_panel.R) | Reads the licensed 2018–2021 archives. Uses `food_rules.R`, `finish_panel.R`, `policy_constants.R` and `tfp_targets.csv`. Writes `analysis_panel_2018_2021.rds` and `food_group_dollars_2018_2021.rds` to `1_panel/data/`. |
| 2 | [Run the replication](2_replicate/02_analysis.R) | Reads the cleaned replication panel and `stay_home_state_month.csv`. Writes Tables 1 and 2 (CSV and HTML), full-precision Table 2 estimates, and two versions of Figure 1 (PNG) to `2_replicate/results/`. |
| 3 | [Prepare the extension sample](3_extension/03_prepare_extension.R) | Called by Script 4. Reads a separately prepared extension panel, joins the state policy indicator, and calculates the 2018 means and standard deviations. |
| 4 | [Run the extension](3_extension/04_analyze_extension.R) | Writes the comparison table (CSV and HTML), overall, event-month and cohort estimates, and the baseline scaling statistics to `3_extension/`. |

### Running the scripts with authorized inputs

Start R in the repository root. If starting from raw archives, first set `root` in `1_panel/00_prepare_panel.R` to the licensed archive directory. Run the following in the approved computing environment.

```r
source("1_panel/00_prepare_panel.R", chdir = TRUE)
file.copy("1_panel/data/analysis_panel_2018_2021.rds", "2_replicate", overwrite = TRUE)
source("2_replicate/02_analysis.R", chdir = TRUE)
```

If the cleaned replication panel is already available in the approved environment, place it in `2_replicate/` and run the last line. The extension additionally expects `dga_extension_panel_2018_2021.rds` in the repository root. The scripts in this repository do not build that separate input. Once it is present, run the following from the root.

```r
source("3_extension/04_analyze_extension.R")
```

## Sources and data-use instructions

- **USDA score for the replication.** Kuan et al. (2025) define the household-month score as the inverse of the sum of squared differences between actual and recommended spending shares across 24 food categories. The paper uses USDA’s 2021 Thrifty Food Plan as its benchmark. Appendix 4 of the [USDA report](references/USDA_Thrifty_Food_Plan_2021.pdf) lists market baskets by age and sex. The [USDA workbook](references/USDA_TFP_2021_Market_Basket.xlsx) contains item quantities and costs. The NielsenIQ replication reads its adapted category targets from [tfp_targets.csv](1_panel/tfp_targets.csv). [Original paper and score formula](https://doi.org/10.1002/aepp.13528) · [USDA source files](https://www.fns.usda.gov/cnpp/thrifty-food-plan-2021).
- **Dietary guidance for the extension.** The [Dietary Guidelines for Americans, 2025–2030](references/Dietary_Guidelines_2025-2030.pdf), 10th edition, were released in January 2026. They motivate the extension’s choice of food groups. The grocery spending share is a measure defined for this project. [Official guidelines page](https://odphp.health.gov/our-work/nutrition-physical-activity/dietary-guidelines/current-dietary-guidelines).
- **NielsenIQ Consumer Panel instructions.** The University of Chicago Booth Kilts Center describes the households, trips, purchases and projection factors in its [Homescan Consumer Panel guide](https://kiltsdata.chicagobooth.edu/docs/datasets/niq-homescan-panel/). See also its [instructions for accessing and unpacking the data](https://www.chicagobooth.edu/research/kilts/research-data/nielseniq/processes) and [data-use policies](https://www.chicagobooth.edu/research/kilts/research-data/nielseniq/policies).
- **State stay-at-home policy.** The state-month CSV aggregates daily observations from the [Oxford COVID-19 Government Response Tracker](https://github.com/OxCGRT/USA-covid-policy) and includes pre-pandemic months. The Oxford data are available under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
- **Article attribution.** I-Hung Kuan, Yizao Liu, Jordan W. Jones, and Pei Zhou (2025), “SNAP online purchasing and the healthfulness of food purchases,” *Applied Economic Perspectives and Policy* 47, 914–932. [Publisher and DOI](https://doi.org/10.1002/aepp.13528). The article PDF is included unchanged for noncommercial educational use under [CC BY-NC-ND 4.0](https://creativecommons.org/licenses/by-nc-nd/4.0/). The repository's MIT license applies to original project code. Third-party reference materials retain their own terms.
