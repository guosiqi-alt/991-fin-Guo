# SNAP online purchasing and the healthfulness of food purchases

AFRE 991 · Siqi Guo

This project replicates Tables 1–2 and Figure 1 of [Kuan et al. (2025)](https://doi.org/10.1002/aepp.13528) using the 2018–2021 NielsenIQ Consumer Panel. The extension compares food-plan targets and examines protein, sweetened foods and processed snacks and drinks.

## Slides

- [Project presentation](slides/991_Pre_Guo.pptx)
- [Discussion](slides/991_Discussion_Guo.pptx)

## Run on MSU HPCC

The [HPCC submission](AFRE991_HPCC_Guo/) contains the [full instructions](AFRE991_HPCC_Guo/README.Rmd), R scripts, six reference CSVs and 31 output files. The licensed NielsenIQ archives and household records are excluded. [NielsenIQ data-use policies](https://www.chicagobooth.edu/research/kilts/research-data/nielseniq/policies) and [guidance for sharing results](https://kiltsdata.chicagobooth.edu/docs/datasets/subscriptions/data-policies/publication-review/) apply.

1. Download the repository ZIP, extract it in writable HPCC scratch space and open `AFRE991_HPCC_Guo/`. This is the folder called `AFRE991_SNAP_Guo/` in the original submission instructions.
2. Start a fresh RStudio Server session with R 4.3.2 through MSU OnDemand. In [run_all.R](AFRE991_HPCC_Guo/run_all.R), set `raw_dir` on line 3 to the directory containing the five licensed `.tgz` files listed in the instructions. Save the script.
3. Click **Source** in `run_all.R`. It runs [data cleaning](AFRE991_HPCC_Guo/scripts/01_clean.R), [replication](AFRE991_HPCC_Guo/scripts/02_replication.R) and [extension](AFRE991_HPCC_Guo/scripts/03_extension.R) in order. A new run replaces the included results.

## Results

| Analysis | Tables | Figures | Detailed estimates |
| --- | --- | --- | --- |
| Replication | [Tables 1–2](AFRE991_HPCC_Guo/output/replication/tables/) | [Figure 1](AFRE991_HPCC_Guo/output/replication/figures/) | [Replication details](AFRE991_HPCC_Guo/output/replication/details/) |
| Extension | [Tables 3–4](AFRE991_HPCC_Guo/output/extension/tables/) | [Figures 2–6](AFRE991_HPCC_Guo/output/extension/figures/) | [Extension details](AFRE991_HPCC_Guo/output/extension/details/) |

## Sources and data-use instructions

- **USDA score.** The replication uses household spending targets reconstructed from the ERS Liberal Food Plan in [Volpe and Okrent (2012)](https://ers.usda.gov/sites/default/files/_laserfiche/publications/43680/33405_eib102.pdf). The extension compares these targets with the paper’s Appendix A2 shares and the [2021 Thrifty Food Plan](references/USDA_Thrifty_Food_Plan_2021.pdf) cited in the paper. The [USDA workbook](references/USDA_TFP_2021_Market_Basket.xlsx) contains costs by age and sex.
- **Dietary guidance.** The [Dietary Guidelines for Americans, 2025–2030](references/Dietary_Guidelines_2025-2030.pdf) motivate the extension’s measures of protein, likely sweetened foods and selected processed products.
- **NielsenIQ Consumer Panel instructions.** See the Kilts Center’s [Homescan Consumer Panel guide](https://kiltsdata.chicagobooth.edu/docs/datasets/niq-homescan-panel/) and [instructions for accessing the data](https://www.chicagobooth.edu/research/kilts/research-data/nielseniq/processes).
- **State stay-at-home policy.** The state-month CSV aggregates daily observations from the [Oxford COVID-19 Government Response Tracker](https://github.com/OxCGRT/USA-covid-policy) and includes pre-pandemic months. The Oxford data are available under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
- **Article attribution.** I-Hung Kuan, Yizao Liu, Jordan W. Jones, and Pei Zhou (2025), “SNAP online purchasing and the healthfulness of food purchases,” *Applied Economic Perspectives and Policy* 47, 914–932. [Publisher and DOI](https://doi.org/10.1002/aepp.13528). The article PDF is included unchanged for noncommercial educational use under [CC BY-NC-ND 4.0](https://creativecommons.org/licenses/by-nc-nd/4.0/). The repository's MIT license applies to original project code. Third-party reference materials retain their own terms.
