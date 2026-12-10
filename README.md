# Debt collection payment outcomes: code

This repository holds the R code for a STAT 5010W project at UGA, done with an client in debt collection. The goal is to audit the supplied account and payment data and, later, to predict which accounts will make a payment.

The data are confidential and are not included. The code runs only if you have the two data files from the client.

## Layout

| Path | Contents |
|---|---|
| `R/` | Reusable functions: data loading (`load_data.R`) and type cleaning (`clean_data.R`) |
| `scripts/00_setup.R` | Restores packages with `renv` and checks that the data files are present |
| `scripts/01_data_audit.R` | Type, key, duplicate, missingness and date-ordering checks, writes cleaned data to `data/interim/` |
| `scripts/02_payment_reconciliation.R` | Preliminary check of the transaction sign rule against the running balance |
| `scripts/03_target_construction.R` | Outcome construction (next sem) |
| `scripts/04_exploratory_analysis.R` | Exploratory figures, written to `reports/figures/` |
| `scripts/05_model_comparison.R` | Model fitting and comparison (next sem) |

Some comments refer to project documents in `docs/` (data dictionary, decisions and data-quality logs). Those documents aren't published here because they describe the client's data in detail, and this is a public repository, so we left them out.
