# 00_setup.R: run once after cloning (and again whenever renv.lock changes).
#
# 1. Installs the exact package versions recorded in renv.lock
# 2. Checks that the raw data files are in data/raw/
#
# Open Sequium.Rproj first, then run: source("scripts/00_setup.R")

if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv")
renv::restore(prompt = FALSE)

expected <- c("UGA-CapstoneAccounts.parquet", "UGA-CapstonePayments.parquet")
found <- file.exists(here::here("data", "raw", expected))

for (i in seq_along(expected)) {
  message(if (found[i]) "  [ok]      " else "  [MISSING] ", expected[i])
}

if (all(found)) {
  message("\nSetup complete. Load data with:\n",
          "  source(here::here('R', 'load_data.R'))\n",
          "  accounts <- read_accounts()")
} else {
  message("\nPackages installed, but data files are missing.\n",
          "Copy them into data/raw/ (see docs/data_setup.md).")
}
