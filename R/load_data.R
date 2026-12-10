# Load the raw Sequium data files.
#
# These functions ONLY read the files. They don't clean, filter, retype, or
# join anything. Any transformation belongs in a separate, documented step.
#
# Usage:
#   source(here::here("R", "load_data.R"))
#   accounts <- read_accounts()
#   payments <- read_payments()
#   accounts <- read_clean_accounts()   # after running scripts/01_data_audit.R

raw_data_path <- function(file) {
  path <- here::here("data", "raw", file)
  if (!file.exists(path)) {
    stop(
      "Data file not found: ", path, "\n",
      "Copy it into data/raw/ (see docs/data_setup.md).",
      call. = FALSE
    )
  }
  path
}

read_accounts <- function() {
  arrow::read_parquet(raw_data_path("UGA-CapstoneAccounts.parquet"))
}

read_payments <- function() {
  arrow::read_parquet(raw_data_path("UGA-CapstonePayments.parquet"))
}

# --- Cleaned (typed) data written by scripts/01_data_audit.R ---------------
# Same rows as raw; only storage types fixed (see R/clean_data.R).

interim_data_path <- function(file) {
  path <- here::here("data", "interim", file)
  if (!file.exists(path)) {
    stop(
      "Cleaned data not found: ", path, "\n",
      "Run scripts/01_data_audit.R first to create it.",
      call. = FALSE
    )
  }
  path
}

read_clean_accounts <- function() {
  arrow::read_parquet(interim_data_path("accounts_clean.parquet"))
}

read_clean_payments <- function() {
  arrow::read_parquet(interim_data_path("payments_clean.parquet"))
}
