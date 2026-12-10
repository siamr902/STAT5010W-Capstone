# 01_data_audit.R: Phase 1: understand both tables, then write typed copies.
#
# Purpose:
#   Describe the raw data as it actually is (not as the dictionary says),
#   fix storage types with R/clean_data.R, and save cleaned copies.
#   Nothing is dropped or corrected: problems are counted and printed here,
#   and logged in docs/data_quality_log.md.
#
# Inputs:   data/raw/UGA-CapstoneAccounts.parquet, data/raw/UGA-CapstonePayments.parquet
# Outputs:  data/interim/accounts_clean.parquet  (same rows, fixed types)
#           data/interim/payments_clean.parquet  (same rows, fixed types,
#                                                 + is_duplicate_copy flag)
#           Printed audit results (counts only; no row-level data)
#
# Adapted from notebooks/Will/01_audit.R.
# Run from a fresh session: source("scripts/01_data_audit.R")

suppressPackageStartupMessages(library(dplyr))
source(here::here("R", "load_data.R"))
source(here::here("R", "clean_data.R"))

section <- function(title) cat("\n==== ", title, " ", strrep("=", max(0, 60 - nchar(title))), "\n", sep = "")
report  <- function(label, value) cat(sprintf("  %-58s %s\n", label, format(value, big.mark = ",")))

raw_accounts <- read_accounts()
raw_payments <- read_payments()

# ---------------------------------------------------------------------------
section("1. Shape and storage types (raw)")
report("accounts rows x cols", paste(dim(raw_accounts), collapse = " x "))
report("payments rows x cols", paste(dim(raw_payments), collapse = " x "))
print(sapply(raw_accounts, \(x) class(x)[1]))
print(sapply(raw_payments, \(x) class(x)[1]))
# Expected from the dictionary vs. found:
#   account_date_disconnected is TEXT ("M/D/YYYY 12:00:00 AM"); other dates are Date
#   payment_amount and account_debt_due_as_of_chargeoff_date are TEXT, not numeric
#   account_number is character in accounts, integer in payments
#   account_number_of_debts is a TEXT category, not a count

# ---------------------------------------------------------------------------
section("2. Keys, orphans, duplicates")
report("account_number unique in accounts", !anyDuplicated(raw_accounts$account_number))
report("fully duplicated account rows", sum(duplicated(raw_accounts)))
pay_ids <- as.character(raw_payments$account_number)
report("orphan payments (account not in accounts)", sum(!pay_ids %in% raw_accounts$account_number))
report("accounts with no payment rows", sum(!raw_accounts$account_number %in% pay_ids))
report("exact duplicate payment rows (extra copies)", sum(duplicated(raw_payments)))
report("  ...pay_type of those copies", paste(names(table(raw_payments$pay_type[duplicated(raw_payments)])), collapse = ", "))

# ---------------------------------------------------------------------------
section("3. Missingness (share NA, raw)")
miss <- sapply(raw_accounts, \(x) mean(is.na(x)))
print(round(miss[miss > 0], 4))
report("any NA in payments", anyNA(raw_payments))

# ---------------------------------------------------------------------------
section("4. Value checks on text / flag columns (raw)")
for (col in c("account_has_early_termination_fees", "account_has_misc_fees",
              "account_bill_service_same", "account_has_valid_email",
              "account_has_valid_ssn", "account_number_of_debts")) {
  cat("  --", col, "\n"); print(table(raw_accounts[[col]], useNA = "ifany"))
}
report("account_is_business: distinct values", paste(unique(raw_accounts$account_is_business), collapse = ", "))
zip_bad <- raw_accounts$zipcode[!grepl("^[0-9]{5}$", raw_accounts$zipcode)]
report("zipcodes that aren't 5 digits", length(zip_bad))
print(table(zip_bad))
report("account_district distinct values", n_distinct(raw_accounts$account_district))

debt_due <- suppressWarnings(as.numeric(raw_accounts$account_debt_due_as_of_chargeoff_date))
report("debt_due_as_of_chargeoff: negative values", sum(debt_due < 0, na.rm = TRUE))
report("account_balance != debt_due (> 1 cent)", sum(abs(raw_accounts$account_balance - debt_due) >= 0.01, na.rm = TRUE))
report("account_balance <= 0", sum(raw_accounts$account_balance <= 0, na.rm = TRUE))

# ---------------------------------------------------------------------------
section("5. Clean storage types (R/clean_data.R)")
accounts <- clean_accounts(raw_accounts)   # stops if any value fails to convert
payments <- clean_payments(raw_payments)
report("disconnected dates kept (raw non-NA -> parsed non-NA)",
       paste(sum(!is.na(raw_accounts$account_date_disconnected)), "->",
             sum(!is.na(accounts$account_date_disconnected))))
report("zipcode 'Unkno' recoded to NA", sum(raw_accounts$zipcode == "Unkno", na.rm = TRUE))
print(summary(payments$payment_amount))
report("payment_amount <= 0 (numeric)", sum(payments$payment_amount <= 0))

# ---------------------------------------------------------------------------
section("6. Date ranges")
date_cols <- grep("^account_date_", names(accounts), value = TRUE)
print(data.frame(
  column = date_cols,
  min    = vapply(date_cols, \(c) as.character(min(accounts[[c]], na.rm = TRUE)), ""),
  max    = vapply(date_cols, \(c) as.character(max(accounts[[c]], na.rm = TRUE)), ""),
  pct_na = vapply(date_cols, \(c) round(mean(is.na(accounts[[c]])), 3), 0),
  row.names = NULL
))
report("date_paid range", paste(range(payments$date_paid), collapse = " to "))

# ---------------------------------------------------------------------------
section("7. Date ordering (violations among rows where both dates exist)")
check_order <- function(a, b) {
  both <- !is.na(accounts[[a]]) & !is.na(accounts[[b]])
  data.frame(rule = paste(a, "<=", b), n_checked = sum(both),
             n_violations = sum(accounts[[a]][both] > accounts[[b]][both]))
}
print(bind_rows(
  check_order("account_date_created",             "account_date_delinquent"),
  check_order("account_date_delinquent",          "account_date_chargeoff"),
  check_order("account_date_chargeoff",           "account_date_received"),
  check_order("account_date_created",             "account_date_received"),
  check_order("account_date_created",             "account_date_last_paid_to_client"),
  # leakage checks: 0 violations means the date is known before receipt
  check_order("account_date_last_paid_to_client", "account_date_received"),
  check_order("account_date_disconnected",        "account_date_received")
))
jan1 <- format(accounts$account_date_created, "%m-%d") == "01-01"
report("created on January 1 (placeholder?)", sum(jan1))
report("  ...expected if dates were spread evenly (~1/365)", round(nrow(accounts) / 365))

# ---------------------------------------------------------------------------
section("8. When accounts were received")
print(table(format(accounts$account_date_received, "%Y-%m")))
cat("  Busiest receipt days:\n")
print(head(sort(table(accounts$account_date_received), decreasing = TRUE), 3))

# ---------------------------------------------------------------------------
section("9. Payment timing relative to receipt")
n_before <- nrow(payments)
pj <- payments |>
  left_join(select(accounts, account_number, account_date_received), by = "account_number") |>
  mutate(days = as.numeric(date_paid - account_date_received))
stopifnot(nrow(pj) == n_before)   # join must not add rows
report("payment rows dated before receipt", sum(pj$days < 0))
report("  ...accounts affected", n_distinct(pj$account_number[pj$days < 0]))
report("  ...most days before receipt", -min(pj$days))
report("minimum follow-up: last date_paid - last received (days)",
       as.numeric(max(payments$date_paid) - max(accounts$account_date_received)))
cat("  Payment rows by days since receipt:\n")
print(table(cut(pj$days, c(-Inf, -1, 30, 60, 90, 120, 180, Inf))))
report("share of payment rows within 0-120 days", round(mean(pj$days >= 0 & pj$days <= 120), 3))

# ---------------------------------------------------------------------------
section("10. last_paid_to_client vs. paid_client transactions")
client_payers <- unique(payments$account_number[payments$pay_type == "paid_client"])
print(count(accounts,
            has_last_paid_date = !is.na(account_date_last_paid_to_client),
            has_paid_client_txn = account_number %in% client_payers))
# Accounts with no last_paid_to_client date but a paid_client transaction:
# their paid_client rows almost all come AFTER receipt, so the date column is a
# snapshot from when the account was handed to Sequium (Will's finding).
odd <- accounts$account_number[is.na(accounts$account_date_last_paid_to_client) &
                                 accounts$account_number %in% client_payers]
odd_rows <- filter(pj, account_number %in% odd, pay_type == "paid_client")
report("accounts: no last-paid date but has paid_client txn", length(odd))
report("  ...their paid_client rows after receipt / total",
       paste(sum(odd_rows$days > 0), "/", nrow(odd_rows)))

# ---------------------------------------------------------------------------
section("11. Payment amounts and reversals")
print(payments |> group_by(pay_type) |>
        summarise(n = n(), median = median(payment_amount), max = max(payment_amount), .groups = "drop"))
per_acct <- payments |> group_by(account_number) |>
  summarise(paid = sum(pay_type %in% c("paid_sequium", "paid_client")),
            reversed = sum(pay_type %in% c("paid_sequium_reversal", "paid_client_reversal")),
            .groups = "drop")
report("accounts with any paid_sequium/paid_client row", sum(per_acct$paid > 0))
report("  ...share of all accounts", round(sum(per_acct$paid > 0) / nrow(accounts), 4))
report("  ...of those, reversals >= payments", sum(per_acct$paid > 0 & per_acct$reversed >= per_acct$paid))

# ---------------------------------------------------------------------------
section("12. Write cleaned data")
dir.create(here::here("data", "interim"), showWarnings = FALSE)
stopifnot(nrow(accounts) == nrow(raw_accounts), nrow(payments) == nrow(raw_payments))
arrow::write_parquet(accounts, here::here("data", "interim", "accounts_clean.parquet"))
arrow::write_parquet(payments, here::here("data", "interim", "payments_clean.parquet"))
report("wrote data/interim/accounts_clean.parquet rows", nrow(accounts))
report("wrote data/interim/payments_clean.parquet rows", nrow(payments))
