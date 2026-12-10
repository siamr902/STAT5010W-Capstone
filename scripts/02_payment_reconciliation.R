# 02_payment_reconciliation.R: Phase 2: sign the payments and verify the balance chain.
#
# Purpose:
#   payment_amount is always positive; its sign depends on pay_type. Check the
#   hypothesized sign rule (docs/data_dictionary.md) against the balance chain:
#     previous balance (or account_balance for the first row)
#     + sign x payment_amount  ==  account_balance_after_payment
#
# Inputs:   data/interim/accounts_clean.parquet, data/interim/payments_clean.parquet
#           (run scripts/01_data_audit.R first)
# Outputs:  printed results only (counts). No data is written yet.
#
# Status:
#   Part 1 (below) is a PRELIMINARY check on rows whose order within the
#   account is unambiguous. Still to do (Phase 2, next semester):
#     - order same-day transactions (about 44% of rows can't be scored yet
#       because they, or the row before them, share a date on the same account)
#     - investigate the ~1% of rows that match neither sign
#     - explain the negative balance_after_payment rows
#     - write data/interim/payments_signed.parquet and adopt the rule

suppressPackageStartupMessages(library(dplyr))
source(here::here("R", "load_data.R"))

accounts <- read_clean_accounts()
payments <- read_clean_payments()
tol <- 0.005   # half a cent

# ---------------------------------------------------------------------------
# Part 1: preliminary sign-rule check
# ---------------------------------------------------------------------------
# Order each account's rows by date. The previous balance is the previous
# row's balance_after (or account_balance for the first row). A row is scored
# only if its date is unique within the account AND the previous row's date
# was unique too, so same-day ordering can't create false mismatches.
chain <- payments |>
  left_join(select(accounts, account_number, account_balance), by = "account_number") |>
  group_by(account_number) |>
  arrange(date_paid, .by_group = TRUE) |>
  mutate(same_day = duplicated(date_paid) | duplicated(date_paid, fromLast = TRUE),
         prev_bal = lag(account_balance_after_payment, default = first(account_balance)),
         prev_ok  = lag(!same_day, default = TRUE),
         delta    = account_balance_after_payment - prev_bal) |>
  ungroup()
stopifnot(nrow(chain) == nrow(payments))   # join must not add rows

scored <- filter(chain, !same_day, prev_ok)
cat("Rows scored (unambiguous order):", format(nrow(scored), big.mark = ","),
    "of", format(nrow(chain), big.mark = ","), "\n\n")

sign_check <- scored |>
  mutate(observed = case_when(
    abs(delta + payment_amount) < tol ~ "-1 (balance down)",
    abs(delta - payment_amount) < tol ~ "+1 (balance up)",
    abs(delta) < tol                  ~ "no change",
    TRUE                              ~ "neither")) |>
  count(pay_type, observed) |>
  group_by(pay_type) |>
  mutate(share = round(n / sum(n), 3)) |>
  ungroup()
print(as.data.frame(sign_check))

cat("\nRows with negative account_balance_after_payment:",
    format(sum(payments$account_balance_after_payment < -tol), big.mark = ","), "\n")
cat("  ...accounts affected:",
    format(n_distinct(payments$account_number[payments$account_balance_after_payment < -tol]), big.mark = ","), "\n")
