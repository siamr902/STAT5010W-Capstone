# Type cleaning for the raw Sequium tables.
#
# These functions ONLY fix storage types and explicit missing-value codes.
# They never drop, reorder, impute, correct, or sign rows. Every conversion
# is strict: if a non-missing value doesn't match the expected format, the
# function stops instead of quietly returning NA (which is how the
# account_date_disconnected column was once wiped).
#
# Data-quality problems (date-order violations, duplicates, payments before
# receipt, ...) are NOT fixed here. They're measured in
# scripts/01_data_audit.R and logged in docs/data_quality_log.md.
#
# Usage:
#   source(here::here("R", "clean_data.R"))
#   accounts <- clean_accounts(read_accounts())
#   payments <- clean_payments(read_payments())

PAY_TYPES <- c("paid_sequium", "paid_sequium_reversal", "paid_sequium_refund",
               "paid_client", "paid_client_reversal", "adj_up", "adj_down")

DEBT_LEVELS <- c("1 account", "2 accounts", "More than 2 account")

# Apply f to x and stop if any non-missing value failed to convert.
convert_strict <- function(x, f, what) {
  out <- f(x)
  bad <- !is.na(x) & is.na(out)
  if (any(bad)) {
    stop(sum(bad), " value(s) of ", what, " failed to convert (first: '",
         x[which(bad)[1]], "')", call. = FALSE)
  }
  out
}

# Stop if x contains values outside `allowed` (NA is always allowed).
check_values <- function(x, allowed, what) {
  unexpected <- setdiff(unique(x[!is.na(x)]), allowed)
  if (length(unexpected) > 0) {
    stop(what, " has unexpected value(s): ",
         paste0("'", head(unexpected, 5), "'", collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}

# "1/1/2025 12:00:00 AM" -> Date. Used for account_date_disconnected.
parse_mdy_hms_date <- function(x) {
  convert_strict(
    x,
    function(v) as.Date(as.POSIXct(v, format = "%m/%d/%Y %I:%M:%S %p", tz = "UTC")),
    "M/D/YYYY H:M:S AM/PM date"
  )
}

# "YES"/"NO" and "Y"/"N" -> TRUE/FALSE. Anything else is an error.
yes_no_to_logical <- function(x, what = "flag") {
  check_values(x, c("YES", "NO", "Y", "N"), what)
  ifelse(is.na(x), NA, x %in% c("YES", "Y"))
}

# Text category -> ordered factor. It's a category, not a count.
parse_number_of_debts <- function(x) {
  check_values(x, DEBT_LEVELS, "account_number_of_debts")
  factor(x, levels = DEBT_LEVELS, ordered = TRUE)
}

as_number <- function(x, what) {
  convert_strict(x, function(v) suppressWarnings(as.numeric(v)), what)
}

clean_accounts <- function(accounts) {
  n <- nrow(accounts)
  date_cols <- grep("^account_date_", names(accounts), value = TRUE)
  flag_cols <- c("account_has_early_termination_fees", "account_has_misc_fees",
                 "account_bill_service_same", "account_has_valid_email",
                 "account_has_valid_ssn")

  out <- accounts |>
    dplyr::mutate(
      account_date_disconnected = parse_mdy_hms_date(account_date_disconnected),
      # "Unkno" (truncated "Unknown") is an explicit missing code
      zipcode = dplyr::na_if(zipcode, "Unkno"),
      account_number_of_debts = parse_number_of_debts(account_number_of_debts),
      account_debt_due_as_of_chargeoff_date =
        as_number(account_debt_due_as_of_chargeoff_date, "account_debt_due_as_of_chargeoff_date"),
      dplyr::across(dplyr::all_of(flag_cols), \(x) yes_no_to_logical(x, dplyr::cur_column()))
    )

  stopifnot(
    nrow(out) == n,
    !anyNA(out$account_number),
    !anyDuplicated(out$account_number),
    all(vapply(out[date_cols], inherits, logical(1), what = "Date"))
  )
  out
}

clean_payments <- function(payments) {
  n <- nrow(payments)
  check_values(payments$pay_type, PAY_TYPES, "pay_type")

  out <- payments |>
    dplyr::mutate(
      # integer here, character in accounts: make the join key match
      account_number = as.character(account_number),
      payment_amount = as_number(payment_amount, "payment_amount"),
      # flags 2nd+ copies of fully identical rows; nothing is removed
      is_duplicate_copy = duplicated(payments)
    )

  stopifnot(
    nrow(out) == n,
    !anyNA(out$account_number),
    inherits(out$date_paid, "Date")
  )
  out
}
