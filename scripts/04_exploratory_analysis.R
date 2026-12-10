# 04_exploratory_analysis.R: Phase 4: EDA figures for the report.
#
# Purpose:
#   Descriptive figures of the cleaned data. All aggregates; no row-level data.
#
# Inputs:   data/interim/accounts_clean.parquet, data/interim/payments_clean.parquet
#           (run scripts/01_data_audit.R first)
# Outputs:  reports/figures/fig*.png
#
# The "paid" flag here is PRELIMINARY (any paid_sequium or paid_client row,
# not netted for reversals). The real outcome is built in Phase 3 once the
# sign rule and event definition are decided (docs/decisions.md).
#
# Adapted from notebooks/Will/01_eda_figures.R. That notebook writes to the
# same filenames, so treat this script as the source of the report figures.

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(scales)
})
source(here::here("R", "load_data.R"))

accounts <- read_clean_accounts()
payments <- read_clean_payments()

fig_dir <- here::here("reports", "figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

main   <- "#1F4E79"
accent <- "#D1495B"

theme_set(
  theme_minimal(base_size = 14) +
    theme(plot.title = element_text(face = "bold"),
          plot.title.position = "plot",
          plot.caption = element_text(hjust = 0, color = "grey35"),
          panel.grid.minor = element_blank())
)

save_fig <- function(p, name, w = 10, h = 6) {
  ggsave(file.path(fig_dir, paste0(name, ".png")), p,
         width = w, height = h, dpi = 300, bg = "white")
}

pay_start <- min(payments$date_paid)
pay_end   <- max(payments$date_paid)
paid_types <- c("paid_sequium", "paid_client")

# --- Preliminary account-level activity ------------------------------------
activity <- payments |>
  group_by(account_number) |>
  summarise(has_paid_txn = any(pay_type %in% paid_types),
            n_paid = sum(pay_type %in% paid_types),
            n_reversed = sum(pay_type %in% c("paid_sequium_reversal", "paid_client_reversal")),
            .groups = "drop")

act_levels <- c("No payment records",
                "Only adjustments / reversals / refunds",
                "Has a paid_sequium or paid_client payment")

acct_act <- accounts |>
  left_join(activity, by = "account_number") |>
  mutate(activity = factor(case_when(
           is.na(has_paid_txn) ~ act_levels[1],
           has_paid_txn        ~ act_levels[3],
           TRUE                ~ act_levels[2]), levels = act_levels),
         paid_any = activity == act_levels[3])
stopifnot(nrow(acct_act) == nrow(accounts))   # join must not add rows

n_fully_reversed <- sum(acct_act$n_paid > 0 & acct_act$n_reversed >= acct_act$n_paid, na.rm = TRUE)
reversal_note <- paste0("Preliminary: not netted for reversals (", comma(n_fully_reversed),
                        " counted payers have as many reversals as payments).")

# --- Fig 1: How many accounts actually pay? --------------------------------
p1 <- acct_act |>
  count(activity) |>
  mutate(share = n / sum(n)) |>
  ggplot(aes(activity, share)) +
  geom_col(fill = main, width = 0.6) +
  geom_text(aes(label = paste0(percent(share, accuracy = 0.1), "\n(", comma(n), ")")),
            vjust = -0.3, size = 4.5, lineheight = 0.9) +
  scale_x_discrete(labels = label_wrap(22)) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.18))) +
  labs(title = "Most accounts never show a payment",
       subtitle = "Share of accounts by payment activity",
       caption = reversal_note,
       x = NULL, y = "Share of accounts")
save_fig(p1, "fig1_payment_activity")

# --- Fig 2: What's in the payments table? ----------------------------------
p2 <- payments |>
  count(pay_type) |>
  mutate(pay_type = reorder(pay_type, n)) |>
  ggplot(aes(n, pay_type)) +
  geom_col(fill = main) +
  geom_text(aes(label = comma(n)), hjust = -0.1, size = 4.5) +
  scale_x_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Payment transactions by type",
       subtitle = paste0(comma(nrow(payments)), " rows; amounts are stored as positive, sign depends on type"),
       x = "Transactions", y = NULL)
save_fig(p2, "fig2_pay_types")

# --- Fig 3: Balance distribution (linear, cut at the 99th percentile) ------
bal_med  <- median(accounts$account_balance)
bal_p99  <- quantile(accounts$account_balance, 0.99)
n_beyond <- sum(accounts$account_balance > bal_p99)

p3 <- ggplot(accounts, aes(account_balance)) +
  geom_histogram(binwidth = 25, boundary = 0, fill = main, color = "white") +
  geom_vline(xintercept = bal_med, linetype = "dashed", color = accent, linewidth = 1) +
  annotate("text", x = bal_med, y = Inf, hjust = -0.1, vjust = 2, color = accent,
           label = paste("Median:", dollar(bal_med)), size = 5) +
  coord_cartesian(xlim = c(0, bal_p99)) +
  scale_x_continuous(labels = dollar) +
  scale_y_continuous(labels = comma) +
  labs(title = "Most balances are small, with a long right tail",
       subtitle = "Balance when received by Sequium",
       caption = paste0("Axis cut at the 99th percentile (", dollar(bal_p99), "); ",
                        comma(n_beyond), " accounts above it not shown, max ",
                        dollar(max(accounts$account_balance)), "."),
       x = "Account balance", y = "Accounts")
save_fig(p3, "fig3.5_balance_distribution_linear")   # filename kept for report links

# --- Fig 4: When were accounts received vs. when we see payments? ----------
last_recv <- max(accounts$account_date_received)
min_fu    <- as.numeric(pay_end - last_recv)
top_days  <- head(sort(table(accounts$account_date_received), decreasing = TRUE), 2)

recv <- accounts |>
  mutate(month = as.Date(format(account_date_received, "%Y-%m-01"))) |>
  count(month)

p4 <- ggplot(recv, aes(month, n)) +
  annotate("rect", xmin = last_recv, xmax = pay_end, ymin = -Inf, ymax = Inf,
           fill = "grey90") +
  annotate("text", x = last_recv + (pay_end - last_recv) / 2, y = Inf, vjust = 2,
           size = 4.5, color = "grey30",
           label = paste0("No new accounts;\npayments still observed\n(", min_fu, "+ days follow-up)")) +
  geom_col(fill = main) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.05))) +
  coord_cartesian(xlim = c(pay_start, pay_end)) +
  labs(title = paste0("Every account has at least ", min_fu, " days of payment follow-up"),
       subtitle = paste0("Accounts received per month; payments observed ",
                         format(pay_start, "%b %Y"), " to ", format(pay_end, "%b %Y")),
       caption = paste0("February 2026 spike: ", comma(top_days[[1]]), " accounts on ",
                        format(as.Date(names(top_days)[1]), "%b %d"), " and ",
                        comma(top_days[[2]]), " on ", format(as.Date(names(top_days)[2]), "%b %d"),
                        " (likely bulk placements)."),
       x = NULL, y = "Accounts received")
save_fig(p4, "fig4_received_vs_payment_window")

# --- Fig 5: Account creation dates -----------------------------------------
n_jan1 <- sum(format(accounts$account_date_created, "%m-%d") == "01-01")

yr <- accounts |>
  mutate(year = as.integer(format(account_date_created, "%Y"))) |>
  count(year)

p5 <- ggplot(yr, aes(year, n)) +
  geom_col(fill = main) +
  scale_y_log10(labels = comma) +
  labs(title = "Account creation dates span six decades",
       subtitle = "Accounts by year the client created the account (log scale)",
       caption = paste0(comma(n_jan1), " accounts (", percent(n_jan1 / nrow(accounts), accuracy = 0.1),
                        ") have a creation date of January 1, likely a placeholder; see the data quality log."),
       x = "Year created", y = "Accounts")
save_fig(p5, "fig5_creation_year")

# --- Fig 6: How fast do paying accounts pay? (informs the window choice) ---
first_pay <- payments |>
  filter(pay_type %in% paid_types) |>
  inner_join(select(accounts, account_number, account_date_received), by = "account_number") |>
  mutate(days = as.numeric(date_paid - account_date_received)) |>
  group_by(account_number) |>
  summarise(days_to_first = min(days), .groups = "drop")

n_neg  <- sum(first_pay$days_to_first < 0)
n_late <- sum(first_pay$days_to_first > 180)
share_120 <- mean(first_pay$days_to_first >= 0 & first_pay$days_to_first <= 120)

p6 <- first_pay |>
  filter(days_to_first >= 0, days_to_first <= 180) |>
  ggplot(aes(days_to_first)) +
  geom_vline(xintercept = c(30, 60, 90), linetype = "dashed", color = "grey60") +
  geom_vline(xintercept = 120, linetype = "dashed", color = accent, linewidth = 1) +
  stat_ecdf(linewidth = 1.3, color = main, pad = FALSE) +
  scale_y_continuous(labels = percent) +
  scale_x_continuous(breaks = seq(0, 180, 30), limits = c(0, 180)) +
  labs(title = paste0(percent(share_120, accuracy = 1), " of first payments arrive within 120 days"),
       subtitle = "Cumulative share of paying accounts by days from receipt to first payment",
       caption = paste0("Paying = any paid_sequium or paid_client row.
Not shown: ", comma(n_neg),
                        " accounts whose first payment predates receipt and ", comma(n_late),
                        " first paying after 180 days."),
       x = "Days since account received", y = "Share of paying accounts")
save_fig(p6, "fig6_time_to_first_payment")

# --- Fig 7: Does balance relate to paying? (preliminary) -------------------
overall <- mean(acct_act$paid_any)

p7_df <- acct_act |>
  mutate(bucket = cut(account_balance,
                      breaks = c(0, 100, 250, 500, 1000, Inf),
                      labels = c("<$100", "$100-250", "$250-500", "$500-1k", "$1k+"),
                      right = FALSE)) |>
  group_by(bucket) |>
  summarise(n = n(), rate = mean(paid_any), .groups = "drop") |>
  mutate(label_x = factor(paste0(bucket, "\n(n = ", comma(n), ")"),
                          levels = paste0(bucket, "\n(n = ", comma(n), ")")))
stopifnot(sum(p7_df$n) == nrow(accounts), !anyNA(p7_df$bucket))

p7 <- ggplot(p7_df, aes(label_x, rate)) +
  geom_col(fill = main, width = 0.6) +
  geom_hline(yintercept = overall, linetype = "dashed", color = accent, linewidth = 1) +
  annotate("text", x = Inf, y = overall, hjust = 1.05, vjust = -0.6, color = accent,
           size = 4.5, label = paste("Overall:", percent(overall, accuracy = 0.1))) +
  geom_text(aes(label = percent(rate, accuracy = 0.1)), vjust = -0.4, size = 5) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Smaller balances are far more likely to see a payment",
       subtitle = "Share of accounts with any paid_sequium / paid_client payment",
       caption = reversal_note,
       x = "Account balance when received", y = "Share with a payment")
save_fig(p7, "fig7_payment_rate_by_balance")

# --- Numbers for the report text --------------------------------------------
cat("Preliminary payment rate:", percent(overall, accuracy = 0.1), "\n")
print(table(acct_act$activity))
cat("First payments within 120 days:", percent(share_120, accuracy = 0.1), "\n")

# --- Candidate event windows (docs/decisions.md D-005) ----------------------
# Event = first paid_sequium / paid_client payment within [0, w] days of receipt.
first_ch <- payments |>
  filter(pay_type %in% paid_types) |>
  inner_join(select(accounts, account_number, account_date_received), by = "account_number") |>
  mutate(days = as.numeric(date_paid - account_date_received)) |>
  group_by(account_number) |>
  slice_min(days, n = 1, with_ties = FALSE) |>
  ungroup()

windows <- c(7, 14, 30, 60, 90, 120)
print(data.frame(
  window_days = windows,
  event_rate_all_accounts = sapply(windows, \(w) round(sum(first_ch$days >= 0 & first_ch$days <= w) / nrow(accounts), 4)),
  share_of_payers = sapply(windows, \(w) round(mean(first_ch$days >= 0 & first_ch$days <= w), 3))
))

cat("\nChannel of first payment by days since receipt (row shares):\n")
print(round(prop.table(table(cut(first_ch$days, c(-Inf, -1, 7, 30, 60, 90, 120, Inf)),
                             first_ch$pay_type), 1), 3))

cat("\nFirst payments by day since receipt (days 0-21):\n")
print(table(factor(first_ch$days[first_ch$days >= 0 & first_ch$days <= 21], levels = 0:21)))
