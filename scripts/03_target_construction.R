# 03_target_construction.R: Phase 3: build the outcome dataset.
#
# Purpose:
#   There's no "paid" column. Build one (or several) per account, using
#   definitions agreed in docs/decisions.md:
#     - What counts as a payment (net of reversals? minimum amount?)
#     - paid_sequium vs paid_client: combined, separate, or both
#     - Time zero (likely account_date_received) and window (30/60/90 days, weekly, ...)
#     - Censoring: accounts received too recently to observe the full window
#
# Inputs:   raw accounts + data/interim/payments_signed.parquet
# Outputs:  data/processed/targets_<window>.parquet (one row per account)
#
# Don't start until the sign rule from Phase 2 is verified and the event
# definition is written up in docs/decisions.md.

source(here::here("R", "load_data.R"))

# Code goes here, added through a reviewed PR.
