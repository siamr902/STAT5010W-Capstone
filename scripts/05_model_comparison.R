# 05_model_comparison.R: Phase 5: train and compare models.
#
# Purpose:
#   Predict the probability that an account pays (per the target in docs/decisions.md).
#
# Plan (to refine):
#   - Split: train / validation / test (consider a time-based split on account_date_received)
#   - Baseline: logistic regression
#   - Candidates: class-weighted / penalized models, tree ensembles, ... (imbalance-aware)
#   - Metrics: PR-AUC, lift & capture in top deciles, calibration (NOT accuracy)
#   - RQ4: compare predicted scores for paid_client vs paid_sequium payers
#   - Stretch (RQ5): survival / time-to-payment model
#
# Inputs:   data/processed/
# Outputs:  reports/figures/, evaluation tables
#
# Use set.seed() for every split and model fit.

source(here::here("R", "load_data.R"))
set.seed(5010)

# Code goes here, added through a reviewed PR.
