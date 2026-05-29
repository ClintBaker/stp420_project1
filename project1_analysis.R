# Project 1: Summary of Homeowner's Insurance Data
# Purpose:
# Analyze homeowner insurance claims by state and peril type.
# This script creates the summary tables and plots needed for the one-page report.
#
# Packages used:
# - dplyr: data summaries
# - ggplot2: plots
#
# To run:
# 1. Open PJ01.Rproj in RStudio.
# 2. Make sure this .R file and the CSV are in the same project folder.
# 3. Run this script from top to bottom.

# ----------------------------
# 1. Load packages
# ----------------------------

# Run this once if needed:
# install.packages(c("dplyr", "ggplot2"))
rm(list = ls())
options(scipen = 999)

library(dplyr)
library(ggplot2)

# ----------------------------
# 2. Load data
# ----------------------------

# Use check.names = FALSE so R keeps the original column name: claim_amount ($)
claims_raw <- read.csv(
  "homeowners_claims_5000_simdata.csv",
  check.names = FALSE,
  stringsAsFactors = FALSE
)

# If your file has a slightly different name because it was downloaded more than once,
# use this instead:
# claims_raw <- read.csv(
#   "homeowners_claims_5000_simdata(1).csv",
#   check.names = FALSE,
#   stringsAsFactors = FALSE
# )

# View column names
names(claims_raw)

# ----------------------------
# 3. Clean data
# ----------------------------

# Create a clean version of the data with easier column names.
# The original amount column is named: claim_amount ($)
claims <- claims_raw %>%
  transmute(
    claim_id = claim_id,
    state = state,
    peril = peril,
    claim_date = as.Date(claim_date, format = "%m/%d/%Y"),
    claim_amount = `claim_amount ($)`
  )

# Basic checks
str(claims)
head(claims)
summary(claims)

# Check for missing values
missing_values <- colSums(is.na(claims))
missing_values

# ----------------------------
# 4. Basic claim counts
# ----------------------------

# Number of claims by state
claims_by_state <- claims %>%
  count(state, name = "number_of_claims")

claims_by_state

# Number of claims by peril
claims_by_peril <- claims %>%
  count(peril, name = "number_of_claims") %>%
  arrange(desc(number_of_claims))

claims_by_peril

# Number of claims by state and peril
claims_by_state_peril <- claims %>%
  count(state, peril, name = "number_of_claims") %>%
  arrange(state, desc(number_of_claims))

claims_by_state_peril

# ----------------------------
# 5. Summary statistics by state
# ----------------------------

state_summary <- claims %>%
  group_by(state) %>%
  summarize(
    claims = n(),
    total_loss = round(sum(claim_amount), 2),
    mean_loss = round(mean(claim_amount), 2),
    median_loss = round(median(claim_amount), 2),
    variance_loss = round(var(claim_amount), 2),
    standard_deviation = round(sd(claim_amount), 2),
    min_loss = round(min(claim_amount), 2),
    max_loss = round(max(claim_amount), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(total_loss))

state_summary

# How to interpret:
# - total_loss: total dollar impact in each state
# - mean_loss: average claim severity
# - median_loss: typical claim size
# - variance_loss / standard_deviation: volatility in claim amounts
# - max_loss: largest individual claim

# ----------------------------
# 6. Summary statistics by state and peril
# ----------------------------

peril_summary <- claims %>%
  group_by(state, peril) %>%
  summarize(
    claims = n(),
    total_loss = round(sum(claim_amount), 2),
    mean_loss = round(mean(claim_amount), 2),
    median_loss = round(median(claim_amount), 2),
    variance_loss = round(var(claim_amount), 2),
    standard_deviation = round(sd(claim_amount), 2),
    min_loss = round(min(claim_amount), 2),
    max_loss = round(max(claim_amount), 2),
    .groups = "drop"
  ) %>%
  arrange(state, desc(total_loss))

peril_summary

# This is the main table for comparing AZ and CA by peril.

# ----------------------------
# 7. Loss share by state and peril
# ----------------------------

peril_loss_share <- claims %>%
  group_by(state, peril) %>%
  summarize(
    claims = n(),
    total_loss = sum(claim_amount),
    .groups = "drop"
  ) %>%
  group_by(state) %>%
  mutate(
    state_total_loss = sum(total_loss),
    percent_of_state_loss = round(100 * total_loss / state_total_loss, 2)
  ) %>%
  ungroup() %>%
  mutate(
    total_loss = round(total_loss, 2),
    state_total_loss = round(state_total_loss, 2)
  ) %>%
  arrange(state, desc(percent_of_state_loss))

peril_loss_share

# How to interpret:
# This table shows which perils make up the largest share of total losses
# within each state.

# ----------------------------
# 8. Average severity by peril overall
# ----------------------------

average_loss_by_peril <- claims %>%
  group_by(peril) %>%
  summarize(
    claims = n(),
    total_loss = round(sum(claim_amount), 2),
    mean_loss = round(mean(claim_amount), 2),
    median_loss = round(median(claim_amount), 2),
    variance_loss = round(var(claim_amount), 2),
    max_loss = round(max(claim_amount), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_loss))

average_loss_by_peril

# ----------------------------
# 9. Identify unusual claims using the 1.5 IQR rule
# ----------------------------

Q1 <- quantile(claims$claim_amount, 0.25)
Q3 <- quantile(claims$claim_amount, 0.75)
IQR_value <- IQR(claims$claim_amount)

lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value

Q1
Q3
IQR_value
lower_bound
upper_bound

outliers <- claims %>%
  filter(claim_amount < lower_bound | claim_amount > upper_bound) %>%
  arrange(desc(claim_amount))

outliers

outlier_summary <- outliers %>%
  group_by(state, peril) %>%
  summarize(
    outlier_count = n(),
    largest_claim = round(max(claim_amount), 2),
    average_outlier_claim = round(mean(claim_amount), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(outlier_count), desc(largest_claim))

outlier_summary

# Why this matters:
# Outliers can raise the mean, increase claim volatility, affect pricing,
# and indicate concentrated tail risk.

# ----------------------------
# 10. Top 10 largest claims
# ----------------------------

top_10_claims <- claims %>%
  arrange(desc(claim_amount)) %>%
  slice_head(n = 10)

top_10_claims

# ----------------------------
# 11. Simple management takeaways from the data
# ----------------------------

# These print statements give a quick starting point for the written report.

cat("\n--- OVERALL STATE SUMMARY ---\n")
print(state_summary)

cat("\n--- PERIL SUMMARY BY STATE ---\n")
print(peril_summary)

cat("\n--- LOSS SHARE BY STATE AND PERIL ---\n")
print(peril_loss_share)

cat("\n--- OUTLIER SUMMARY ---\n")
print(outlier_summary)

cat("\n--- TOP 10 LARGEST CLAIMS ---\n")
print(top_10_claims)

# ----------------------------
# 12. Plots
# ----------------------------

# Plot 1: Claim amount distribution by state
ggplot(claims, aes(x = state, y = claim_amount)) +
  geom_boxplot() +
  labs(
    title = "Claim Amounts by State",
    x = "State",
    y = "Claim Amount ($)"
  ) +
  theme_minimal()

# Plot 2: Claim amount distribution by peril
ggplot(claims, aes(x = peril, y = claim_amount)) +
  geom_boxplot() +
  labs(
    title = "Claim Amounts by Peril",
    x = "Peril",
    y = "Claim Amount ($)"
  ) +
  theme_minimal()

# Plot 3: Claim amount distribution by state and peril
ggplot(claims, aes(x = peril, y = claim_amount, fill = state)) +
  geom_boxplot() +
  labs(
    title = "Claim Amounts by State and Peril",
    x = "Peril",
    y = "Claim Amount ($)",
    fill = "State"
  ) +
  theme_minimal()

# Plot 4: Total loss by state and peril
ggplot(peril_loss_share, aes(x = peril, y = total_loss, fill = state)) +
  geom_col(position = "dodge") +
  labs(
    title = "Total Loss by State and Peril",
    x = "Peril",
    y = "Total Loss ($)",
    fill = "State"
  ) +
  theme_minimal()

# Plot 5: Percent of state losses by peril
ggplot(peril_loss_share, aes(x = peril, y = percent_of_state_loss, fill = state)) +
  geom_col(position = "dodge") +
  labs(
    title = "Percent of State Losses by Peril",
    x = "Peril",
    y = "Percent of State Loss",
    fill = "State"
  ) +
  theme_minimal()

# ----------------------------
# 13. What to use for the report
# ----------------------------

# Use these objects:
# - state_summary: compare Arizona vs California overall
# - peril_summary: compare each peril within each state
# - peril_loss_share: explain which perils drive total losses
# - outlier_summary: discuss unusual claims and risk concentrations
# - top_10_claims: describe the largest individual losses
#
# Recommended story:
# 1. Compare overall claim volume and total losses by state.
# 2. Identify which perils are most common.
# 3. Identify which perils are most expensive.
# 4. Discuss outliers and why they matter for insurance pricing and risk.
# 5. Use mean, median, variance, and max loss to support the conclusions.