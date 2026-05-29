# STP 420 Project 1

## Overview

This project analyzes homeowner insurance claims in Arizona (AZ) and California (CA). The analysis compares claim frequency, claim severity, peril-specific losses, and unusual claims to support the written project summary.

## Files

- `homeowners_claims_5000_simdata.csv` - Insurance claims dataset
- `project1_analysis.R` - Main analysis script
- `README.md` - Project instructions

## Requirements

Install required packages:

```r
install.packages(c("dplyr", "ggplot2"))
```

## Running the Project

1. Open `PJ01.Rproj` in RStudio.
2. Open `project1_analysis.R`.
3. Run the script from top to bottom.

Or run:

```r
source("project1_analysis.R")
```

## Main Outputs

| Object | Purpose |
|----------|----------|
| `state_summary` | Compare AZ and CA overall |
| `peril_summary` | Compare losses by state and peril |
| `peril_loss_share` | Identify which perils drive losses |
| `outliers` | View unusual claims |
| `outlier_summary` | Summarize unusual claims by state/peril |
| `top_10_claims` | Largest claims in the dataset |

## Recommended Report Workflow

1. Review `state_summary` to compare Arizona and California.
2. Review `peril_summary` and `peril_loss_share` to identify the most significant perils.
3. Review `outlier_summary` and `top_10_claims` to discuss unusual claims and risk concentrations.
4. Use the generated plots to support your conclusions.
5. Reference mean, median, variance, and maximum loss values in the written report.