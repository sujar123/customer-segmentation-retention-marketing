# Customer Segmentation, Retention Modeling, and Marketing Allocation

## Overview

This project analyzes household purchasing behavior using the dunnhumby Complete Journey dataset. The goal was to identify customer segments, predict whether households would return during the holdout period, and recommend a $1,000,000 marketing budget allocation.

## Report

[View the rendered HTML report](project_3_report.html)

## Methods

- Aggregated household behavior from January–September 2017
- Used October–December 2017 as the holdout period
- Created frequency, monetary value, recency, basket size, product diversity, category, department, and demographic features
- Applied standardized PCA
- Used k-means clustering with elbow and silhouette diagnostics
- Fit logistic regression to predict household retention
- Evaluated accuracy, sensitivity, specificity, PPV, ROC-AUC, and calibration

## Main Findings

Two customer segments were identified:

1. **Occasional Lower-Value Customers**
   - 1,616 households
   - 69.4% of customers
   - Lower purchase frequency and spending
   - Recommended allocation: $550,000

2. **High-Value Loyal Customers**
   - 712 households
   - 30.6% of customers
   - Higher purchase frequency, spending, product diversity, and return rate
   - Recommended allocation: $450,000

The logistic regression model achieved an ROC-AUC of approximately 0.846 on the test set.

## Files

- `project_3_analysis.R` — Complete R analysis script
- `project_3_report.qmd` — Quarto report source
- `project_3_report.html` — Rendered HTML report
- `README.md` — Project documentation

## Limitations

The analysis identifies associations rather than proving that marketing caused additional purchases. A future marketing experiment should randomly assign customers within each segment to treatment and control groups and compare incremental return rates and spending.

## Live Report

[View the live HTML report](https://sujar123.github.io/customer-segmentation-retention-marketing/project_3_report.html)
