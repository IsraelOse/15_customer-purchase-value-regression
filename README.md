# Predicting Customer Purchase Value

A regression analysis of digital engagement and promotional response to predict customer purchase value.

## Overview

This project uses multiple regression modelling in R to predict `PurchaseAmount` from customer behavioural and demographic features. Built as an individual assignment for **DAMO 520 - Marketing Analytics** (University of Niagara Falls Canada, August 2026).

## Dataset

- **Source:** `marketing_analytics_dataset_5000` (synthetic marketing data)
- **Records:** 5,000 customers
- **Target Variable:** `PurchaseAmount`
- **Key Predictors:** `Income`, `PromoUsed`, `PagesViewed`, `WebsiteVisits`
- **Total Features:** 15 variables covering demographics, digital engagement, and promotional response

## Methodology

- Exploratory data analysis and correlation assessment
- Multiple linear regression with variable selection
- Model diagnostics (residual analysis, multicollinearity checks via VIF)
- Performance evaluation using R-squared, RMSE, and adjusted R-squared

## Files

| File | Description |
|------|-------------|
| `Purchase_Value_Regression.R` | Full R script with EDA, modelling, and diagnostics |
| `Report_Predicting_Customer_Purchase_Value.pdf` | Final analysis report with findings and recommendations |

## Tools

- **Language:** R
- **Libraries:** `ggplot2`, `dplyr`, `car`, `corrplot`
