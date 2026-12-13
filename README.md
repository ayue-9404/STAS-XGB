# STAS-XGB

## Overview

This repository contains R scripts for the development and evaluation of a serum-integrated XGBoost model for preoperative STAS risk estimation in patients with stage I lung adenocarcinoma.

## Code Files

- `10-Fold Cross-validated-ROC.R`: ROC analysis using 10-fold cross-validation.
- `1000 bootstrap-AUC-validation.R`: Bootstrap-based AUC validation.
- `1000 bootstrap-DCA.R`: Bootstrap-based decision curve analysis.
- `1000 bootstrap-calibration-curve.R.R`: Bootstrap-based calibration curve analysis.
- `COX.R`: Cox regression analysis.
- `COX+VIF.R`: Cox regression and variance inflation factor analysis.

## Requirements

The scripts were developed in R. Required R packages and software versions should be documented before reproduction. File paths and input data names may need to be adapted to the user's local environment.

## Data Availability

Patient-level clinical data are not included in this repository. Data access is subject to applicable ethical approvals and institutional policies.

## Reproducibility

These scripts document selected analyses associated with the study. Complete model reproduction requires the appropriate model object, predictor preprocessing parameters, input variable definitions, and compatible software versions.

## Intended Use

The model is intended for research on preoperative STAS risk estimation. It should not replace pathological assessment or clinical judgment.
