# Heart Failure Clinical Records - Survival Analysis

A comprehensive survival analysis study of heart failure patients using clinical records data. This project was completed as part of STAT 559 - Survival Analysis at the University of Victoria.

## Overview

This repository contains a survival analysis of the Heart Failure Clinical Records dataset, which includes medical records of 299 patients who experienced heart failure. The analysis examines time-to-event data to identify risk factors associated with patient mortality.

## Dataset Description

The dataset was originally published in:
> Chicco, D., & Jurman, G. (2020). Machine learning can predict survival of patients with heart failure from serum creatinine and ejection fraction alone. *BMC Medical Informatics and Decision Making*, 20(1), 16.

### Features

| Variable | Description |
|----------|-------------|
| `age` | Age of the patient (years) |
| `anaemia` | Decrease of red blood cells or hemoglobin (0=No, 1=Yes) |
| `creatinine_phosphokinase` | Level of the CPK enzyme in the blood (mcg/L) |
| `diabetes` | If the patient has diabetes (0=No, 1=Yes) |
| `ejection_fraction` | Percentage of blood leaving the heart at each contraction (%) |
| `high_blood_pressure` | If the patient has hypertension (0=No, 1=Yes) |
| `platelets` | Platelets in the blood (kiloplatelets/mL) |
| `serum_creatinine` | Level of serum creatinine in the blood (mg/dL) |
| `serum_sodium` | Level of serum sodium in the blood (mEq/L) |
| `sex` | Gender (0=Female, 1=Male) |
| `smoking` | If the patient smokes (0=No, 1=Yes) |
| `time` | Follow-up period (days) - *Time-to-event variable* |
| `DEATH_EVENT` | If the patient died during the follow-up period (0=No, 1=Yes) - *Censoring indicator* |

## Repository Contents

- `HFCR_dataset.csv` - The heart failure clinical records dataset
- `HFCR_report.rmd` - R Markdown file containing the complete survival analysis
- `HFCR_report.pdf` - Compiled PDF report with analysis results
- `generate_plots.R` - R script for generating visualizations
- `Paper hfcr.pdf` - Reference paper for the dataset

## Analysis Methods

The survival analysis includes:

- **Descriptive Statistics**: Summary statistics for continuous and categorical variables
- **Kaplan-Meier Estimation**: Non-parametric survival curve estimation
- **Log-Rank Tests**: Comparison of survival curves across groups
- **Cox Proportional Hazards Model**: Semi-parametric regression analysis to identify risk factors
- **Model Diagnostics**: Assessment of proportional hazards assumption

## Requirements

To run the R Markdown analysis, you will need:

```r
install.packages(c("survival", "knitr", "kableExtra"))
```

## Usage

1. Clone this repository
2. Open `HFCR_report.rmd` in RStudio
3. Knit the document to generate the PDF report

## Author

**Rishabh Pabbi**
University of Victoria
STAT 559 - Survival Analysis

## License

This project is for educational purposes. The dataset is publicly available from the UCI Machine Learning Repository.

## Acknowledgments

- UCI Machine Learning Repository for hosting the dataset
- Original dataset authors: Chicco, D., & Jurman, G.
