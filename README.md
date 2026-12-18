# Aida-Statistics-For-Data-Science
Aida Dataset for Statistics For Data Science project work 
# AIDA — Statistics for Data Science

A statistical and predictive-analysis project based on the AIDA Italian company dataset. The project investigates the characteristics associated with company failure and compares probabilistic classification models.

**Technologies:** R, ggplot2, dplyr, caret, glmnet, ROCR, pROC, random forest and AdaBoost

## Project Overview

This repository documents an academic Statistics for Data Science project completed by Giovanni Scognamiglio and Martina Trigilia.

The analysis is divided into four main areas:

1. **Data preprocessing** — clean company records, derive new variables and prepare categorical and numerical attributes.
2. **Hypothesis testing** — compare active and failed companies using normality tests, z-tests, Wilcoxon tests and Bonferroni correction.
3. **Conditional probability analysis** — estimate failure probabilities by company size, age, location, legal form and ATECO sector.
4. **Predictive modeling** — compare logistic regression, penalised regression, random forest and AdaBoost.

## Research Topics

### Company status

The project creates a binary `Failed` variable:

- `0` — active companies;
- `1` — failed or dissolved companies.

The status is derived from the AIDA legal-status field.

### Derived variables

The preprocessing script creates or transforms:

| Variable | Description |
|---|---|
| `Age` | Difference between the accounting closing year and the incorporation year |
| `Size` | Logarithmic transformation of total assets |
| `Location` | Italian geographical macro-area |
| `ATECO.NAME` | Grouped ATECO industrial-sector categories |
| `Legal.form` | Cleaned and grouped legal-form categories |
| `Failed` | Binary company-failure outcome |

Company records with invalid ages, missing essential values or excluded legal statuses are removed during preprocessing.

## Statistical Analysis

### Question A — Company size and age

The code examines whether company size and age differ between active and failed firms.

Main methods:

- Kolmogorov-Smirnov test;
- Anderson-Darling test;
- Shapiro-Wilk test;
- Jarque-Bera test;
- z-test for large samples;
- Bonferroni-adjusted confidence intervals;
- stratified comparisons by legal form and ATECO category.

The project explicitly documents that the distributions of company size and age do not follow a normal distribution.

### Question B — Differences across reporting years

The analysis compares failed firms in 2014 and 2016.

Main methods:

- distribution comparisons;
- z-tests;
- Wilcoxon rank-sum tests;
- Bonferroni correction;
- comparisons by legal form and Italian geographical location.

This part evaluates whether company size and age changed over time among failed companies.

### Question C — Conditional probabilities

The project estimates the probability of failure conditional on:

- company size;
- company age;
- geographic location;
- legal form;
- ATECO sector.

Size and age are divided into categories, and binomial tests compare observed failure proportions with baseline probabilities.

### Questions D and E — Predictive classification

The `QuestionDE.R` script compares binary probabilistic classifiers:

- logistic regression;
- penalised/elastic-net logistic regression;
- random forest;
- AdaBoost.

Model evaluation includes:

- AUC-ROC;
- accuracy;
- precision;
- recall;
- F1 score;
- Brier score;
- calibration plots;
- cutoff analysis;
- repeated 10-fold cross-validation;
- confidence intervals for cross-validation AUC.

## Repository Structure

```text
Aida-Statistics-For-Data-Science/
├── Pre-Processing.R
├── QuestionA.R
├── QuestionB.R
├── QuestionC.R
├── QuestionDE.R
├── Basi/
│   └── variabili.ipynb
├── TrigiliaScognamiglio-SDSProject.md
├── TrigiliaScognamiglio-SDSProject.pdf
└── README.md
```

## Data

The scripts expect AIDA R data objects and supporting Excel data:

- `aida.RData` — initial AIDA dataset;
- `aida.Finale.RData` — preprocessed AIDA dataset;
- `Elenco-comuni-italiani.xls` — Italian municipality and geographical-region reference data.

These data files are not included in the repository. Add the authorised source files locally and verify that their column names match the scripts before running the analysis.

## Getting Started

Open the project in RStudio and set the working directory to the repository folder.

Run the scripts in this order:

```r
source("Pre-Processing.R")
source("QuestionA.R")
source("QuestionB.R")
source("QuestionC.R")
source("QuestionDE.R")
```

The scripts load and transform the AIDA data, create plots and print statistical and model-evaluation results.

## Required R Packages

The project uses packages including:

```r
ggplot2
dplyr
tidyverse
DescTools
ks
BSDA
nortest
tseries
caret
glmnet
ROCR
pROC
ROSE
randomForest
ada
car
MASS
cowplot
```

Install missing packages with:

```r
install.packages(c(
  "ggplot2", "dplyr", "DescTools", "ks", "BSDA",
  "nortest", "tseries", "caret", "glmnet", "ROCR",
  "pROC", "ROSE", "randomForest", "ada", "car", "MASS"
))
```

Some packages may require additional system dependencies.

## Reproducibility

- R scripts include random-sample generation and repeated cross-validation.
- Set explicit random seeds before rerunning stochastic analyses for fully reproducible results.
- The exact final dataset row counts are not stored in the repository and should not be presented without verification.
- The project report is available as both Markdown and PDF.

## Report

The statistical analysis and results are documented in:

- `TrigiliaScognamiglio-SDSProject.md`
- `TrigiliaScognamiglio-SDSProject.pdf`

## Authors

- Giovanni Scognamiglio
- Martina Trigilia

## License

This repository is an academic project. A license can be added if the project is intended for public reuse.
