# Data Analysis in R

Statistical data analysis projects completed for the **Data Analysis** course (KTU, 2026).
The work covers the full statistical toolkit: descriptive statistics and hypothesis testing,
analysis of variance, linear and quantile regression, and a final project that models heart
disease risk with logistic regression.

![R](https://img.shields.io/badge/R-4.6-276DC3?logo=r&logoColor=white)
![Statistics](https://img.shields.io/badge/focus-statistical%20inference-informational)

## Projects

| # | Project | Methods | Main packages |
|---|---------|---------|---------------|
| 01 | [Descriptive statistics & hypothesis testing](01-descriptive-statistics-hypothesis-testing) | Descriptive statistics, confidence intervals, normality tests, one- and two-sample t / Wilcoxon tests, F-test | `haven`, `e1071` |
| 02 | [ANOVA](02-anova) | One-way, two-way (Type III) and repeated-measures ANOVA, post-hoc tests, assumption checks | `rstatix`, `car`, `multcompView`, `ggplot2` |
| 03 | [Regression analysis](03-regression-analysis) | Correlation, linearising transformations, simple & multiple regression, diagnostics, quantile regression | `car`, `lmtest`, `sandwich`, `quantreg`, `rqPen` |
| 04 | [Heart disease risk: logistic regression](04-heart-disease-logistic-regression) | Chi-square & Cramér's V, logistic regression, model selection, ROC / AUC, cross-validation | report (PDF) |

### 01 · Descriptive statistics & hypothesis testing
Analysis of test scores and property sales data: summary statistics, skewness and kurtosis,
histograms and box plots, confidence intervals for the mean and variance, Shapiro–Wilk normality
tests, one-sample and paired tests, and a comparison of two independent samples
(F-test for variances followed by Welch's t-test).

### 02 · ANOVA
- **One-way ANOVA** – does energy level depend on diet type? Levene / Bartlett tests, Welch ANOVA, Tukey HSD with compact letter display.
- **Two-way ANOVA** – debt-to-equity ratio by credit rating and tax regime, including the interaction (Type III sums of squares, Games–Howell post-hoc).
- **Repeated-measures ANOVA** – recycled metal by sorting method within subjects (Mauchly's sphericity test, Greenhouse–Geisser correction, Holm-adjusted pairwise tests).

### 03 · Regression analysis
Correlation analysis and linearising transformations, simple linear regression with confidence and
prediction bands, a multiple regression on economic data (multicollinearity, outliers and influential
points, Ramsey RESET, heteroskedasticity tests and robust standard errors) and quantile regression
on business data.

### 04 · Heart disease risk: logistic regression (team project)
Final project on the Cleveland heart disease data (282 patients). Associations between categorical
risk factors were tested with chi-square tests and Cramér's V, and a logistic regression model was
built with stepwise AIC and likelihood-ratio selection.

**Results:** the final six-predictor model (chest pain type, ST depression, sex, maximum heart rate,
cholesterol, resting blood pressure) classifies **82.7 %** of patients correctly
(55.4 % for the null model), with **AUC = 0.915**. 10-fold cross-validation gives
79.9 % accuracy and AUC = 0.903, so the model generalises to new patients.

<img src="images/heart_disease_roc_curve.png" alt="ROC curve and classification metrics by threshold" width="760">

📄 [Full report (PDF, in Lithuanian)](04-heart-disease-logistic-regression/heart_disease_logistic_regression_report.pdf)
· Authors: Mykolas Logminas and Šarūnas Štikonas.

## How to run

1. Install [R](https://cran.r-project.org/) (4.3 or newer; developed with 4.6) and optionally RStudio.
2. Install the packages:
   ```r
   install.packages(c("haven", "e1071", "readr", "dplyr", "ggplot2", "multcompView",
                      "rstatix", "car", "psych", "lmtest", "sandwich", "quantreg", "rqPen"))
   ```
3. Set the working directory to a project folder (each script reads its data files from its own folder) and run the script.

## Repository structure

```
data-analysis/
├── 01-descriptive-statistics-hypothesis-testing/   # R script + .sas7bdat / .csv data
├── 02-anova/                                       # R script + 3 CSV datasets
├── 03-regression-analysis/                         # R script + .dat / .sas7bdat / .csv data
├── 04-heart-disease-logistic-regression/           # project report (PDF)
└── images/
```

> Code comments and the report are written in Lithuanian.

## Data

Lab datasets were provided by the course for teaching purposes. The heart disease project uses the
[UCI Cleveland Heart Disease](https://archive.ics.uci.edu/dataset/45/heart+disease) dataset.

## License

Code is released under the [MIT License](LICENSE). Datasets remain the property of their original owners.

---
**Author:** Mykolas Logminas · [GitHub](https://github.com/MykolasL)
