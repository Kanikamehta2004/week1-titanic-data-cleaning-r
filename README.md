# Week 1 Task — Data Cleaning and Preliminary Analysis with R

Data cleaning, preprocessing, and exploratory analysis of the Titanic passenger
dataset (891 records) in R, covering missing-value treatment, outlier
detection, categorical encoding, feature engineering, normalization, and
initial insights into passenger survival.

## Contents
- `Week1_Data_Cleaning_R_Report.docx` — full write-up with methodology, R code, outputs, and 10 embedded charts
- `analysis.R` — complete, reproducible R script
- `titanic.csv` — raw source dataset
- `titanic_cleaned.csv` — cleaned, encoded, feature-engineered dataset (22 columns)
- `r_output_log.txt` — captured console output from the script run
- `plots/` — all 10 generated PNG charts

## Dataset
Titanic passenger data (Data Science Dojo public dataset), chosen for its mix
of numerical and categorical variables and genuine missing data in `Age`,
`Cabin`, and `Embarked`.

## Key steps
1. Missing value assessment and treatment (median/mode imputation, `Has_Cabin` flag)
2. IQR-based outlier detection; Fare winsorized rather than deleted
3. Categorical encoding (label encoding, one-hot encoding, ordered factors)
4. Feature engineering (`FamilySize`, `IsAlone`, `Title`)
5. Min-max normalization
6. Exploratory analysis and correlation analysis with visualizations

## Key findings
Sex was the strongest predictor of survival (74.2% of women survived vs 18.9%
of men), followed by passenger class (63.0% survival in 1st class vs 24.2% in
3rd class) and fare paid (r = 0.27 with survival).

## Tools
R 4.3 (base R + `corrplot`), run via Rscript.
