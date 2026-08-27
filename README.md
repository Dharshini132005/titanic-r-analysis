# Titanic Dataset — R Data Analysis (Weeks 1 & 2)

R-based data cleaning, preliminary analysis, and visualization on the Titanic
passenger dataset (891 records, publicly available), completed as part of a
data science internship.

## Week 1 — Data Cleaning and Preliminary Analysis
`week1_data_cleaning/week1_analysis.R`

- Loads and inspects the raw dataset (`dim`, `str`, `summary`)
- Diagnoses and treats missing values:
  - `Age` (19.87% missing) → median imputation
  - `Embarked` (0.22% missing) → mode imputation
  - `Cabin` (77.10% missing) → converted to binary `CabinKnown` flag
- Detects outliers in `Fare` and `Age` using the IQR method; winsorizes
  extreme `Fare` values at the 99th percentile
- Min-max normalizes `Age` and `Fare`
- Encodes categorical variables (`Sex`, `Embarked`, `Pclass`)
- Produces summary statistics, cross-tabulated survival rates, and a
  correlation matrix
- Outputs `titanic_cleaned.csv`, a fully cleaned, zero-missing-values dataset

Supporting plots: `week1_data_cleaning/plots/`

## Week 2 — Data Visualization and Insight Communication
`week2_visualization/week2_visualization.R`

Builds six `ggplot2` visualizations on the cleaned dataset:

| Chart | Type | Insight |
|---|---|---|
| Survival by Sex | Bar | Women survived at 74.2% vs. 18.9% for men |
| Survival Rate by Class | Bar | 63.0% (1st) → 47.3% (2nd) → 24.2% (3rd) |
| Age Distribution | Histogram | Right-skewed, concentrated 20–30 years |
| Age vs Fare (by Survival) | Scatter | High-fare passengers survived more often |
| Survival Rate by Age Group | Line | Children (0–10) had the highest survival rate |
| Fare by Class & Survival | Boxplot | Survivors paid more within every class |

Chart outputs: `week2_visualization/charts/`

## Requirements

```r
install.packages(c("dplyr", "tidyr", "ggplot2"))
```

## Running

```bash
cd week1_data_cleaning && Rscript week1_analysis.R
cd week2_visualization && Rscript week2_visualization.R
```

## Dataset source

Titanic passenger data, publicly available via
[datasciencedojo/datasets](https://github.com/datasciencedojo/datasets).
