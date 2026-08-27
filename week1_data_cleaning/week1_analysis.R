# ==========================================================
# Week 1 Task: Data Cleaning and Preliminary Analysis with R
# Dataset: Titanic Passenger Data (Kaggle / open dataset)
# ==========================================================

# ---- 1. Load libraries ----
library(dplyr)
library(tidyr)

# ---- 2. Load dataset ----
titanic <- read.csv("titanic.csv", stringsAsFactors = FALSE)

cat("Dimensions of raw dataset:\n")
print(dim(titanic))

cat("\nStructure of raw dataset:\n")
str(titanic)

cat("\nFirst 5 rows:\n")
print(head(titanic, 5))

# ---- 3. Initial summary ----
cat("\nSummary statistics (raw):\n")
print(summary(titanic))

# ---- 4. Check missing values ----
cat("\nMissing values per column:\n")
missing_counts <- colSums(is.na(titanic) | titanic == "")
print(missing_counts)

missing_pct <- round(100 * missing_counts / nrow(titanic), 2)
cat("\nMissing value percentage per column:\n")
print(missing_pct)

# ---- 5. Handle missing values ----

# Age: numeric, ~19-20% missing -> impute with median (robust to outliers)
median_age <- median(titanic$Age, na.rm = TRUE)
titanic$Age[is.na(titanic$Age)] <- median_age
cat("\nImputed missing Age values with median age:", median_age, "\n")

# Embarked: categorical, only 2 missing -> impute with mode
embarked_mode <- names(sort(table(titanic$Embarked[titanic$Embarked != ""]), decreasing = TRUE))[1]
titanic$Embarked[titanic$Embarked == ""] <- embarked_mode
cat("Imputed missing Embarked values with mode:", embarked_mode, "\n")

# Cabin: ~77% missing -> too sparse to impute meaningfully.
# Create a binary flag instead of dropping the column outright.
titanic$CabinKnown <- ifelse(titanic$Cabin == "" | is.na(titanic$Cabin), 0, 1)
titanic$Cabin <- NULL
cat("Converted Cabin into binary flag 'CabinKnown' due to high missingness.\n")

# Drop columns that carry no analytical value for this task
titanic$Ticket <- NULL

cat("\nMissing values after cleaning:\n")
print(colSums(is.na(titanic) | titanic == ""))

# ---- 6. Outlier detection (Fare, Age) using IQR method ----
detect_outliers <- function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR_val <- Q3 - Q1
  lower <- Q1 - 1.5 * IQR_val
  upper <- Q3 + 1.5 * IQR_val
  sum(x < lower | x > upper, na.rm = TRUE)
}

cat("\nNumber of outliers in Fare (IQR method):", detect_outliers(titanic$Fare), "\n")
cat("Number of outliers in Age (IQR method):", detect_outliers(titanic$Age), "\n")

# Cap extreme Fare outliers at the 99th percentile (winsorization)
fare_cap <- quantile(titanic$Fare, 0.99, na.rm = TRUE)
n_capped <- sum(titanic$Fare > fare_cap)
titanic$Fare[titanic$Fare > fare_cap] <- fare_cap
cat("Capped", n_capped, "extreme Fare values at the 99th percentile (", round(fare_cap,2), ")\n")

# ---- 7. Normalization: min-max scale Age and Fare into new columns ----
minmax_norm <- function(x) (x - min(x)) / (max(x) - min(x))
titanic$Age_norm  <- minmax_norm(titanic$Age)
titanic$Fare_norm <- minmax_norm(titanic$Fare)

# ---- 8. Encode categorical variables ----
# Sex -> binary
titanic$Sex_encoded <- ifelse(titanic$Sex == "male", 1, 0)

# Embarked -> one-hot encoding
titanic <- titanic %>%
  mutate(dummy = 1) %>%
  pivot_wider(names_from = Embarked, values_from = dummy, values_fill = 0,
              names_prefix = "Embarked_") %>%
  as.data.frame()

# Pclass is already ordinal/numeric (1,2,3) - kept as-is but also factor for analysis
titanic$Pclass <- factor(titanic$Pclass, levels = c(1,2,3), ordered = TRUE)

cat("\nStructure after cleaning & encoding:\n")
str(titanic)

# ---- 9. Exploratory Data Analysis ----
cat("\n===== Summary statistics (cleaned) =====\n")
print(summary(titanic[, c("Age","Fare","SibSp","Parch")]))

cat("\n===== Survival rate overall =====\n")
print(round(prop.table(table(titanic$Survived)) * 100, 2))

cat("\n===== Survival rate by Sex =====\n")
print(round(prop.table(table(titanic$Sex, titanic$Survived), margin = 1) * 100, 2))

cat("\n===== Survival rate by Passenger Class =====\n")
print(round(prop.table(table(titanic$Pclass, titanic$Survived), margin = 1) * 100, 2))

cat("\n===== Correlation matrix (numeric variables) =====\n")
num_vars <- titanic[, c("Survived","Age","Fare","SibSp","Parch","Sex_encoded")]
corr_matrix <- cor(num_vars, use = "complete.obs")
print(round(corr_matrix, 3))

cat("\n===== Average Fare by Passenger Class =====\n")
print(titanic %>% group_by(Pclass) %>% summarise(mean_fare = mean(Fare), n = n()))

cat("\n===== Average Age by Survival Status =====\n")
print(titanic %>% group_by(Survived) %>% summarise(mean_age = mean(Age), n = n()))

# ---- 10. Save cleaned dataset ----
write.csv(titanic, "titanic_cleaned.csv", row.names = FALSE)
cat("\nCleaned dataset saved as titanic_cleaned.csv\n")
cat("Final dimensions:", nrow(titanic), "rows x", ncol(titanic), "columns\n")
