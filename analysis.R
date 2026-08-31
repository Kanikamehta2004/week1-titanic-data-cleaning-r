# =============================================================
# Week 1 Task: Data Cleaning and Preliminary Analysis with R
# Dataset: Titanic Passenger Data (Kaggle / Data Science Dojo)
# =============================================================

library(corrplot)

dir.create("plots", showWarnings = FALSE)
sink("r_output_log.txt", split = TRUE)   # capture console output to a log file too

cat("\n================ 1. LOADING THE DATASET ================\n")
titanic <- read.csv("titanic.csv", stringsAsFactors = FALSE)
cat("Dataset dimensions (rows, columns):\n")
print(dim(titanic))

cat("\n---- str() : structure of the dataset ----\n")
str(titanic)

cat("\n---- head() : first 6 rows ----\n")
print(head(titanic))

cat("\n================ 2. MISSING VALUE ASSESSMENT ================\n")
missing_counts <- colSums(is.na(titanic) | titanic == "")
missing_pct <- round(100 * missing_counts / nrow(titanic), 2)
missing_summary <- data.frame(Column = names(missing_counts),
                               Missing_Count = missing_counts,
                               Missing_Percent = missing_pct)
missing_summary <- missing_summary[order(-missing_summary$Missing_Percent), ]
print(missing_summary, row.names = FALSE)

# Visualize missingness
png("plots/01_missing_values.png", width = 900, height = 600, res = 120)
barplot(missing_summary$Missing_Percent, names.arg = missing_summary$Column,
        las = 2, col = "#2E7D6B", main = "Percentage of Missing Values by Column",
        ylab = "% Missing", cex.names = 0.8)
dev.off()

cat("\n================ 3. DATA CLEANING ================\n")

# --- 3a. Cabin: >75% missing -> drop the raw column, but extract a useful
#         binary feature (Has_Cabin) before dropping it, so we don't lose signal
titanic$Has_Cabin <- ifelse(titanic$Cabin == "" | is.na(titanic$Cabin), 0, 1)
titanic$Cabin <- NULL
cat("Dropped 'Cabin' (77% missing); created binary 'Has_Cabin' flag instead.\n")

# --- 3b. Age: ~20% missing -> impute with median (robust to the right-skew
#         seen in the distribution; mean would be pulled up by outliers)
age_median <- median(titanic$Age, na.rm = TRUE)
n_age_missing <- sum(is.na(titanic$Age))
titanic$Age[is.na(titanic$Age)] <- age_median
cat(sprintf("Imputed %d missing Age values with the median age (%.1f years).\n",
            n_age_missing, age_median))

# --- 3c. Embarked: 2 missing -> impute with the mode (most frequent port)
embarked_mode <- names(sort(table(titanic$Embarked[titanic$Embarked != ""]), decreasing = TRUE))[1]
n_emb_missing <- sum(titanic$Embarked == "" | is.na(titanic$Embarked))
titanic$Embarked[titanic$Embarked == "" | is.na(titanic$Embarked)] <- embarked_mode
cat(sprintf("Imputed %d missing Embarked values with the mode ('%s').\n",
            n_emb_missing, embarked_mode))

# --- 3d. Fare: check for missing/zero fares (data-entry issue) ----
n_fare_zero <- sum(titanic$Fare == 0)
cat(sprintf("Found %d records with Fare == 0 (likely crew/comp tickets); flagged, not removed.\n", n_fare_zero))

cat("\nMissing values remaining after cleaning:\n")
print(colSums(is.na(titanic) | titanic == ""))

cat("\n================ 4. OUTLIER DETECTION (IQR METHOD) ================\n")
detect_outliers <- function(x, colname) {
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  lower <- q1 - 1.5 * iqr
  upper <- q3 + 1.5 * iqr
  n_out <- sum(x < lower | x > upper, na.rm = TRUE)
  cat(sprintf("%-10s : IQR bounds [%.2f, %.2f] -> %d outliers (%.1f%%)\n",
              colname, lower, upper, n_out, 100 * n_out / length(x)))
  invisible(n_out)
}
detect_outliers(titanic$Age, "Age")
detect_outliers(titanic$Fare, "Fare")
detect_outliers(titanic$SibSp, "SibSp")
detect_outliers(titanic$Parch, "Parch")

png("plots/02_outlier_boxplots.png", width = 900, height = 500, res = 120)
par(mfrow = c(1, 2))
boxplot(titanic$Age, main = "Age - Outlier Check", col = "#4C9F70", ylab = "Age")
boxplot(titanic$Fare, main = "Fare - Outlier Check", col = "#E8A33D", ylab = "Fare")
dev.off()

# Fare is heavily right-skewed with genuine high-value outliers (1st class,
# high fares). Instead of deleting them (they are valid, informative data
# points), we cap extreme values using winsorization at the 99th percentile
# for a robust "Fare_capped" analysis variable, while keeping the original.
fare_cap <- quantile(titanic$Fare, 0.99, na.rm = TRUE)
titanic$Fare_capped <- ifelse(titanic$Fare > fare_cap, fare_cap, titanic$Fare)
cat(sprintf("\nCreated 'Fare_capped' (winsorized at 99th pct = %.2f) to reduce outlier influence,\n", fare_cap))
cat("while retaining original 'Fare' for reference.\n")

cat("\n================ 5. ENCODING CATEGORICAL VARIABLES ================\n")
titanic$Sex_encoded <- ifelse(titanic$Sex == "male", 1, 0)  # binary label encoding
cat("Label-encoded 'Sex' -> 'Sex_encoded' (male=1, female=0).\n")

embarked_dummies <- model.matrix(~ Embarked - 1, data = titanic)
colnames(embarked_dummies) <- paste0("Embarked_", c("C", "Q", "S"))
titanic <- cbind(titanic, embarked_dummies)
cat("One-hot encoded 'Embarked' -> Embarked_C, Embarked_Q, Embarked_S.\n")

titanic$Pclass <- factor(titanic$Pclass, levels = c(1, 2, 3), ordered = TRUE)
cat("Converted 'Pclass' to an ordered factor (1 < 2 < 3).\n")

cat("\n================ 6. FEATURE ENGINEERING ================\n")
titanic$FamilySize <- titanic$SibSp + titanic$Parch + 1
titanic$IsAlone <- ifelse(titanic$FamilySize == 1, 1, 0)
cat("Engineered 'FamilySize' (SibSp + Parch + 1) and 'IsAlone' flag.\n")

titanic$Title <- gsub("(.*, )|(\\..*)", "", titanic$Name)
rare_titles <- names(table(titanic$Title))[table(titanic$Title) < 10]
titanic$Title[titanic$Title %in% rare_titles] <- "Rare"
cat("Extracted 'Title' from passenger Name (Mr/Mrs/Miss/Master/Rare).\n")
print(table(titanic$Title))

cat("\n================ 7. NORMALIZATION ================\n")
# Min-max normalization for Age and Fare_capped (scale to [0,1]) - useful
# for distance-based/ML methods; kept as new columns so raw values remain
minmax <- function(x) (x - min(x)) / (max(x) - min(x))
titanic$Age_norm <- minmax(titanic$Age)
titanic$Fare_norm <- minmax(titanic$Fare_capped)
cat("Applied min-max normalization -> 'Age_norm', 'Fare_norm' (range [0,1]).\n")
cat("\nSummary of normalized columns:\n")
print(summary(titanic[, c("Age_norm", "Fare_norm")]))

cat("\n================ 8. SUMMARY STATISTICS (POST-CLEANING) ================\n")
cat("\n---- summary() of numeric variables ----\n")
print(summary(titanic[, c("Age", "Fare", "FamilySize", "SibSp", "Parch")]))

cat("\n---- str() of the cleaned dataset ----\n")
str(titanic)

cat("\nSurvival rate overall:\n")
print(round(prop.table(table(titanic$Survived)) * 100, 1))

cat("\nSurvival rate by Sex:\n")
print(round(prop.table(table(titanic$Sex, titanic$Survived), margin = 1) * 100, 1))

cat("\nSurvival rate by Pclass:\n")
print(round(prop.table(table(titanic$Pclass, titanic$Survived), margin = 1) * 100, 1))

cat("\n================ 9. EXPLORATORY VISUAL ANALYSIS ================\n")

# 9a. Survival counts
png("plots/03_survival_count.png", width = 700, height = 500, res = 120)
counts <- table(titanic$Survived)
barplot(counts, names.arg = c("Did Not Survive", "Survived"),
        col = c("#C0392B", "#2E7D6B"), main = "Passenger Survival Counts",
        ylab = "Number of Passengers")
dev.off()

# 9b. Age distribution
png("plots/04_age_distribution.png", width = 700, height = 500, res = 120)
hist(titanic$Age, breaks = 30, col = "#4C9F70", border = "white",
     main = "Distribution of Passenger Age (post-imputation)",
     xlab = "Age")
abline(v = age_median, col = "red", lwd = 2, lty = 2)
legend("topright", legend = paste("Median =", age_median), col = "red", lty = 2, lwd = 2, bty = "n")
dev.off()

# 9c. Fare distribution (capped)
png("plots/05_fare_distribution.png", width = 700, height = 500, res = 120)
hist(titanic$Fare_capped, breaks = 30, col = "#E8A33D", border = "white",
     main = "Distribution of Fare (winsorized at 99th pct)",
     xlab = "Fare")
dev.off()

# 9d. Survival by Sex
png("plots/06_survival_by_sex.png", width = 700, height = 500, res = 120)
tbl <- table(titanic$Sex, titanic$Survived)
barplot(t(tbl), beside = TRUE, col = c("#C0392B", "#2E7D6B"),
        main = "Survival Count by Sex", xlab = "Sex", ylab = "Count",
        legend.text = c("Did Not Survive", "Survived"),
        args.legend = list(x = "topleft", bty = "n"))
dev.off()

# 9e. Survival by Pclass
png("plots/07_survival_by_pclass.png", width = 700, height = 500, res = 120)
tbl2 <- table(titanic$Pclass, titanic$Survived)
barplot(t(tbl2), beside = TRUE, col = c("#C0392B", "#2E7D6B"),
        main = "Survival Count by Passenger Class", xlab = "Pclass", ylab = "Count",
        legend.text = c("Did Not Survive", "Survived"),
        args.legend = list(x = "topleft", bty = "n"))
dev.off()

# 9f. Age vs Fare scatter, colored by survival
png("plots/08_age_vs_fare_scatter.png", width = 800, height = 550, res = 120)
plot(titanic$Age, titanic$Fare_capped,
     col = ifelse(titanic$Survived == 1, "#2E7D6B", "#C0392B"),
     pch = 16, cex = 0.6,
     main = "Age vs Fare, Colored by Survival",
     xlab = "Age", ylab = "Fare (capped)")
legend("topright", legend = c("Survived", "Did Not Survive"),
       col = c("#2E7D6B", "#C0392B"), pch = 16, bty = "n")
dev.off()

# 9g. Correlation matrix (numeric variables)
num_vars <- titanic[, c("Survived", "Age", "Fare_capped", "SibSp", "Parch",
                         "FamilySize", "Sex_encoded")]
cor_matrix <- cor(num_vars, use = "complete.obs")
cat("\n---- Correlation matrix (numeric variables) ----\n")
print(round(cor_matrix, 2))

png("plots/09_correlation_matrix.png", width = 800, height = 800, res = 120)
corrplot(cor_matrix, method = "color", type = "upper", addCoef.col = "black",
         tl.col = "black", tl.srt = 45, number.cex = 0.8,
         title = "Correlation Matrix of Numeric Variables", mar = c(0,0,2,0))
dev.off()

# 9h. Family size vs survival
png("plots/10_familysize_survival.png", width = 700, height = 500, res = 120)
boxplot(FamilySize ~ Survived, data = titanic,
        names = c("Did Not Survive", "Survived"),
        col = c("#C0392B", "#2E7D6B"),
        main = "Family Size by Survival Outcome", ylab = "Family Size")
dev.off()

cat("\n================ 10. SAVE CLEANED DATASET ================\n")
write.csv(titanic, "titanic_cleaned.csv", row.names = FALSE)
cat("Cleaned dataset saved as titanic_cleaned.csv\n")
cat(sprintf("Final dimensions: %d rows x %d columns\n", nrow(titanic), ncol(titanic)))

cat("\n================ SCRIPT COMPLETE ================\n")
sink()
