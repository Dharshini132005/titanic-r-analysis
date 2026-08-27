# ==========================================================
# Week 2 Task: Data Visualization and Insight Communication
# Dataset: Titanic Passenger Data (continuing from Week 1)
# ==========================================================

library(ggplot2)
library(dplyr)

titanic <- read.csv("titanic.csv", stringsAsFactors = FALSE)

# ---- Quick re-clean (same steps as Week 1) so visuals use clean data ----
titanic$Age[is.na(titanic$Age)] <- median(titanic$Age, na.rm = TRUE)
titanic$Embarked[titanic$Embarked == ""] <- "S"
titanic$Survived_label <- factor(titanic$Survived, labels = c("Did not survive","Survived"))
titanic$Pclass <- factor(titanic$Pclass, levels = c(1,2,3),
                          labels = c("1st Class","2nd Class","3rd Class"))

theme_set(theme_minimal(base_size = 13))

# ---- Chart 1: Bar chart - Survival counts by Sex ----
p1 <- ggplot(titanic, aes(x = Sex, fill = Survived_label)) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = c("Did not survive" = "#C44E52", "Survived" = "#55A868")) +
  labs(title = "Survival Counts by Sex", x = "Sex", y = "Number of Passengers", fill = "Outcome") +
  theme(plot.title = element_text(face = "bold"))
ggsave("chart1_survival_by_sex.png", p1, width = 7, height = 5, dpi = 150)

# ---- Chart 2: Bar chart - Survival rate by Passenger Class ----
class_summary <- titanic %>%
  group_by(Pclass) %>%
  summarise(survival_rate = mean(Survived) * 100)

p2 <- ggplot(class_summary, aes(x = Pclass, y = survival_rate, fill = Pclass)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = paste0(round(survival_rate,1), "%")), vjust = -0.5) +
  scale_fill_manual(values = c("#4C72B0","#DD8452","#55A868")) +
  labs(title = "Survival Rate by Passenger Class", x = "Passenger Class", y = "Survival Rate (%)") +
  ylim(0, 70) +
  theme(plot.title = element_text(face = "bold"))
ggsave("chart2_survival_rate_by_class.png", p2, width = 7, height = 5, dpi = 150)

# ---- Chart 3: Histogram - Age distribution ----
p3 <- ggplot(titanic, aes(x = Age)) +
  geom_histogram(binwidth = 5, fill = "#4C72B0", color = "white") +
  labs(title = "Age Distribution of Titanic Passengers", x = "Age (years)", y = "Count") +
  theme(plot.title = element_text(face = "bold"))
ggsave("chart3_age_histogram.png", p3, width = 7, height = 5, dpi = 150)

# ---- Chart 4: Scatter plot - Age vs Fare, colored by survival ----
p4 <- ggplot(titanic, aes(x = Age, y = Fare, color = Survived_label)) +
  geom_point(alpha = 0.6, size = 2) +
  scale_color_manual(values = c("Did not survive" = "#C44E52", "Survived" = "#55A868")) +
  labs(title = "Age vs Fare, Colored by Survival Outcome", x = "Age (years)", y = "Fare (£)", color = "Outcome") +
  theme(plot.title = element_text(face = "bold"))
ggsave("chart4_age_vs_fare_scatter.png", p4, width = 7, height = 5, dpi = 150)

# ---- Chart 5: Line chart - Survival rate by Age group ----
titanic$AgeGroup <- cut(titanic$Age, breaks = c(0,10,20,30,40,50,60,70,80),
                         labels = c("0-10","11-20","21-30","31-40","41-50","51-60","61-70","71-80"))
age_summary <- titanic %>%
  group_by(AgeGroup) %>%
  summarise(survival_rate = mean(Survived) * 100, n = n()) %>%
  filter(!is.na(AgeGroup))

p5 <- ggplot(age_summary, aes(x = AgeGroup, y = survival_rate, group = 1)) +
  geom_line(color = "#4C72B0", linewidth = 1.2) +
  geom_point(color = "#4C72B0", size = 3) +
  labs(title = "Survival Rate Trend Across Age Groups", x = "Age Group", y = "Survival Rate (%)") +
  theme(plot.title = element_text(face = "bold"), axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("chart5_survival_by_agegroup_line.png", p5, width = 7, height = 5, dpi = 150)

# ---- Chart 6: Boxplot - Fare distribution by Class and Survival ----
titanic_capped <- titanic %>% mutate(Fare_capped = pmin(Fare, quantile(Fare, 0.99)))
p6 <- ggplot(titanic_capped, aes(x = Pclass, y = Fare_capped, fill = Survived_label)) +
  geom_boxplot() +
  scale_fill_manual(values = c("Did not survive" = "#C44E52", "Survived" = "#55A868")) +
  labs(title = "Fare Distribution by Class and Survival Outcome", x = "Passenger Class", y = "Fare (£, capped at 99th pct)", fill = "Outcome") +
  theme(plot.title = element_text(face = "bold"))
ggsave("chart6_fare_boxplot_by_class.png", p6, width = 7, height = 5, dpi = 150)

cat("All 6 charts saved successfully.\n")

# ---- Print numeric summaries referenced in narrative ----
cat("\nSurvival rate by class:\n")
print(class_summary)

cat("\nSurvival rate by age group:\n")
print(age_summary)

overall_by_sex <- titanic %>% group_by(Sex) %>% summarise(survival_rate = round(mean(Survived)*100,1), n = n())
cat("\nSurvival rate by sex:\n")
print(overall_by_sex)

fare_corr <- cor(titanic$Fare, titanic$Survived)
cat("\nCorrelation between Fare and Survival:", round(fare_corr, 3), "\n")
