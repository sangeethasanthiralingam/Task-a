# ============================================================================
# TASK A: Statistical Analysis of Hotel Revenue Data
# Module: ABI - Analytics and Business Intelligence
# Dataset: HOTELS_2025.csv
# ============================================================================

# Load required libraries
library(readr)
library(ggplot2)
library(corrplot)
library(car)
library(nortest)
library(lmtest)
library(dplyr)
library(psych)  # For corr.test function

# Set working directory and load data
setwd("D:/BIT/2nd semi/assign/ABI Answers/ABI-CIS6008-SEP-2025-Dataset/ABI-CIS6008-SEP-2025-Dataset/Question-(a)")
hotels_data <- read.csv("HOTELS_2025.csv", stringsAsFactors = FALSE)

# Data Exploration
cat("=== DATA OVERVIEW ===\n")
str(hotels_data)
summary(hotels_data)
head(hotels_data, 10)

# Convert HotelQualityRank to factor
hotels_data$HotelQualityRank <- factor(hotels_data$HotelQualityRank, 
                                        levels = c("Low", "Medium", "High"))

# ============================================================================
# 1. DESCRIPTIVE STATISTICS
# ============================================================================
cat("\n=== DESCRIPTIVE STATISTICS ===\n")
desc_stats <- summary(hotels_data[, c("Revenue", "RoomsAvailable", "OccupancyRate", 
                                      "ADR", "MarketingSpend", "StaffCount", 
                                      "GuestSatisfactionScore", "LoyaltyMembers")])
print(desc_stats)

# ============================================================================
# 2. NORMALITY TESTS
# ============================================================================
cat("\n=== NORMALITY TESTS ===\n")

# Shapiro-Wilk Test for Revenue (primary dependent variable)
shapiro_revenue <- shapiro.test(hotels_data$Revenue)
cat("\nShapiro-Wilk Test for Revenue:\n")
print(shapiro_revenue)

# Anderson-Darling Test for Revenue
ad_revenue <- ad.test(hotels_data$Revenue)
cat("\nAnderson-Darling Test for Revenue:\n")
print(ad_revenue)

# Normality tests for independent variables
normality_tests <- data.frame(
  Variable = character(),
  Shapiro_W = numeric(),
  Shapiro_p = numeric(),
  stringsAsFactors = FALSE
)

vars_to_test <- c("RoomsAvailable", "OccupancyRate", "ADR", "MarketingSpend", 
                  "StaffCount", "GuestSatisfactionScore", "LoyaltyMembers")

for (var in vars_to_test) {
  sw_test <- shapiro.test(hotels_data[[var]])
  normality_tests <- rbind(normality_tests, 
                           data.frame(Variable = var,
                                     Shapiro_W = sw_test$statistic,
                                     Shapiro_p = sw_test$p.value))
}

cat("\nNormality Tests for Independent Variables:\n")
print(normality_tests)

# Q-Q Plots for visual assessment
png("Task_A_QQ_Plots.png", width = 1200, height = 800)
par(mfrow = c(2, 4))
qqnorm(hotels_data$Revenue, main = "Q-Q Plot: Revenue")
qqline(hotels_data$Revenue, col = "red")

qqnorm(hotels_data$RoomsAvailable, main = "Q-Q Plot: Rooms Available")
qqline(hotels_data$RoomsAvailable, col = "red")

qqnorm(hotels_data$OccupancyRate, main = "Q-Q Plot: Occupancy Rate")
qqline(hotels_data$OccupancyRate, col = "red")

qqnorm(hotels_data$ADR, main = "Q-Q Plot: ADR")
qqline(hotels_data$ADR, col = "red")

qqnorm(hotels_data$MarketingSpend, main = "Q-Q Plot: Marketing Spend")
qqline(hotels_data$MarketingSpend, col = "red")

qqnorm(hotels_data$StaffCount, main = "Q-Q Plot: Staff Count")
qqline(hotels_data$StaffCount, col = "red")

qqnorm(hotels_data$GuestSatisfactionScore, main = "Q-Q Plot: Guest Satisfaction")
qqline(hotels_data$GuestSatisfactionScore, col = "red")

qqnorm(hotels_data$LoyaltyMembers, main = "Q-Q Plot: Loyalty Members")
qqline(hotels_data$LoyaltyMembers, col = "red")
dev.off()

# ============================================================================
# 3. CORRELATION ANALYSIS
# ============================================================================
cat("\n=== CORRELATION ANALYSIS ===\n")

# Select numeric variables for correlation
numeric_vars <- hotels_data[, c("Revenue", "RoomsAvailable", "OccupancyRate", 
                                "ADR", "MarketingSpend", "StaffCount", 
                                "GuestSatisfactionScore", "LoyaltyMembers")]

# Pearson Correlation Matrix
cor_matrix <- cor(numeric_vars, method = "pearson")
cat("\nPearson Correlation Matrix:\n")
print(round(cor_matrix, 3))

# Correlation test with p-values
cor_test_results <- corr.test(numeric_vars, method = "pearson")
cat("\nCorrelation P-values:\n")
print(round(cor_test_results$p, 4))

# Visualize correlation matrix
png("Task_A_Correlation_Matrix.png", width = 1000, height = 1000)
corrplot(cor_matrix, method = "color", type = "upper", 
         order = "hclust", tl.cex = 0.8, tl.col = "black",
         addCoef.col = "black", number.cex = 0.7)
dev.off()

# ============================================================================
# 4. HYPOTHESIS TESTING
# ============================================================================
cat("\n=== HYPOTHESIS TESTING ===\n")

# H0: There is no significant correlation between Revenue and RoomsAvailable
# H1: There is a significant correlation between Revenue and RoomsAvailable
cor_rooms <- cor.test(hotels_data$Revenue, hotels_data$RoomsAvailable, 
                      method = "pearson")
cat("\nCorrelation Test: Revenue vs Rooms Available\n")
print(cor_rooms)

# H0: There is no significant correlation between Revenue and OccupancyRate
# H1: There is a significant correlation between Revenue and OccupancyRate
cor_occupancy <- cor.test(hotels_data$Revenue, hotels_data$OccupancyRate, 
                           method = "pearson")
cat("\nCorrelation Test: Revenue vs Occupancy Rate\n")
print(cor_occupancy)

# H0: There is no significant correlation between Revenue and ADR
# H1: There is a significant correlation between Revenue and ADR
cor_adr <- cor.test(hotels_data$Revenue, hotels_data$ADR, method = "pearson")
cat("\nCorrelation Test: Revenue vs ADR\n")
print(cor_adr)

# ============================================================================
# 5. SCATTER PLOTS
# ============================================================================
cat("\n=== CREATING SCATTER PLOTS ===\n")

# Scatter plot: Revenue vs Rooms Available
p1 <- ggplot(hotels_data, aes(x = RoomsAvailable, y = Revenue)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(title = "Revenue vs Rooms Available",
       x = "Rooms Available",
       y = "Revenue (USD)") +
  theme_minimal()

# Scatter plot: Revenue vs Occupancy Rate
p2 <- ggplot(hotels_data, aes(x = OccupancyRate, y = Revenue)) +
  geom_point(alpha = 0.6, color = "darkgreen") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(title = "Revenue vs Occupancy Rate",
       x = "Occupancy Rate",
       y = "Revenue (USD)") +
  theme_minimal()

# Scatter plot: Revenue vs ADR
p3 <- ggplot(hotels_data, aes(x = ADR, y = Revenue)) +
  geom_point(alpha = 0.6, color = "purple") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(title = "Revenue vs Average Daily Rate (ADR)",
       x = "ADR (USD)",
       y = "Revenue (USD)") +
  theme_minimal()

# Scatter plot: Revenue vs Marketing Spend
p4 <- ggplot(hotels_data, aes(x = MarketingSpend, y = Revenue)) +
  geom_point(alpha = 0.6, color = "orange") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(title = "Revenue vs Marketing Spend",
       x = "Marketing Spend (USD)",
       y = "Revenue (USD)") +
  theme_minimal()

# Scatter plot: Revenue vs Staff Count
p5 <- ggplot(hotels_data, aes(x = StaffCount, y = Revenue)) +
  geom_point(alpha = 0.6, color = "brown") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(title = "Revenue vs Staff Count",
       x = "Staff Count",
       y = "Revenue (USD)") +
  theme_minimal()

# Scatter plot: Revenue vs Guest Satisfaction Score
p6 <- ggplot(hotels_data, aes(x = GuestSatisfactionScore, y = Revenue)) +
  geom_point(alpha = 0.6, color = "pink") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(title = "Revenue vs Guest Satisfaction Score",
       x = "Guest Satisfaction Score",
       y = "Revenue (USD)") +
  theme_minimal()

# Scatter plot: Revenue vs Loyalty Members
p7 <- ggplot(hotels_data, aes(x = LoyaltyMembers, y = Revenue)) +
  geom_point(alpha = 0.6, color = "cyan") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(title = "Revenue vs Loyalty Members",
       x = "Loyalty Members",
       y = "Revenue (USD)") +
  theme_minimal()

# Save all scatter plots
ggsave("Task_A_Scatter_Revenue_vs_Rooms.png", p1, width = 10, height = 6, dpi = 300)
ggsave("Task_A_Scatter_Revenue_vs_Occupancy.png", p2, width = 10, height = 6, dpi = 300)
ggsave("Task_A_Scatter_Revenue_vs_ADR.png", p3, width = 10, height = 6, dpi = 300)
ggsave("Task_A_Scatter_Revenue_vs_Marketing.png", p4, width = 10, height = 6, dpi = 300)
ggsave("Task_A_Scatter_Revenue_vs_Staff.png", p5, width = 10, height = 6, dpi = 300)
ggsave("Task_A_Scatter_Revenue_vs_Satisfaction.png", p6, width = 10, height = 6, dpi = 300)
ggsave("Task_A_Scatter_Revenue_vs_Loyalty.png", p7, width = 10, height = 6, dpi = 300)

# ============================================================================
# 6. SIMPLE LINEAR REGRESSION MODELS
# ============================================================================
cat("\n=== SIMPLE LINEAR REGRESSION MODELS ===\n")

# Model 1: Revenue ~ Rooms Available
model1 <- lm(Revenue ~ RoomsAvailable, data = hotels_data)
cat("\nModel 1: Revenue ~ Rooms Available\n")
summary(model1)

# Model 2: Revenue ~ Occupancy Rate
model2 <- lm(Revenue ~ OccupancyRate, data = hotels_data)
cat("\nModel 2: Revenue ~ Occupancy Rate\n")
summary(model2)

# Model 3: Revenue ~ ADR
model3 <- lm(Revenue ~ ADR, data = hotels_data)
cat("\nModel 3: Revenue ~ ADR\n")
summary(model3)

# Model 4: Revenue ~ Marketing Spend
model4 <- lm(Revenue ~ MarketingSpend, data = hotels_data)
cat("\nModel 4: Revenue ~ Marketing Spend\n")
summary(model4)

# Model 5: Revenue ~ Staff Count
model5 <- lm(Revenue ~ StaffCount, data = hotels_data)
cat("\nModel 5: Revenue ~ Staff Count\n")
summary(model5)

# Model 6: Revenue ~ Guest Satisfaction Score
model6 <- lm(Revenue ~ GuestSatisfactionScore, data = hotels_data)
cat("\nModel 6: Revenue ~ Guest Satisfaction Score\n")
summary(model6)

# Model 7: Revenue ~ Loyalty Members
model7 <- lm(Revenue ~ LoyaltyMembers, data = hotels_data)
cat("\nModel 7: Revenue ~ Loyalty Members\n")
summary(model7)

# ============================================================================
# 7. MULTIPLE LINEAR REGRESSION MODEL
# ============================================================================
cat("\n=== MULTIPLE LINEAR REGRESSION MODEL ===\n")

# Full model with all predictors
model_full <- lm(Revenue ~ RoomsAvailable + OccupancyRate + ADR + MarketingSpend + 
                 StaffCount + GuestSatisfactionScore + LoyaltyMembers, 
                 data = hotels_data)
cat("\nFull Multiple Regression Model:\n")
summary(model_full)

# Stepwise regression to find best model
model_step <- step(model_full, direction = "both")
cat("\nBest Model (Stepwise Selection):\n")
summary(model_step)

# Model with significant predictors only
model_best <- lm(Revenue ~ RoomsAvailable + OccupancyRate + ADR + StaffCount + 
                 LoyaltyMembers, data = hotels_data)
cat("\nOptimized Model (Significant Predictors Only):\n")
summary(model_best)

# ============================================================================
# 8. MODEL DIAGNOSTICS
# ============================================================================
cat("\n=== MODEL DIAGNOSTICS ===\n")

# Residual plots
png("Task_A_Residual_Plots.png", width = 1200, height = 800)
par(mfrow = c(2, 2))
plot(model_best)
dev.off()

# Breusch-Pagan Test for heteroscedasticity
bp_test <- bptest(model_best)
cat("\nBreusch-Pagan Test for Heteroscedasticity:\n")
print(bp_test)

# Durbin-Watson Test for autocorrelation
dw_test <- durbinWatsonTest(model_best)
cat("\nDurbin-Watson Test for Autocorrelation:\n")
print(dw_test)

# VIF for multicollinearity
vif_values <- vif(model_best)
cat("\nVariance Inflation Factors (VIF):\n")
print(vif_values)

# ============================================================================
# 9. MODEL COMPARISON
# ============================================================================
cat("\n=== MODEL COMPARISON ===\n")

models_comparison <- data.frame(
  Model = c("Model 1 (Rooms)", "Model 2 (Occupancy)", "Model 3 (ADR)", 
            "Model 4 (Marketing)", "Model 5 (Staff)", "Model 6 (Satisfaction)",
            "Model 7 (Loyalty)", "Full Model", "Best Model"),
  R_Squared = c(summary(model1)$r.squared, summary(model2)$r.squared,
                summary(model3)$r.squared, summary(model4)$r.squared,
                summary(model5)$r.squared, summary(model6)$r.squared,
                summary(model7)$r.squared, summary(model_full)$r.squared,
                summary(model_best)$r.squared),
  Adj_R_Squared = c(summary(model1)$adj.r.squared, summary(model2)$adj.r.squared,
                    summary(model3)$adj.r.squared, summary(model4)$adj.r.squared,
                    summary(model5)$adj.r.squared, summary(model6)$adj.r.squared,
                    summary(model7)$adj.r.squared, summary(model_full)$adj.r.squared,
                    summary(model_best)$adj.r.squared),
  AIC = c(AIC(model1), AIC(model2), AIC(model3), AIC(model4), 
          AIC(model5), AIC(model6), AIC(model7), AIC(model_full), AIC(model_best))
)

cat("\nModel Comparison Table:\n")
# Round only numeric columns
models_comparison$R_Squared <- round(models_comparison$R_Squared, 4)
models_comparison$Adj_R_Squared <- round(models_comparison$Adj_R_Squared, 4)
models_comparison$AIC <- round(models_comparison$AIC, 2)
print(models_comparison)

# ============================================================================
# 10. PREDICTIONS AND CONFIDENCE INTERVALS
# ============================================================================
cat("\n=== PREDICTIONS ===\n")

# Example predictions
new_data <- data.frame(
  RoomsAvailable = c(200, 150, 250),
  OccupancyRate = c(0.75, 0.65, 0.80),
  ADR = c(130, 120, 140),
  StaffCount = c(45, 35, 50),
  LoyaltyMembers = c(3500, 2500, 4000)
)

predictions <- predict(model_best, newdata = new_data, interval = "prediction")
cat("\nExample Predictions:\n")
print(cbind(new_data, predictions))

# ============================================================================
# 11. SUMMARY STATISTICS BY HOTEL QUALITY RANK
# ============================================================================
cat("\n=== SUMMARY BY HOTEL QUALITY RANK ===\n")

quality_summary <- hotels_data %>%
  group_by(HotelQualityRank) %>%
  summarise(
    Count = n(),
    Mean_Revenue = mean(Revenue),
    SD_Revenue = sd(Revenue),
    Mean_Occupancy = mean(OccupancyRate),
    Mean_ADR = mean(ADR),
    Mean_Satisfaction = mean(GuestSatisfactionScore)
  )

print(quality_summary)

# Box plot: Revenue by Quality Rank
p8 <- ggplot(hotels_data, aes(x = HotelQualityRank, y = Revenue, fill = HotelQualityRank)) +
  geom_boxplot() +
  labs(title = "Revenue Distribution by Hotel Quality Rank",
       x = "Hotel Quality Rank",
       y = "Revenue (USD)") +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2")

ggsave("Task_A_Boxplot_Revenue_by_Quality.png", p8, width = 10, height = 6, dpi = 300)

# ============================================================================
# 12. ADVANCED ANALYSIS: INTERACTION EFFECTS
# ============================================================================
cat("\n=== INTERACTION EFFECTS ANALYSIS ===\n")

# Model with interaction terms
model_interaction <- lm(Revenue ~ RoomsAvailable * OccupancyRate + 
                        ADR * GuestSatisfactionScore + 
                        MarketingSpend * StaffCount, 
                        data = hotels_data)
cat("\nModel with Interaction Terms:\n")
summary(model_interaction)

# ============================================================================
# 13. TRANSFORMATION ANALYSIS (if needed for non-normality)
# ============================================================================
cat("\n=== TRANSFORMATION ANALYSIS ===\n")

# Log transformation if needed
if (shapiro_revenue$p.value < 0.05) {
  cat("\nRevenue data may not be normally distributed. Testing transformations...\n")
  
  # Log transformation
  hotels_data$LogRevenue <- log(hotels_data$Revenue + 1)
  
  # Test log transformation
  shapiro_log <- shapiro.test(hotels_data$LogRevenue)
  cat("\nShapiro-Wilk Test for Log-Transformed Revenue:\n")
  print(shapiro_log)
  
  # Model with log transformation
  model_log <- lm(LogRevenue ~ RoomsAvailable + OccupancyRate + ADR + 
                  StaffCount + LoyaltyMembers, data = hotels_data)
  cat("\nModel with Log-Transformed Revenue:\n")
  summary(model_log)
}

# ============================================================================
# 14. OUTLIER DETECTION AND ANALYSIS
# ============================================================================
cat("\n=== OUTLIER DETECTION ===\n")

# Cook's Distance for outlier detection
cooks_distance <- cooks.distance(model_best)
outliers <- which(cooks_distance > 4/length(cooks_distance))

cat("\nPotential Outliers (Cook's Distance > 4/n):\n")
if (length(outliers) > 0) {
  print(outliers)
  print(hotels_data[outliers, ])
} else {
  cat("No significant outliers detected.\n")
}

# Standardized residuals
standardized_residuals <- rstandard(model_best)
outlier_residuals <- which(abs(standardized_residuals) > 3)

cat("\nOutliers based on Standardized Residuals (>3):\n")
if (length(outlier_residuals) > 0) {
  print(outlier_residuals)
} else {
  cat("No outliers based on standardized residuals.\n")
}

# ============================================================================
# 15. CONFIDENCE INTERVALS FOR COEFFICIENTS
# ============================================================================
cat("\n=== CONFIDENCE INTERVALS FOR COEFFICIENTS ===\n")

conf_intervals <- confint(model_best, level = 0.95)
cat("\n95% Confidence Intervals for Model Coefficients:\n")
print(conf_intervals)

# ============================================================================
# 16. ANOVA TABLE
# ============================================================================
cat("\n=== ANOVA TABLE ===\n")

anova_table <- anova(model_best)
cat("\nANOVA Table for Best Model:\n")
print(anova_table)

# ============================================================================
# 17. EFFECT SIZE CALCULATION
# ============================================================================
cat("\n=== EFFECT SIZE (COHEN'S F) ===\n")

# Calculate Cohen's f for effect size
rsq <- summary(model_best)$r.squared
cohens_f <- sqrt(rsq / (1 - rsq))
cat("\nCohen's f (Effect Size):", round(cohens_f, 4), "\n")
cat("Interpretation:\n")
if (cohens_f < 0.10) {
  cat("Small effect size\n")
} else if (cohens_f < 0.25) {
  cat("Medium effect size\n")
} else {
  cat("Large effect size\n")
}

# ============================================================================
# 18. PREDICTION INTERVALS FOR NEW OBSERVATIONS
# ============================================================================
cat("\n=== PREDICTION INTERVALS ===\n")

# Create scenarios for prediction
scenarios <- data.frame(
  Scenario = c("Small Hotel", "Medium Hotel", "Large Hotel", "Luxury Hotel"),
  RoomsAvailable = c(100, 200, 300, 250),
  OccupancyRate = c(0.60, 0.70, 0.75, 0.85),
  ADR = c(100, 120, 140, 180),
  StaffCount = c(20, 40, 60, 50),
  LoyaltyMembers = c(1500, 3000, 5000, 4000)
)

# Predictions with intervals
predictions_scenarios <- predict(model_best, newdata = scenarios, 
                                 interval = "prediction", level = 0.95)
predictions_confidence <- predict(model_best, newdata = scenarios, 
                                  interval = "confidence", level = 0.95)

cat("\nPredictions for Different Hotel Scenarios:\n")
print(cbind(scenarios, 
            Prediction = round(predictions_scenarios[, "fit"], 2),
            Lower_PI = round(predictions_scenarios[, "lwr"], 2),
            Upper_PI = round(predictions_scenarios[, "upr"], 2),
            Lower_CI = round(predictions_confidence[, "lwr"], 2),
            Upper_CI = round(predictions_confidence[, "upr"], 2)))

# ============================================================================
# 19. RESIDUAL ANALYSIS PLOTS
# ============================================================================
cat("\n=== CREATING ADVANCED RESIDUAL PLOTS ===\n")

# Residuals vs Fitted
png("Task_A_Residuals_vs_Fitted.png", width = 1000, height = 600)
plot(fitted(model_best), residuals(model_best),
     xlab = "Fitted Values", ylab = "Residuals",
     main = "Residuals vs Fitted Values")
abline(h = 0, col = "red", lty = 2)
lines(lowess(fitted(model_best), residuals(model_best)), col = "blue")
dev.off()

# Scale-Location Plot
png("Task_A_Scale_Location_Plot.png", width = 1000, height = 600)
plot(fitted(model_best), sqrt(abs(rstandard(model_best))),
     xlab = "Fitted Values", ylab = "Square Root of Standardized Residuals",
     main = "Scale-Location Plot")
lines(lowess(fitted(model_best), sqrt(abs(rstandard(model_best)))), col = "blue")
dev.off()

# ============================================================================
# 20. PARTIAL REGRESSION PLOTS (Added Variable Plots)
# ============================================================================
cat("\n=== PARTIAL REGRESSION PLOTS ===\n")

png("Task_A_Partial_Regression_Plots.png", width = 1400, height = 1000)
par(mfrow = c(2, 3))
avPlots(model_best, main = "Added Variable Plots")
dev.off()

# ============================================================================
# 21. INFLUENCE MEASURES
# ============================================================================
cat("\n=== INFLUENCE MEASURES ===\n")

influence_measures <- influence.measures(model_best)
cat("\nSummary of Influence Measures:\n")
print(summary(influence_measures))

# ============================================================================
# 22. MULTICOLLINEARITY DETAILED ANALYSIS
# ============================================================================
cat("\n=== DETAILED MULTICOLLINEARITY ANALYSIS ===\n")

# Correlation matrix of predictors only
predictor_cor <- cor(hotels_data[, c("RoomsAvailable", "OccupancyRate", "ADR", 
                                     "StaffCount", "LoyaltyMembers")])
cat("\nCorrelation Matrix of Predictors:\n")
print(round(predictor_cor, 3))

# Tolerance (1/VIF)
tolerance <- 1/vif_values
cat("\nTolerance Values (1/VIF):\n")
print(round(tolerance, 4))

# Condition Index
X <- model.matrix(model_best)
eigen_values <- eigen(t(X) %*% X)$values
condition_index <- sqrt(max(eigen_values) / eigen_values)
cat("\nCondition Index:\n")
print(round(condition_index, 2))

# ============================================================================
# 23. MODEL VALIDATION: CROSS-VALIDATION
# ============================================================================
cat("\n=== CROSS-VALIDATION ===\n")

# Simple k-fold cross-validation (k=10)
set.seed(123)
n <- nrow(hotels_data)
k <- 10
folds <- sample(rep(1:k, length.out = n))

cv_errors <- numeric(k)
for (i in 1:k) {
  train_data <- hotels_data[folds != i, ]
  test_data <- hotels_data[folds == i, ]
  
  cv_model <- lm(Revenue ~ RoomsAvailable + OccupancyRate + ADR + 
                 StaffCount + LoyaltyMembers, data = train_data)
  cv_pred <- predict(cv_model, newdata = test_data)
  cv_errors[i] <- mean((test_data$Revenue - cv_pred)^2)
}

cat("\nCross-Validation Results (10-fold):\n")
cat("Mean Squared Error:", round(mean(cv_errors), 2), "\n")
cat("Standard Deviation:", round(sd(cv_errors), 2), "\n")
cat("RMSE:", round(sqrt(mean(cv_errors)), 2), "\n")

# ============================================================================
# 24. EXPORT COMPREHENSIVE RESULTS
# ============================================================================
cat("\n=== EXPORTING RESULTS ===\n")

# Export model summary
sink("Task_A_Model_Summary.txt")
cat("COMPREHENSIVE STATISTICAL ANALYSIS REPORT\n")
cat("=========================================\n\n")
cat("Dataset: HOTELS_2025.csv\n")
cat("Date:", Sys.Date(), "\n\n")

cat("MODEL SUMMARY:\n")
print(summary(model_best))

cat("\n\nANOVA TABLE:\n")
print(anova_table)

cat("\n\nCONFIDENCE INTERVALS:\n")
print(conf_intervals)

cat("\n\nVIF VALUES:\n")
print(vif_values)

cat("\n\nMODEL COMPARISON:\n")
print(models_comparison)

sink()

# Export correlation matrix
write.csv(cor_matrix, "Task_A_Correlation_Matrix.csv")

# Export model comparison
write.csv(models_comparison, "Task_A_Model_Comparison.csv")

cat("\n=== ANALYSIS COMPLETE ===\n")
cat("All outputs have been saved to the working directory.\n")
cat("\nGenerated Files:\n")
cat("- Task_A_QQ_Plots.png\n")
cat("- Task_A_Correlation_Matrix.png\n")
cat("- Task_A_Scatter_Revenue_vs_*.png (7 files)\n")
cat("- Task_A_Residual_Plots.png\n")
cat("- Task_A_Residuals_vs_Fitted.png\n")
cat("- Task_A_Scale_Location_Plot.png\n")
cat("- Task_A_Partial_Regression_Plots.png\n")
cat("- Task_A_Boxplot_Revenue_by_Quality.png\n")
cat("- Task_A_Model_Summary.txt\n")
cat("- Task_A_Correlation_Matrix.csv\n")
cat("- Task_A_Model_Comparison.csv\n")