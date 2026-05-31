# ============================================================
# EC6062 Applied Econometrics for Business
# Determinants of Condominium Prices in Busan, South Korea:
# A Hedonic Pricing Approach
# Student: Rince Sebastian (25252984)
# Date: April 2026
# ============================================================

# --- STAGE 1: SETUP AND LOAD DATA ---

# Load required libraries
library(readxl)      # for reading Excel files
library(lmtest)      # for BP test, RESET test, coeftest
library(sandwich)    # for robust standard errors (vcovHC)
library(car)         # for VIF
library(stargazer)   # for clean regression tables

# Set working directory (change path if needed)
setwd("C:/Users/sebastian ulahannan/Desktop/EC/EC-PROJECT")

# Load the dataset
busan <- read_excel("BUSANDATASET.xlsx")

# Quick check that the data loaded correctly
cat("Number of rows:", nrow(busan), "\n") 
cat("Number of columns:", ncol(busan), "\n") 

# --- STAGE 2: INSPECT VARIABLE NAMES ---

# Print all column names so we can reference them exactly
names(busan)

# Quick peek at the first few rows of the data
head(busan, 3)

# --- STAGE 3: CREATE LOG-TRANSFORMED VARIABLES ---

# Dependent variable: log of price per m²
busan$log_price <- log(busan$`Condominium price per M2`)

# Subway distance: add 1 before logging (avoids log(0) if distance = 0)
busan$log_subway <- log(busan$`Network distance to nearest subway station` + 1)

# CBD distance: no zero values expected so no +1 needed
busan$log_CBD <- log(busan$`Network distance to the CBD`)

# Waterfront distance: add 1 before logging
busan$log_water <- log(busan$`Network distance to nearest waterfront` + 1)

# Confirm new variables were created - should now show 34 columns
cat("Number of columns after transformations:", ncol(busan), "\n")

# Quick check on the log price variable
summary(busan$log_price)

# --- STAGE 4: DESCRIPTIVE STATISTICS AND PLOTS ---

# Select key variables for the descriptive statistics table
desc_vars <- busan[, c(
  "Condominium price per M2",
  "log_price",
  "Size of unit",
  "Floor",
  "Construction year",
  "Parking space per household",
  "Number of households",
  "Network distance to nearest subway station",
  "Population density",
  "Ratio of adults with higher degrees"
)]

# Summary statistics
summary(desc_vars)

# --- PLOT 1: Histogram of raw price (to motivate log transformation) ---
par(mfrow = c(1, 2))  # side-by-side plots

hist(busan$`Condominium price per M2`,
     main = "Raw Price per m²",
     xlab = "KRW per m²",
     col = "steelblue",
     breaks = 60)

hist(busan$log_price,
     main = "Log Price per m²",
     xlab = "ln(KRW per m²)",
     col = "darkgreen",
     breaks = 60)

# --- PLOT 2: Scatter plot of log price vs log subway distance ---
par(mfrow = c(1, 1))  # reset to single plot

plot(busan$log_subway, busan$log_price,
     main = "Log Price vs Log Subway Distance",
     xlab = "Log(Network Distance to Subway, m)",
     ylab = "Log(Price per m²)",
     col = rgb(0, 0, 1, alpha = 0.1),  # transparent blue dots
     pch = 16,
     cex = 0.4)

abline(lm(log_price ~ log_subway, data = busan), col = "red", lwd = 2)


# --- STAGE 5: MODEL 1 - BASELINE OLS REGRESSION ---
# Includes structural characteristics and seasonal controls only
# Summer is the omitted reference category for seasonal dummies

model1 <- lm(log_price ~
               log_subway +
               Floor +
               `Construction year` +
               `Size of unit` +
               `Parking space per household` +
               `Number of households` +
               `Heating type` +
               Spring +
               Autumn +
               Winter,
             data = busan)

summary(model1)

# --- STAGE 6: MODEL 2 - EXTENDED OLS REGRESSION ---
# Adds location and neighbourhood variables to Model 1
# Summer remains the omitted reference category for seasonal dummies

model2 <- lm(log_price ~
               log_subway +
               Floor +
               `Construction year` +
               `Size of unit` +
               `Parking space per household` +
               `Number of households` +
               `Heating type` +
               log_CBD +
               `Number of bus stops` +
               `Ratio of adults with higher degrees` +
               `Population density` +
               log_water +
               Spring +
               Autumn +
               Winter,
             data = busan)

summary(model2)

# --- STAGE 7: HYPOTHESIS TESTING AND CONFIDENCE INTERVALS ---

# TEST 1: t-test on log_subway in Model 2
# H0: beta(log_subway) = 0  vs  H1: beta(log_subway) != 0
coef_subway <- summary(model2)$coefficients["log_subway", ]
cat("Coefficient:", round(coef_subway[1], 4), "\n")
cat("t-statistic:", round(coef_subway[3], 3), "\n")
cat("p-value:", format(coef_subway[4], scientific = TRUE), "\n")

# TEST 2: 95% Confidence Intervals for Model 2
confint(model2, level = 0.95)

# TEST 3: General F-test comparing Model 1 vs Model 2
# Tests whether neighbourhood variables are jointly significant
anova(model1, model2)

# --- STAGE 8: HETEROSKEDASTICITY TESTS ---

# BREUSCH-PAGAN TEST
# H0: error variance is constant (homoskedasticity)
cat("BP Test - Model 1:\n")
bptest(model1)

cat("BP Test - Model 2:\n")
bptest(model2)

# WHITE TEST (auxiliary regression using fitted values and their squares)
# This is a simplified form of White's test
cat("White Test - Model 1:\n")
bptest(model1, ~ fitted(model1) + I(fitted(model1)^2))

cat("White Test - Model 2:\n")
bptest(model2, ~ fitted(model2) + I(fitted(model2)^2))

# --- STAGE 9: ROBUST STANDARD ERRORS AND RESET TEST ---

# ROBUST STANDARD ERRORS (White/HC1 correction)
# Applied because heteroskedasticity was detected in Stage 8
cat("Robust SEs - Model 1:\n")
coeftest(model1, vcov = vcovHC(model1, type = "HC1"))

cat("Robust SEs - Model 2:\n")
coeftest(model2, vcov = vcovHC(model2, type = "HC1"))

# RESET TEST (Ramsey)
# H0: model has correct functional form
# H1: model suffers from functional form misspecification
cat("RESET Test - Model 1:\n")
resettest(model1, power = 2:3, type = "fitted")

cat("RESET Test - Model 2:\n")
resettest(model2, power = 2:3, type = "fitted")

# --- STAGE 10: VIF, RESIDUAL PLOTS AND CORRELATION MATRIX ---

# VIF TEST (multicollinearity check)
cat("VIF - Model 1:\n")
vif(model1)

cat("VIF - Model 2:\n")
vif(model2)

# RESIDUAL DIAGNOSTIC PLOTS for Model 2
par(mfrow = c(2, 2))
plot(model2, main = "Model 2 Diagnostics")

# Reset plot layout
par(mfrow = c(1, 1))

# CORRELATION MATRIX (for appendix)
cor_vars <- busan[, c(
  "log_price",
  "log_subway",
  "Floor",
  "Construction year",
  "Size of unit",
  "Parking space per household",
  "log_CBD",
  "Population density",
  "Ratio of adults with higher degrees"
)]

round(cor(cor_vars), 3)

# --- STAGE 11: REGRESSION TABLE AND SAVE ---

# Clean regression table comparing both models
stargazer(model1, model2,
          type = "text",
          title = "Determinants of Busan Condominium Prices",
          dep.var.labels = "Log(Price per M2)",
          covariate.labels = c(
            "Log(Subway distance)",
            "Floor",
            "Construction year",
            "Size of unit",
            "Parking per household",
            "Number of households",
            "Heating type",
            "Log(CBD distance)",
            "Bus stops",
            "Higher degree ratio",
            "Population density",
            "Log(Waterfront distance)",
            "Spring",
            "Autumn",
            "Winter"
          ),
          star.cutoffs = c(0.05, 0.01, 0.001),
          digits = 4,
          omit.stat = c("ser"),
          notes = "Robust standard errors applied separately via coeftest()")

# Save workspace
save.image("EC6062_Busan_Workspace.RData")

cat("Script complete. All results saved.\n")