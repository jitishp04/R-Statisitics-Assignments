# Part 1:
# Read the csv file, create a new variable that shifts the word length 
# to start at 0, then calculate the mean  for lambda for Poisson distribution. 
alice = read.csv("alice.csv")
extraletters = alice$wordlength - 1 
lambda_estimate = mean(extraletters)



# Part 2:
# Plot the relative frequency/ probability by dividing count occurance by length
plot(table(extraletters)/length(extraletters), 
     xlab = "Number of Extra Letters (Wordlength - 1)", 
     ylab = "Relative Frequency",
     main = "Observed Frequencies vs. Estimated Poisson Model",
     type = "h")    

# Sequence of x values to calculate theoretical probabilities
x_values = 0:max(extraletters)
theoretical_probs = dpois(x_values, lambda = lambda_estimate)

# Overlay theoretical probabilities (Poisson distribution) along with a legend
lines(x_values, theoretical_probs, col = "red", type = "o", lwd = 2, pch = 20)
legend("topright", 
       legend = c("Observed Data", "Poisson Model"), 
       col = c("black", "red"), 
       lwd = c(3, 2)
       )

# Part 3:
# Probability of 6 ore more word length (extra letters >= 5)
# complement rule: 1 - P(X <= 4) to find that probability:
prob_6_or_more = 1 - ppois(4, lambda = lambda_estimate)


# Part 4:
# Calculate variance of extra letters and compare with mean from part 1
variance = var(extraletters)


# Part 5:
# Random seed to make the test reproducible 
set.seed(1) 
sample_rows = sample(nrow(alice), 500) # selecting random 500 samples  
alice_sample = alice[sample_rows, ] # new data frame with the selected rows

# -------- Poisson Distribution -------

# 1:
# Read the csv file, create a new variable that shifts the word length 
# to start at 0, then calculate the mean  for lambda for Poisson distribution. 
alice = read.csv("alice.csv")
extraletters = alice$wordlength - 1 
lambda_estimate = mean(extraletters)

# 2:
# Plot the relative frequency/ probability by dividing count occurance by length
plot(table(extraletters)/length(extraletters), 
     xlab = "Number of Extra Letters (Wordlength - 1)", 
     ylab = "Relative Frequency",
     main = "Observed Frequencies vs. Estimated Poisson Model",
     type = "h")    

# Sequence of x values to calculate theoretical probabilities
x_values = 0:max(extraletters)
theoretical_probs = dpois(x_values, lambda = lambda_estimate)

# Overlay theoretical probabilities (Poisson distribution) along with a legend
lines(x_values, theoretical_probs, col = "red", type = "o", lwd = 2, pch = 20)
legend("topright", 
       legend = c("Observed Data", "Poisson Model"), 
       col = c("black", "red"), 
       lwd = c(3, 2)
)

# 3:
# Probability of 6 ore more word length (extra letters >= 5)
# complement rule: 1 - P(X <= 4) to find that probability:
prob_6_or_more = 1 - ppois(4, lambda = lambda_estimate)


# 4:
# Calculate variance of extra letters and compare with mean from part 1
variance = var(extraletters)


# P5:
# Random seed to make the test reproducible 
set.seed(1) 
sample_rows = sample(nrow(alice), 500) # selecting random 500 samples  
alice_sample = alice[sample_rows, ] # new data frame with the selected rows

resamples = 1000 # number of iterations to perform
boot_means = numeric(resamples) # Empty vector to store the means 

# Loop through and store the means of the sample size 
for(i in 1:resamples) { 
  boot_sample = sample(alice_sample$wordlength, size = 500, replace = TRUE)
  boot_means[i] = mean(boot_sample)
}

# Find the 95% CI using percentiles 2.5% and 97.5% 
boot_ci = quantile(boot_means, probs = c(0.025, 0.975))

# Calculating CI through t-test
t_test_result = t.test(alice_sample$wordlength)
t_ci = t_test_result$conf.int # Extractign the CI

true_mean = mean(alice$wordlength) # True mean of word length

# ------------- Linear Regression ------------------

# 1) Packages (install once; library() every session)
if (!require(openxlsx)) install.packages("openxlsx")
if (!require(car)) install.packages("car")

library(openxlsx)
library(car)

# 2) Load data
housing_data <- read.xlsx("dataset25.xlsx")

# 3) Convert categorical variables to factors (same as A1)
housing_data$REGION  <- factor(housing_data$REGION)
housing_data$TYPE    <- factor(housing_data$TYPE)
housing_data$BALCONY <- factor(housing_data$BALCONY)

# Optional cleaning step shown in Lab 7 (safe even if no missing data)
housing_data <- housing_data[complete.cases(housing_data), ]
housing_data$REGION  <- droplevels(housing_data$REGION)
housing_data$TYPE    <- droplevels(housing_data$TYPE)
housing_data$BALCONY <- droplevels(housing_data$BALCONY)

# Quick checks (Lab habit)
head(housing_data)
str(housing_data)


# Q1) Fit linear regression + diagnostic plots (clearly labeled)
m1 <- lm(STARTING_PRICE ~ REGION + TYPE + BALCONY + ROOMS + AREA, data = housing_data)
summary(m1)

# Diagnostics as taught (Lab 7): Fitted vs Residuals + Histogram + QQ-plot
par(mfrow = c(1, 3))

plot(m1$fitted.values, m1$residuals,
     main = "Q1: Model 1 (Price) — Fitted vs Residuals",
     xlab = "Fitted values",
     ylab = "Residuals")
abline(h = 0)

hist(m1$residuals, breaks = 20,
     main = "Q1: Model 1 — Histogram of residuals",
     xlab = "Residuals")

qqnorm(m1$residuals,
       main = "Q1: Model 1 — Normal Q-Q plot")
qqline(m1$residuals)

par(mfrow = c(1, 1))

# Q2) Log-transform dependent variable + re-check diagnostics
housing_data$log_price <- log(housing_data$STARTING_PRICE)

m2 <- lm(log_price ~ REGION + TYPE + BALCONY + ROOMS + AREA, data = housing_data)
summary(m2)

par(mfrow = c(1, 3))

plot(m2$fitted.values, m2$residuals,
     main = "Q2: Model 2 (log Price) — Fitted vs Residuals",
     xlab = "Fitted values",
     ylab = "Residuals")
abline(h = 0)

hist(m2$residuals, breaks = 20,
     main = "Q2: Model 2 — Histogram of residuals",
     xlab = "Residuals")

qqnorm(m2$residuals,
       main = "Q2: Model 2 — Normal Q-Q plot")
qqline(m2$residuals)

par(mfrow = c(1, 1))

# Q3) Backward elimination 
adj_m2 <- summary(m2)$adj.r.squared

# Attempt 1: remove TYPE (commonly high p-values; check via summary(m2))
m2_no_TYPE <- update(m2, . ~ . - TYPE)
adj_no_TYPE <- summary(m2_no_TYPE)$adj.r.squared

# Attempt 2: remove ROOMS (often not significant after controlling for AREA)
m2_no_ROOMS <- update(m2, . ~ . - ROOMS)
adj_no_ROOMS <- summary(m2_no_ROOMS)$adj.r.squared

# (Optional) Attempt 3: remove BALCONY
m2_no_BALCONY <- update(m2, . ~ . - BALCONY)
adj_no_BALCONY <- summary(m2_no_BALCONY)$adj.r.squared

# Pick the model that is best for prediction using Adjusted R^2 (Lab rule-of-thumb)
adj_table <- c(
  full = adj_m2,
  no_TYPE = adj_no_TYPE,
  no_ROOMS = adj_no_ROOMS,
  no_BALCONY = adj_no_BALCONY
)
print(adj_table)

best_name <- names(adj_table)[which.max(adj_table)]

# Keep the best-by-AdjR2 model as the "prediction model" going into Q4
pred_model <- switch(best_name,
                     full = m2,
                     no_TYPE = m2_no_TYPE,
                     no_ROOMS = m2_no_ROOMS,
                     no_BALCONY = m2_no_BALCONY
)
# Q4) VIF 

vif_pred <- vif(pred_model)
print(vif_pred)

# For numeric predictors ROOMS and AREA:
# If both have large VIF (>5), they are likely strongly correlated.
# Check correlation (Lab 7 does this explicitly)
cat("\nCorrelation between ROOMS and AREA:\n")
print(cor(housing_data$ROOMS, housing_data$AREA))

# If ROOMS and AREA show multicollinearity (high VIF + high correlation),
# we remove ROOMS (usually weaker / less significant than AREA) and refit.
final_model <- update(pred_model, . ~ . - ROOMS)
cat("\nFinal model after VIF-based removal (if needed):\n")
summary(final_model)

cat("\nVIF for final model:\n")
print(vif(final_model))

# Final coefficients (use these to write the equation in Q4)
cat("\nFinal model coefficients:\n")
print(coef(final_model))

# Baseline categories (important for writing the equation with factors)
cat("\nBaseline categories (first level is baseline):\n")
cat("REGION baseline:", levels(housing_data$REGION)[1], "\n")
cat("TYPE baseline:", levels(housing_data$TYPE)[1], "\n")
cat("BALCONY baseline:", levels(housing_data$BALCONY)[1], "\n")

# Q5) Hypothesis testing on a single coefficient

# 1. View summary to pick a variable
# We will use 'AREA' as the example variable here.
# If AREA was removed in your Q4, change "AREA" below to another variable like "BALCONYYes".
print(summary(final_model))

target_variable <- "AREA"

# Extract coefficients table
coeffs <- summary(final_model)$coefficients

# 2. Get the specific values for the test
# Row name must match exactly how it appears in summary(final_model)
# Note: For factors, it might look like "BALCONYYes" or "REGIONStockholm"
beta_hat <- coeffs[target_variable, "Estimate"]
se_beta  <- coeffs[target_variable, "Std. Error"]
t_stat_R <- coeffs[target_variable, "t value"]  # The value R calculated
p_val    <- coeffs[target_variable, "Pr(>|t|)"]

# 3. Manual Calculation (to show your work as requested)
# Hypotheses:
# H0: beta_AREA = 0
# H1: beta_AREA != 0

# Test Statistic
t_calc <- beta_hat / se_beta

# Critical Value (Two-tailed, alpha = 0.05)
alpha <- 0.05
df_resid <- df.residual(final_model) # degrees of freedom
t_crit <- qt(1 - alpha/2, df = df_resid)

cat("\n--- Hypothesis Test for:", target_variable, "---\n")
cat("Estimated Slope (beta_hat):", beta_hat, "\n")
cat("Standard Error (SE):       ", se_beta, "\n")
cat("Calculated t-statistic:    ", t_calc, "\n")
cat("Critical t-value (qt):     ", t_crit, "\n")
cat("P-value:                   ", p_val, "\n\n")

# 4. Decision Rule
if (abs(t_calc) > t_crit) {
  cat("Conclusion: |t_calc| > t_crit. We REJECT the null hypothesis.\n")
  cat("The variable", target_variable, "is statistically significant at the 5% level.\n")
} else {
  cat("Conclusion: |t_calc| < t_crit. We FAIL TO REJECT the null hypothesis.\n")
  cat("The variable", target_variable, "is NOT statistically significant.\n")
}


# Q6) Prediction Interval (Specific House)

# 1. Define the new data points exactly as requested
# Note: Ensure "Stockholm", "Apartment", "Yes" match your factor levels in the data
prediction_data <- data.frame(
  AREA = 50,
  ROOMS = 2,
  REGION = "Stockholm",
  TYPE = "Apartment",
  BALCONY = "Yes"
)

# 2. Predict on the LOG scale (since model is log_price)
# interval = "prediction" accounts for irreducible error (individual variance)
log_pred_int <- predict(final_model, newdata = prediction_data, 
                        interval = "prediction", level = 0.95)
print(log_pred_int)

# 3. Transform back to regular price (SEK) using exp()
price_pred_int <- exp(log_pred_int)
print(price_pred_int)
cat(round(price_pred_int[2], 0), "SEK and", round(price_pred_int[3], 0), "SEK.\n")

# Q7) Confidence Interval (Average Price)
# 1. Predict on the LOG scale
# interval = "confidence" estimates the MEAN price for ALL such apartments
log_conf_int <- predict(final_model, newdata = prediction_data, 
                        interval = "confidence", level = 0.95)
print(log_conf_int)

# 2. Transform back to regular price (SEK)
price_conf_int <- exp(log_conf_int)
print(price_conf_int)
cat(round(price_conf_int[2], 0), "SEK and", round(price_conf_int[3], 0), "SEK.\n")
resamples = 1000 # number of iterations to perform
boot_means = numeric(resamples) # Empty vector to store the means 

# Loop through and store the means of the sample size 
for(i in 1:resamples) { 
  boot_sample = sample(alice_sample$wordlength, size = 500, replace = TRUE)
  boot_means[i] = mean(boot_sample)
}

# Find the 95% CI using percentiles 2.5% and 97.5% 
boot_ci = quantile(boot_means, probs = c(0.025, 0.975))

# Calculating CI through t-test
t_test_result = t.test(alice_sample$wordlength)
t_ci = t_test_result$conf.int # Extractign the CI

true_mean = mean(alice$wordlength) # True mean of word length

