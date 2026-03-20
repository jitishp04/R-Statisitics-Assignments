# Assignment 1 – Group1 - dataset25.xlsx

# Install openxlsx to read Excel files
install.packages("openxlsx") 
install.packages("e1071")

# Load package for Excel import
library(openxlsx)
library(e1071)

# Import data 
housing_data = read.xlsx("dataset25.xlsx")

# Converting categorical variables to factors
housing_data$REGION  = factor(housing_data$REGION)
housing_data$TYPE    = factor(housing_data$TYPE)
housing_data$BALCONY = factor(housing_data$BALCONY)

head(housing_data)
str(housing_data)

# Q1. Analyse STARTING_PRICE:

summary(housing_data$STARTING_PRICE)
mean(housing_data$STARTING_PRICE)
median(housing_data$STARTING_PRICE)
quantile(housing_data$STARTING_PRICE, probs = c(0.25, 0.5, 0.75))
IQR(housing_data$STARTING_PRICE)
sd(housing_data$STARTING_PRICE)
min(housing_data$STARTING_PRICE)
max(housing_data$STARTING_PRICE)

# Making a histogram to see the distribution + skewness number
hist(housing_data$STARTING_PRICE,
     main = "Histogram of starting prices",
     xlab = "Starting price (SEK)",
     ylab = "Frequency")

skewness(housing_data$STARTING_PRICE) 

# Outliers using 1.5 * IQR rule
Q1_SP  <- quantile(housing_data$STARTING_PRICE, 0.25)
Q3_SP  <- quantile(housing_data$STARTING_PRICE, 0.75)
IQR_SP <- Q3_SP - Q1_SP

lower_bound_SP <- Q1_SP - 1.5 * IQR_SP
upper_bound_SP <- Q3_SP + 1.5 * IQR_SP

lower_bound_SP  
upper_bound_SP  

# High-price outliers above the upper bound
outliers_SP_high <- subset(housing_data, STARTING_PRICE > upper_bound_SP)
nrow(outliers_SP_high)                  
range(outliers_SP_high$STARTING_PRICE)  

# Making a Boxplot
boxplot(housing_data$STARTING_PRICE,
        ylab = "Starting price (SEK)",
        main = "Boxplot of starting prices")


# Q2. REGION vs TYPE (joint behaviour of two categorical variables)

# Contingency table of REGION (rows) x TYPE (columns)
tab_region_type <- table(housing_data$REGION, housing_data$TYPE)
tab_region_type

prop_region_type <- prop.table(tab_region_type, margin = 1)
prop_region_type

# Making a Barplot of housing type distribution by region (grouped bars)
barplot(t(prop_region_type),
        beside      = TRUE,
        legend.text = TRUE,
        main        = "Housing type distribution by region",
        xlab        = "Region",
        ylab        = "Proportion of listings")

# Q3: REGION vs AREA – boxplot + per-region summaries
boxplot(AREA ~ REGION, data = housing_data,
        main = "Distribution of Housing Area by Region",
        xlab = "Region",
        ylab = "Area (sq meters)",
        las = 1)

tapply(housing_data$AREA, housing_data$REGION, summary)

# Q4: STARTING_PRICE vs AREA – scatterplot + correlation
plot(housing_data$AREA, housing_data$STARTING_PRICE, 
     main = "Simple Regression line",
     ylab = "Starting Price (SEK)",
     xlab = "Area (sqm)")

correlation_value <- cor(housing_data$AREA, housing_data$STARTING_PRICE)
print(paste("Correlation coefficient:", round(correlation_value, 2)))


# Q5: simple linear regression STARTING_PRICE ~ AREA
correlation = cor(housing_data$STARTING_PRICE, housing_data$AREA)
correlation

simple_reg = lm(STARTING_PRICE ~ AREA, data = housing_data)
summary(simple_reg)
simple_reg$coefficients

plot(housing_data$AREA, housing_data$STARTING_PRICE, 
     main = "Simple Regression line",
     ylab = "Starting Price (SEK)",
     xlab = "Area (sqm)")
abline(simple_reg, col = "red")

# Q6: multiple linear regression
mult_reg = lm(STARTING_PRICE ~ REGION + TYPE + ROOMS + AREA + BALCONY,
              data = housing_data)
summary(mult_reg)
mult_reg$coefficients

# Q7. Predict prices for test.xlsx using the Q6 model

# Load the test data
test_data <- read.xlsx("test.xlsx") 

# Ensure categorical variables in test_data are factors 
# Ensuring they match the levels in the training model
  test_data$REGION  <- factor(test_data$REGION, levels = levels(housing_data$REGION))
  test_data$TYPE    <- factor(test_data$TYPE, levels = levels(housing_data$TYPE))
  test_data$BALCONY <- factor(test_data$BALCONY, levels = levels(housing_data$BALCONY))

# Predict values using the multiple regression model (mult_reg)
predicted_prices <- predict(mult_reg, newdata = test_data)

# Display the predictions
print("Predicted Starting Prices:")
print(predicted_prices)
