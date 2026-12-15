rm(list = ls())

options (scipen = 999)

library(tidyverse)
library(broom)
library(effectsize)
library(rstatix)
library(car)
library(lmtest)
library(BayesFactor)

setwd("C:/Users/HP Envy/OneDrive - University of Reading/Year 3/Advanced data analytics/Week 3")


stores <- read_csv("MM333_week3_regression.csv", show_col_types = FALSE) %>%
  mutate(region = factor(region, levels = c("South", "North", "East", "West")))


# Examine the structure of the dataset
glimpse(stores)
# Obtain descriptive statistics
summary(stores)
# Count the number of observations
nrow(stores)
# Count the number of stores in each region
table(stores$region)
# Check for missing values
colSums(is.na(stores))
# Check for duplicate store IDs
sum(duplicated(stores$store_id))


# scatterplot
ggplot(stores, aes(x = advertising_spend_k,
                   y = sales_revenue_k)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Advertising Expenditure and Sales Revenue",
    x = "Advertising expenditure (£1,000s)",
    y = "Sales revenue (£1,000s)"
  ) +
  theme_minimal()


# Fit the simple linear regression model
simple <- lm(
  sales_revenue_k ~ advertising_spend_k,
  data = stores
)

# Examine the regression results
summary(simple)

# Display the regression results
summary(simple)

# Obtain 95% confidence intervals
confint(simple, level = 0.95)


# Making predictions

# Create a new observation
new_store <- data.frame(
  advertising_spend_k = 15
)

# Predict sales revenue
predict(simple, newdata = new_store)

# Obtain a 95% confidence interval
predict(
  simple,
  newdata = new_store,
  interval = "confidence",
  level = 0.95
)
# Obtain a 95% prediction interval
predict(
  simple,
  newdata = new_store,
  interval = "prediction",
  level = 0.95
)

# Checking Assumptions for Simple Linear Regression

# Examine the residuals versus fitted values plot
plot(simple, which = 1)

#Checking the independence of errors
# Load the required package
library(car)
# Perform the Durbin-Watson test
durbinWatsonTest(simple)



#Normality of Residuals
# Examine the Q-Q plot
plot(simple, which = 2)

# Option with 95%CI
qqPlot(simple$residuals)

# Perform the Shapiro-Wilk test
shapiro.test(simple$residuals)


#Checking Homoscedasticity

# Examine the Scale-Location plot
plot(simple, which = 3)

# Load the required package
library(lmtest)

# Perform the Breusch-Pagan test
bptest(simple)

#Checking for Influential Observations

# Examine Cook's distance
plot(simple, which = 4)

# Calculate Cook's distance for each observation
cooks_d <- cooks.distance(simple)

# Calculate the screening threshold
threshold <- 4 / nobs(simple)

# Display the threshold
threshold

# Identify observations exceeding the threshold
which(cooks_d > threshold)


#Fitting a Multiple Linear Regre# Fit the multiple regression model
multiple <- lm(
  sales_revenue_k ~ advertising_spend_k + region,
  data = stores
)

# Examine the regression results
summary(multiple)

# Obtain 95% confidence intervals
confint(multiple)



#Comparing Simple and Multiple Regressions

# Compare R-squared and adjusted R-squared
summary(simple)$r.squared
summary(multiple)$r.squared

summary(simple)$adj.r.squared
summary(multiple)$adj.r.squared

# Compare AIC
AIC(simple, multiple)


# Checking assumptions for Multiple Regression

# Examine the residuals versus fitted values plot
plot(multiple, which = 1)

#Checking the independence of errors

# Perform the Durbin-Watson test
durbinWatsonTest(multiple)



#Normality of Residuals
# Examine the Q-Q plot
plot(multiple, which = 2)

# Option with 95%CI
qqPlot(multiple$residuals)

# Perform the Shapiro-Wilk test
shapiro.test(multiple$residuals)


#Checking Homoscedasticity

# Examine the Scale-Location plot
plot(multiple, which = 3)

# Perform the Breusch-Pagan test
bptest(multiple)


#Checking for Influential Observations

# Examine Cook's distance
plot(multiple, which = 4)

# Calculate Cook's distance for each observation
cooks_d <- cooks.distance(multiple)

# Calculate the screening threshold
threshold <- 4 / nobs(multiple)

# Display the threshold
threshold

# Identify observations exceeding the threshold
which(cooks_d > threshold)


# Checking multicollinearity

# Calculate VIF
library(car)

vif(multiple)

# Step-wise Regression

# Fit the full multiple regression model
full <- lm(
  sales_revenue_k ~ advertising_spend_k +
    region +
    store_size_sq_m +
    training_hours +
    wait_time_minutes,
  data = stores
)

# Examine the regression results
summary(full)

# Obtain the AIC
AIC(full)


# Perform bidirectional stepwise regression
selected <- step(
  full,
  direction = "both",
  trace = 1
)

# Display the final model
formula(selected)

# Examine the regression results
summary(selected)

#Comparing Regression Models

# Compare AIC values
AIC(simple, multiple, full, selected)

# Create a summary table
model_comparison <- tibble(
  Model = c("Simple", "Multiple", "Full", "Stepwise"),
  R_squared = c(
    summary(simple)$r.squared,
    summary(multiple)$r.squared,
    summary(full)$r.squared,
    summary(selected)$r.squared
  ),
  Adjusted_R_squared = c(
    summary(simple)$adj.r.squared,
    summary(multiple)$adj.r.squared,
    summary(full)$adj.r.squared,
    summary(selected)$adj.r.squared
  ),
  AIC = c(
    AIC(simple),
    AIC(multiple),
    AIC(full),
    AIC(selected)
  )
)

# Display the comparison
model_comparison


# Check the number of observations
nobs(simple)
nobs(multiple)
nobs(full)
nobs(selected)

