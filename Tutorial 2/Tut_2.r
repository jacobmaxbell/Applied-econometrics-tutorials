## Jacob Bell tutorial 2 class is done with stata, but i am also doing in r

library('tidyverse')
library('wooldridge')
library('readxl')
library('zoo')
library('lmtest')

data(hprice1)

view(hprice1)

# A) Find the cheapest, most expensive, average, and median house prices in the sample
summary(hprice1)

# B) Estimate houisng price model (price = β0 + β1sqrf t + β2bdrms + u)

model <- lm(price ~ sqrft + bdrms, data = hprice1)
model

summary(model)

# C) What percentage of the variation in price is explained by square footage and number of bedrooms?

# 63.19% of the variation in price is explained by square footage and the number of beddrooms

# D) What is the estimated increase in price for a house with one more bedroom, holding square footage constant? Interpret the estimate

# $15,198.19 is the estimated increase in price for a house with one more bedroom holding square footage constant

# E) The first house in the sample has sqrf t = 2,438 and bdrms = 4. Find the predicted selling price for this house from the OLS regression line

hprice1$yhat <- predict(model)

first <- hprice1 %>%
  filter(
    sqrft == 2438,
    bdrms == 4
  )

predictions <- predict(model, first)
predictions

#  The estimated selling price is from the ols regression line is $354,605.30

# F) Now use the log of the housing price as the dependent variable to estimate the following model log(price) = β0 + β1sqrf t + β2bdrms + u

model_log <- lm(lprice ~ sqrft + bdrms, hprice1)

summary(model_log)

# G) What is the (approximate) predicted percentage increase in house price given an additional 100 square foot, keeping the number of bedroom constant?

# 0.0003794x100 = 0.03794 = 3.79%

# The predicted percentage increase in house price given an additional 100 square foot is 3.79%
