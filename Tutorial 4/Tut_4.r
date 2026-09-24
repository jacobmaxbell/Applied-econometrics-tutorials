## Jacob Bell tutorial 4 class is done with stata, but i am also doing in r

library('tidyverse')
library('wooldridge')
library('readxl')
library('zoo')
library('lmtest')
library('car')
library('marginaleffects')
library('estimatr')

data(hprice1)

summary(hprice1)

model <- lm(price ~ sqrft + bdrms, hprice1)

model_log <- lm(lprice ~ sqrft + bdrms, hprice1)

summary(model)
summary(model_log)

# (a) Using hprice1, estimate equation (2). Based on these estimates,
# what is the effect of adding a 150 square-foot bedroom to a house on its price? Interpret this effect.
# [Hint: In decimal form, this is θ_1 = 150β1 + β2.]

sqft_150 <- predict(model_log, newdata = data.frame(sqrft = 150, bdrms = 1))

sqft_150

# The addition of a 150 sqrft bedroom to a house increases the price by 150*0.0003794*100 = 5.691% + 2.888% = 8.579%

# (b) Write β2 in terms of θ_1 and β1 and plug this into the log(price)
# equation and obtain a standard error for ˆθ_1 and use it to construct a 95% confidence interval for θ_1.

hprice1$sqrft150 <- hprice1$sqrft - 150 * hprice1$bdrms

model2_log <- lm(lprice ~ sqrft150 + bdrms, hprice1)

summary(model2_log)

# std.err =  0.0267675
# We are 95% cofident that each additional unit of sqrft150 will increase house price by between 3.26% and 13.90%

# (c) Suppose you are worried about heteroskedasticity in model (1) and indeed the homoskedasticity assumption does not hold.
# What does this mean for the usual standard errors reported in Stata?

# If the model is heteroskedastic then the estimators are biased make the standard t-tests f-tests and confidence intervals unreliable for hypothesis testings
# (need to add robust estimators to the regresssion)

# (d) Obtain the heteroskedasticity-robust standard errors for equation (1). Discuss any important differences with the usual standard errors.

rmodel <- lm_robust(price ~ sqrft + bdrms, hprice1, se_type = "HC1")

summary(rmodel)

# (e) Using the estimated model with heteroskedasticity-robust standard errors estimated in part (d), discuss the statistical significance of the estimates βˆ1 and βˆ2

# (f) Repeat part d) for equation (2). What does this example suggest about heteroskedasticity and the transformation used for the dependent variable?

rmodel_log <- lm_robust(lprice ~ sqrft + bdrms, hprice1, se_type = "HC1")

summary(rmodel_log)
