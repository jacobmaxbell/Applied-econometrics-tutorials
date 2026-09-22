## Jacob Bell tutorial 3 class is done with stata, but i am also doing in r

library('tidyverse')
library('wooldridge')
library('readxl')
library('zoo')
library('lmtest')
library('car')
library('marginaleffects')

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

hist(hprice1$price, breaks = 100, freq = FALSE)
hist(hprice1$lprice, breaks = 100, freq = FALSE)
