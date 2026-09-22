## Jacob Bell tutorial 3 class is done with stata, but i am also doing in r

library('tidyverse')
library('wooldridge')
library('readxl')
library('zoo')
library('lmtest')
library('car')
library('marginaleffects')

data(wage2)

summary(wage2)

model <- lm(
  lwage ~ educ + exper + tenure + married + black + south + urban,
  wage2
)

summary(model)

# b) Holding other factors fixed, what is the approximate difference in monthly salary between Black and non-Black people? Is this difference statistically significant?

# the approximate difference is 18.83% difference between black and non-black it is statistically significant

# c) Add the variables exper2 and tenure2 to the equation and show that they are jointly insignificant at even the 20% level

wage2$exper2 <- wage2$exper^2
wage2$tenure2 <- wage2$tenure^2

head(wage2)

model2 <- lm(
  lwage ~ educ +
    exper +
    tenure +
    married +
    black +
    south +
    urban +
    exper2 +
    tenure2,
  wage2
)

summary(model2)

linearHypothesis(model2, c("exper2 = 0", "tenure2 = 0"))

# F-stat = 0.2260 jointly insignificant

# d) Extend the original model to allow the return to education to depend on race and test whether the return to education does depend on race

wage2$educ_black <- wage2$educ * wage2$black

model3 <- lm(
  lwage ~ educ + exper + educ_black + tenure + married + black + south + urban,
  wage2
)

summary(model3)


# e) Again, start with the original model, but now allow wages to differ across four groups of people: married and Black, married and non-Black, single and Black, and single and non-Black.

wage2$married_black <- wage2$married * wage2$black

model4 <- lm(
  lwage ~ educ +
    exper +
    tenure +
    married +
    black +
    married_black +
    south +
    urban,
  wage2
)

summary(model4)

#  What is the estimated wage differential between married Black and married non-Black individuals?

# runs linear combination and interpreted as the percentage difference between married + black and non-married + non-black

# Compute the linear combination: wt + 0.5*hp
# (This tests if the combination equals 0)

hypotheses(model4, "black + married_black = 0")

# Is this difference statistically significant? yes P>|t| = 0.000 coef = -0.179
