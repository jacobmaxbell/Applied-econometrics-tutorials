## Jacob Bell tutorial 6 class is done with stata, but i am also doing in r

library('tidyverse')
library('wooldridge')
library('readxl')
library('zoo')
library('lmtest')
library('car')
library('marginaleffects')
library('estimatr')
library('readxl')
library('readr')
library('haven')

nhis2009 <- read_dta("Tutorial 6/NHIS2009_tut.dta")

count(nhis2009)

# Part 1: The Effect of Health Insurance on Health (Pooled Regression Adjustment)

# (a) Find the mean difference in the health index of husbands with and without health insurance coverage
# (i.e., the SDO) using a simple regression. Is this difference statistically different from zero?
# The variable fml equals 1 for wives and 0 for husbands in the sample.

model <- lm_robust(
  hlth ~ hi,
  data = subset(nhis2009, fml == 0),
  weights = perweight,
  se_type = "HC1"
)

summary(model)

# Using Iv robust (will not work)
iv_model <- iv_robust(
  hlth ~ hi | z,
  data = subset(nhis2009, fml == 0),
  weights = perweight,
  se_type = "HC1"
)

summary(iv_model)

# (b) Do husbands with and without health insurance differ along key demographic dimensions including race,
# age, family size, education, employment status, and family income (variables nwhite age yedu famsize empl inc)?
