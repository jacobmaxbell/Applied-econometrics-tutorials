## Jacob Bell tutorial 3 class is done with stata, but i am also doing in r

library('tidyverse')
library('wooldridge')
library('readxl')
library('zoo')
library('lmtest')

data(wage2)

summary(wage2)

model <- lm(lwage ~ educ + exper + tenure + married + black + south + urban, wage2)

summary(model)