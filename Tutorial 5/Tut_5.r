## Jacob Bell tutorial 5 class is done with stata, but i am also doing in r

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


# Question 2: Project STAR — Data and Balance Checks
# (a) Load the STAR data. What's the unit of observation? Which variable contains: (i) the (random) class assignment,
# (ii) the student's class grade, and (iii) the outcomes of interest?

star_data <- read.csv("Tutorial 5/star_data.csv")

# (i) star, (ii) student's class grade, (iii) reading and maths scores


