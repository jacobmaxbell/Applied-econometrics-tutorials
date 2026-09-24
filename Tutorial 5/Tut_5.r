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

head(star_data)

view(star_data)

summary(star_data)

# (b) How many observations are there? Why so many?

# (c) Why are there so many NAs? What do they correspond to?

# (d) Keep only cases with no NAs

# (e) Let's check how well the randomization was done by doing balance checks. For grade 1, compute the average percentage of girls, African Americans, and free lunch qualifiers by treatment class.
# (The do file repeats this for grades 2 and 3 — you can check for yourself that the conclusion is the same.)

# Question 3: Project STAR — Estimating the ATE

# (a) Filter the dataset to only keep first graders and the small class and regular class groups

# (b) Compute the average math score for both groups and the difference between the two

# (c) Create a dummy variable treatment equal to 1 if the student is in the treatment group (i.e. small class size) and 0 if in the control group (i.e. regular class size).

# (d) Regress math score on the treatment dummy variable. Are the results in line with part (b)?

# (e) How do you interpret these coefficients?
