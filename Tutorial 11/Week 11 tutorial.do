** Jacob Bell ***
** Week 11 tutorial **

clear

cd "C:\Users\Jacob\OneDrive\AAMonash Economics\A_ETF5320 - Applied econometrics\Week 11"

use MROZ, clear

describe

misstable summarize

* (a) Estimate a logit model for labor force participation of married women whereby you include nwifeinc, educ, exper, age, kidslt6, and kidsge6 as explanatory variables. Report the estimated logit model.

logit inlf nwifeinc educ exper age kidslt6 kidsge6


* (b) Using an appropriate command in Stata, find the median of each of the observed characteristics of the married women in the sample. Using those and the logit model estimated in the previous part, predict the probability of labor force participation of a married woman with median characteristics. If you were asked to predict if this person will be employed or not (a yes or no answer), what would your prediction be?

sum	nwifeinc educ exper age kidslt6 kidsge6, detail

tab kidslt6

* (c) Estimate the marginal effect of having one child less than six (compared to no children less than six) on the probability of labor force participation for a woman with otherwise median characteristics. Be sure to provide an interpretation of the marginal effect estimate.


* (d) Estimate the marginal effect of having a second child younger than six on the probability of labor force participation for a woman with otherwise median characteristics. Be sure to provide an interpretation of the marginal effect estimate.

margins, at(nwifeinc=17.7 educ=12 exper=9 age=43 kidslt6=(0 1 2) kidsge6=1)

matrix est= r(b)
matrix list est

* (e) Compute the estimated marginal effect of an increase in non-wife income on the probability of the labor force participation of a married woman with median characteristics.

// you must pick the right formula. steepness at her score x change in score

* -0.0048 -0.48 percentage points

margins, dydx(nwifeinc) at(nwifeinc=17.7 educ=12 exper=9 age=43 kidslt6=0 kidsge6=1)

* (f) Estimate the average marginal effect (or average partial effect) of an increase in non-wife income on the probability of labor force participation. Be sure to provide an interpretation of the average marginal effect estimate.

margins, dydx(nwifeinc)




// e and f continous regressor














































* (a) Estimate a logit model for labor force participation of married women whereby you include nwifeinc, educ, exper, age, kidslt6, and kidsge6 as explanatory variables. Report the estimated logit model.

logit inlf nwifeinc educ exper age kidslt6 kidsge6
estimates store logit1

* (b) Using an appropriate command in Stata, find the median of each of the observed characteristics of the married women in the sample. Using those and the logit model estimated in the previous part, predict the probability of labor force participation of a married woman with median characteristics. If you were asked to predict if this person will be employed or not (a yes or no answer), what would your prediction be?

tabstat nwifeinc educ exper age kidslt6 kidsge6, statistics(median)

margins, at((median) nwifeinc educ exper age kidslt6 kidsge6)

* (c) Estimate the marginal effect of having one child less than six (compared to no children less than six) on the probability of labor force participation for a woman with otherwise median characteristics. Be sure to provide an interpretation of the marginal effect estimate.

margins, at(kidslt6=(0 1) (median) nwifeinc educ exper age kidsge6) post
lincom _b[2._at] - _b[1._at]

margins, at((median) nwifeinc educ exper age kidsge6) dydx(i.kidslt6)

* (d) Estimate the marginal effect of having a second child younger than six on the probability of labor force participation for a woman with otherwise median characteristics. Be sure to provide an interpretation of the marginal effect estimate.

estimates restore logit1
margins, at(kidslt6=(1 2) (median) nwifeinc educ exper age kidsge6) post
lincom _b[2._at] - _b[1._at]

* (e) Compute the estimated marginal effect of an increase in non-wife income on the probability of the labor force participation of a married woman with median characteristics.

estimates restore logit1
margins, dydx(nwifeinc) at((median) nwifeinc educ exper age kidslt6 kidsge6)


* (f) Estimate the average marginal effect (or average partial effect) of an increase in non-wife income on the probability of labor force participation. Be sure to provide an interpretation of the average marginal effect estimate.

estimates restore logit1
margins, dydx(nwifeinc)


