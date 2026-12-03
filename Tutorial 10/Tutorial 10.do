**** Jacob Bell ****
**** Tutorial 10 ***

cd "C:\Users\Jacob\OneDrive\AAMonash Economics\A_ETF5320 - Applied econometrics\Week 10"

import excel "TaxRelief.xlsx", firstrow clear

des

browse

// (a) Create the following dummy variables Post, Eligible

gen post = (year>=2014)

gen eligible = (children>0)

reg employed post if eligible, robust
* We can conclude that the increase in the employment rate that amoung women who have a child are benifiting ATT (Avg. treatment effect of treatment)



// (b)  Construct a difference-in-differences estimate of the effect of the tax relief policy on the probability of employment of single women with children. Show your calculation using the average quantities for the four groups

mean employed if (post==0 & eligible==0)
mean employed if (post==0 & eligible==1)
mean employed if (post==1 & eligible==0)
mean employed if (post==1 & eligible==1)

// (c) Verify that you can get the same DID estimate by running a regression with heteroskedasticity-robust standard errors and comment on the statistical significance of your DiD estimate.

reg employed i.eligible##i.post, robust 

* Only time there will be a difference if there are other control variables


// (d) Under what assumption is the DiD a consistent estimator of the effect of tax relief on the employment of single women with children? (Describe this assumption in the context of this question.)

* Parallel trend assumption





// (e) Compute the proportion of employed women with children for every year in the sample. Also compute the proportion of employed women with no children for every year in the sample. Make a plot with year on the x-axis and proportion of employed women on the y-axis, and show your computed proportions with two separate lines one for women with children and one for women with no children. Comment on the parallel trend assumption by considering an appropriate part of this plot

egen mean = mean(employed), by(year eligible)

twoway connected mean year if eligible == 0 ///
||	   connected mean year if eligible == 1 /// 
, legend(order(1 "Single Women No Children" 2 "Single Women Children"))


// (f)  Use the DiD strategy to test that the trends in the probability of employment from 2011 to 2012 and from 2012 to 2013 for women with children were parallel to trends for women with no children. Use heteroskedasticity-robust standard errors.

gen post_placebo = (year>=2012)

reg employed post_placebo##eligible if year<2014, robust




















