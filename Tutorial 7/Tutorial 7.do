** Tutorial 7 **
** Jacob bell

clear

cd "C:\Users\Jacob\OneDrive\AAMonash Economics\A_ETF5320 - Applied econometrics\Week 7"



// Question 2

use WAGE2, clear

des

codebook lwage educ brthord

assert _N == 935
confirm variable brthord

// (a) Estimate Equation 2 (below) by OLS and report the estimated regression in equation form. Provide robust standard errors in parentheses. Interpret the result.

reg lwage educ, robust

// (b) The variable brthord is birth order (brthord is one for a first-born child, two for a second-born child, and so on). 
// Explain why educ and brthord might be negatively correlated. 
// Regress educ on brthord to determine whether there is a statistically significant negative correlation.

reg educ brthord, robust
count if missing(brthord)

// (c) Use brthord as an instrument for educ in Equation 2. Report and interpret the results. 
// Reestimate the OLS regression using the same observations as the IV regression and compare the two estimates

ivregress 2sls lwage (educ=brthord), robust
estimates store IV
gen byte iv_sample = e(sample)
estat firststage

// reestimating
reg lwage educ if iv_sample, r
estimates store OLS_same_sample

estimates table OLS_same_sample IV, b(%9.4f) se(%9.4f) stats(N)



// (d) Do you think birth order is a valid instrument?

// compare with ols 

// Yes brthord is a valid instrument as it is statistically significant at 1% and a positive confidence interval
// family size and parental resources 

// the IV should be good as randomly assigned so that there is not else impacting 


// 
// you cannot test exogenetity 






