// Jacob Bell Tutorial 9 //

clear

cd "C:\Users\Jacob\OneDrive\AAMonash Economics\A_ETF5320 - Applied econometrics\Week 9"

use INJURY, clear

keep if ky == 1

des

browse

// Question 1 Find the average log(durat) for the four groups defined by afchnge and highearn and fill in the following table

mean ldurat if ky == 1 & afchnge == 1 & highearn == 1
mean ldurat if ky == 1 & afchnge == 1 & highearn == 0
mean ldurat if ky == 1 & afchnge == 0 & highearn == 1
mean ldurat if ky == 1 & afchnge == 0 & highearn == 0

regress ldurat i.afchnge##i.highearn

* simpler way to 2x2 table 
tabstat ldurat if afchnge==1, by(highearn)
tabstat ldurat if afchnge==0, by(highearn)

* Provide the means of the four groups
margins afchnge#highearn

margins highearn, dydx(afchnge)
margins afchnge, dydx(highearn)
margins highearn, dydx(afchnge)

*regression (slope is the difference between the two groups)
reg ldurat highearn if afchnge == 1
reg ldurat highearn if afchnge == 0


// Question 2 What is your DID estimate? Interpret it

* The DID estimate = 0.4471 - 0.2565 = 0.1906
* If the paralel trends hold then the policy change increased duration of leave from more genourous pay
* if the DID assumption holds?


// Question 3 Show that you can obtain the same DiD estimate, along with the standard error, using an OLS regression.
// (Write down the equation and estimate it using heteroskedasticity-robust standard errors.)

reg ldurat i.highearn##i.afchnge

reg ldurat i.highearn##i.afchnge, robust

* using regression DID = 0.1906 (rse = 0.069) statistically significant at 1%

// Question 4 What do you make of the small R-squared from this regression? Does this mean the equation is useless?

* The R-squared is 0.0207, this means this model explain 2.07% of log(durat)
* the r^2 is for prediction for the DID estimate it is about casulaity. 
* we care more about the significance of the DID coeffiecient 

// Question 5 What key assumption do we need to assume in order for the DiD estimator to be a consistent estimator of the causal effect we're after? (Explain this assumption in words)

* For the DID to be a consitent estimator we need 2 time periods and 2 groups (a control and a treatment)

** The key assumption is the parralel trend, and finding the treatment effect

// Question 6 MVD also added a variety of controls for gender, marital status, age, industry, and type of injury. This allows for the fact that the kinds of people and types of injuries may differ systematically by earning group across the two years. 

reg ldurat i.highearn##i.afchnge i.male i.married age indust injtype


// Re-estimate the equation in your answer for part (c) adding as control variables male, married and industry and injury type dummy variables, leaving out one category from each set. 

reg ldurat i.highearn##i.afchnge i.male i.married indust injtype

// How does the estimate on af chnge × highearn change? Is the estimate still statistically significant?

* The DID changes to 0.2249209, the difference increases.

*Sample size can effect the results 



