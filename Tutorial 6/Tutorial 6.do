// tutorial 6
// Jacob Bell

clear

cd "C:\Users\Jacob\OneDrive\AAMonash Economics\A_ETF5320 - Applied econometrics\Week 6"

// Part 1: The Effect of Health Insurance on Health (Pooled Regression Adjustment)

use NHIS2009_tut, clear

des

// (a) Find the mean difference in the health index of husbands with and without health insurance coverage (i.e., the SDO) using a simple regression. Is this difference statistically different from zero? The variable fml equals 1 for wives and 0 for husbands in the sample.

reg hlth hi if fml==0 [aw=perweight], robust




// (b) Do husbands with and without health insurance differ along key demographic dimensions including race, age, family size, education, employment status, and family income (variables nwhite age yedu famsize empl inc)?

tabstat nwhite age yedu famsize empl inc if fml==0 [aw=perweight], by(hi) statistics(mean)
** h1 == 1 is insured 
** by(group)


// (c) Do you think the SDO from part (a) is a good or poor measure of the average causal effect of health insurance on health for husbands? Why or why not? If not, which direction (positive or negative) would you expect the bias to go and why?

** No code for this section

** Positive selection bias

** Adverse selection could contribute to negative bias

// (d) It is possible that the difference in health between those with and without health insurance coverage may be smaller if we compare across groups that are more homogeneous. Is the difference between the health of husbands with and without health insurance coverage significantly different from zero if you restrict to men who:

** For loop
foreach var of varlist nwhite age yedu famsize empl inc {
	reg `var' hi if fml==0 [aw=perweight], robust 
}

*** Conditioning

/// are employed?

reg hlth hi if fml==0 & empl==1 [aw=perweight], robust

/// are employed and have at least 12 years of education?

reg hlth hi if fml==0 & empl==1 & yedu>=12 [aw=perweight], robust

/// are employed, have at least 12 years of education, and earn income of at least $80,000?

reg hlth hi if fml==0 & empl==1 & yedu>=12 & inc>=80000 [aw=perweight], robust


// (e) We can also show this by using multiple regressions and adding controls. Starting with your regression from part (a) above, sequentially add controls for age (age), years of education (yedu), and income (inc). Does any set of controls eliminate the difference in health between insured and uninsured? Explain how the results change as you add controls and what changes in the estimates as you add more controls might mean.

reg hlth hi age if fml==0 [aw=perweight], robust

reg hlth hi age yedu if fml==0 [aw=perweight], robust

reg hlth hi age yedu inc if fml==0 [aw=perweight], robust

** These variables are important cofounders
** higher income more likely to be able to afford health insurance, eat healthy, time for exercise, purchase better health care 

// (f) After controlling for age, years of education, and income, do you think the unconfoundedness assumption (or conditional independence assumption) is plausible? Discuss in class

** Potential no code just a worded answer discusion

** lifestyle does not show up in the data set and might effect whether they take up health insurance or healthy eating

** Potential collecting more data will help reduce the selection bias

// Part 2: Full Regression Adjustment and the Linear Probability Model

use jtrain98.dta, clear

des

browse
// (a) What percentage of workers was unemployed throughout 1998, after the job training program? How does this compare with the percentage unemployed throughout 1995?

sum unem98 unem96,d 

// (b) Run the simple regression unem98 on train. How do you interpret the coefficient on train? Is it statistically significant? Does it make sense to you?

reg unem98 train, robust
etable, showstars showstarsnote

// (c) Add to the regression in part (b) the explanatory variables (or covariates) earn96, educ, age and married. Now interpret the estimated training effect. Why does it differ so much from that in part (b)?

reg unem98 train earn96 educ age married, robust
etable, showstars showstarsnote

// (d) Now perform full regression adjustment and interpret the result.

teffects ra (unem98 earn96 educ age married) (train)









































