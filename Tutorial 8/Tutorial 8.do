// Tutorial 8
// Jacob

cd "C:\Users\Jacob\OneDrive\AAMonash Economics\A_ETF5320 - Applied econometrics\Week 8"
clear

use labsup, clear

// (a) Estimate the equation
// hours = β0 + β1kids + β2nonmomi + β3educ + β4age + β5age2 + β6black + β7hispan + u (1)
// by OLS and obtain the heteroskedasticity-robust standard errors. Interpret the coefficient on kids. Discuss its statistical significance.




reg hours kids nonmomi educ age agesq black hispan, robust




// (b) A variable that Angrist and Evans propose as an instrument is samesex, a binary variable equal to one if the first two children are the same biological sex. What do you think is the argument for why it is a relevant instrument for kids? (We discussed this in lecture so this should be a review).

the instrument explains the number if children


// (c) Run the regression
// kids on samesex, nonmomi, educ, age, age^2, black, hispan
// and see if the story from part (b) holds up. Use heteroskedasticity-robust standard errors. In particular, interpret the coefficient on samesex. How statistically significant is samesex?

// 1sls instrument explain regressor kids
reg kids samesex nonmomi educ age agesq black hispan, robust
// relevance is there, statisticaly significance
// don't forget about the controls 

// (d) Can you think of mechanisms by which samesex is correlated with u in the structural equationin part (a) (i.e., violation of exogeneity requirement)? It is fine to assume that biological sex is randomly determined.

** what is in the error term that we have have not been -- socio economic status -- parents alive -- culture 


// (e) Is it legitimate to check for exogeneity of samesex by adding it to the regression in part (a) and testing its significance? Explain
** the shortcut is not going to work 


// (f) Using samesex as an IV for kids, obtain the IV estimates of the equation in part (a), with heteroskedasticity-robust standard errors. How does the kids coefficient compare with the OLS estimate? Is the IV estimate precise?
ivregress 2sls hours nonmomi educ age agesq black hispan (kids = samesex), r

** look at the point estimator

// (g) Now, consider adding multi2nd, an indicator equal to 1 if a woman's second birth is a twin, as another instrument for kids. What do you think is the argument for why multi2nd is a relevant instrument for kids?



// (h) State the exogeneity conditions that need to be satisfied for samesex and multi2nd to be valid instruments for kids.



// (i) Obtain the heteroskedasticity-robust F statistic for the joint significance of samesex and multi2nd in the first-stage regression, including all the covariates from part (a). Determine whether they are jointly sufficiently strong predictors of kids using the unit's rough introductory benchmark.

reg kids samesex multi2nd nonmomi educ age agesq black hispan, robust

test (samesex = 0) (multi2nd = 0)


// (j) Using samesex and multi2nd both as instruments for kids, with heteroskedasticity-robust standard errors, how does this new IV (or 2SLS) estimate compare with the OLS and IV estimates from the previous parts?


ivregress 2sls hours nonmomi educ age agesq black hispan (kids = samesex multi2nd), r




