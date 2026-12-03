// Jacob Bell //

// Tutorial 3  Questions //

clear

cd "C:\Users\Jacob\OneDrive\AAMonash Economics\A_ETF5320 - Applied econometrics\Week 3"

use wage2, clear

// a) Estimate the following model and provide the result output from Stata
// log(wage) = β0 + β1educ + β2exper + β3tenure + β4married + β5black + β6south + β7urban + u 

// log vs levels is percentage change

reg lwage educ exper tenure married black south urban 
etable, showstars

// b) Holding other factors fixed, what is the approximate difference in monthly salary between Black and non-Black people? Is this difference statistically significant?

// the approximate difference is 18.83% difference between black and non-black it is statistically significant

// c) Add the variables exper2 and tenure2 to the equation and show that they are jointly insignificant at even the 20% level

gen exper2 = exper * exper
gen tenure2 = tenure * tenure

reg lwage educ exper tenure married black south urban exper2 tenure2
etable, showstars

test exper2 tenure2
// F-stat = 0.2260 jointly insignificant

// d) Extend the original model to allow the return to education to depend on race and test whether the return to education does depend on race

gen educ_black = educ*black


reg lwage educ exper educ_black tenure married black south urban
etable, showstars

// educ_black    -0.023  (0.020)   not significant
                           
// e) Again, start with the original model, but now allow wages to differ across four groups of people: 
// married and Black, married and non-Black, single and Black, and single and non-Black. 

gen married_black = married * black
gen married_nblack = married * 1.black
gen single_black = 1.married * black
gen single_nblack = 1.married * 1.black

reg lwage educ exper tenure married black south urban married_black 
etable, showstars

// What is the estimated wage differential between married Black and married non-Black individuals? 

// runs linear combination and interpreted as the percentage difference between married + black and non-married + non-black
lincom black + married_black
test black + married_black=0

//

reg lwage educ exper tenure i.married##i.black south urban 

lincom 1.black + 1.married#1.black

// Is this difference statistically significant? yes P>|t| = 0.000 coef = -0.179





