/// Jacob Bell workshop and tutorial questions week 5

clear

cd "C:\Users\Jacob\OneDrive\AAMonash Economics\A_ETF5320 - Applied econometrics\Week 5"

import delimited "toy_data_2.csv"

des

browse

// Question 1 a) create new variable containing the observed outcome (Yi) and the individual treatment effect

gen Y_observed = (group_dummy*y1) + ((1-group_dummy)*y0)
gen delta = y1-y0

// 1b) Compute the ATE and the SDO. Is there any bias? Is it large in magnitude?
// Throughout, we measure bias as estimate−target, so the total bias of the SDO as an estimate of the ATE is SDO − ATE.

// ATE
mean delta
scalar ATE = _b[delta]

// SDO

mean Y_observed if group_dummy == 1
scalar avg_treat = _b[Y_observed]

mean Y_observed if group_dummy == 0
scalar avg_control = _b[Y_observed]

scalar SDO  = avg_treat - avg_control
scalar bias = SDO - ATE

display "ATE  = " ATE
display "SDO  = " SDO
display "Bias = " bias

// 1c)
clear

import delimited "toy_data_random.csv"

gen Y_observed = (group_random_dummy*y1) + ((1-group_random_dummy)*y0)
gen delta = y1-y0


// ATE
mean delta
scalar ATE = _b[delta]


mean Y_observed if group_random_dummy == 1
scalar avg_treat = _b[Y_observed]

mean Y_observed if group_random_dummy == 0
scalar avg_control = _b[Y_observed]

scalar SDO  = avg_treat - avg_control
scalar bias = SDO - ATE

display "ATE  = " ATE
display "SDO  = " SDO
display "Bias = " bias

// 1d)





// Question 2: Project STAR — Data and Balance Checks

// (a) Load the STAR data. What's the unit of observation? Which variable contains: (i) the (random) class assignment, (ii) the student's class grade, and (iii) the outcomes of interest?
// (i) star, (ii) student's class grade, (iii) reading and maths scores
clear

import delimited "star_data.csv", varnames(1)

des

browse

// (b) How many observations are there? Why so many?

// There are 46,392 observations, so that the sample size is sufficently large to relax MLR.5/6

// (c) Why are there so many NAs? What do they correspond to?

// The NAs are not applicable, they have not caputure data from that individual or the data was misplaced, survey error
// missing values because joined school later on or left school (schools being serveyed)


//(d) Keep only cases with no NAs.

foreach var of varlist _all {
    drop if `var' == "NA"
}

// (e) Let's check how well the randomization was done by doing balance checks. For grade 1, compute the average percentage of girls, African Americans, and free lunch qualifiers by treatment class. (The do file repeats this for grades 2 and 3 — you can check for yourself that the conclusion is the same.)

gen girl = (gender == "female")
gen afam = (ethnicity == "afam")
gen freelunch = (lunch == "free")

preserve
keep if grade == "1"

tabstat girl afam freelunch, by(star) stat(mean) 

restore

preserve
keep if grade == "2"

tabstat girl afam freelunch, by(star) stat(mean) 

restore

preserve
keep if grade == "3"

tabstat girl afam freelunch, by(star) stat(mean) 

restore

// Question 3: Project STAR — Estimating the ATE


// (a) Filter the dataset to only keep first graders and the small class and regular class groups.

keep if grade == "1"
drop if star == "regular+aide" 

// (b) Compute the average math score for both groups and the difference between the two.

gen small = (star == "small")

destring math, replace

summarize math if small == 1
summarize math if small == 0

sum math if star  == "small"
scalar define meansmall = r(mean)

sum math if star  == "regular"
scalar define meanreg = r(mean)

scalar sdo_q3 = meansmall - meanreg
display "SDO is = " as result sdo_q3

// (c) Create a dummy variable treatment equal to 1 if the student is in the treatment group (i.e. small class size) and 0 if in the control group (i.e. regular class size).



// (d) Regress math score on the treatment dummy variable. Are the results in line with part (b)?

reg math small
// yes they are

reg math small, robust

// (e) How do you interpret these coefficients?

// Being in a small class increases your math score by 12.65 marks
// The constant is the regular classes mean math test score


























