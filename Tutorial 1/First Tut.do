
* Creating a working directory 
cd "C:\Users\Jacob\OneDrive\AAMonash Economics\A_ETF5320 - Applied econometrics\Week 1"

* Importing excel file in stata
* sheet("FRED Graph") is selecting the sheet name
* firstrow treats the first row of the excel data as variable names 
* clear replaces data in memory 
import excel "unemp_2005_2019.xls", sheet("FRED Graph") firstrow clear

* Views data editor (browse)
browse

* Save data into memory file and replace over writes existing dataset
save "unemp_2005_2019.dta", replace

* rename (rename variables)
rename DATE date
rename UNRATE unrate

* yes
gen year =  year(date)

browse

tab year if year > 2009

browse

bysort year: egen avg_unrate = mean(unrate)

browse

drop if year<2005 | year>2017

line avg_unrate year

scatter avg_unrate year

*importing .dta file
use "attend", clear

* sum gives you the summary statistics 
sum atndrte priGPA ACT

* Estimate the model (regression)
reg atndrte priGPA ACT

* Estimate the same model using only freshman students
reg atndrte priGPA ACT if frosh==1


* Plot the estimated relationship between atndrte and priGPA with the raw scatter plot of the data

graph twoway (lfit atndrte priGPA) (scatter atndrte priGPA)


help