* Jacob Bell tutorial 2 questions for ETF5320 Applied Econometrics

* Use hprice1 to load the data set
 use hprice1, clear

* Short for describe to get a look at the variables properties in the data set hprice1
des

* A) Find the cheapest, most expensive, average, and median house prices in the sample
sum price, detail

* (Min) $111,000 , (Max) $725,000 , (Avg) $293,546 and (median) $265,500 hous prices
		
* B) Estimate houisng price model (price = β0 + β1sqrf t + β2bdrms + u)

reg price sqrft bdrms  
etable, showstars

* C) What percentage of the variation in price is explained by square footage and number of bedrooms?

* 63.19% of the variation in price is explained by square footage and the number of beddrooms

* D) What is the estimated increase in price for a house with one more bedroom, holding square footage constant? Interpret the estimate

* $15,198.19 is the estimated increase in price for a house with one more bedroom holding square footage constant

* E) The first house in the sample has sqrf t = 2,438 and bdrms = 4. Find the predicted selling price for this house from the OLS regression line

browse

list yhat in 1

margins, at(sqrft=2438 bdrms=4)

* The estimated selling price is from the ols regression line is $354,605.30


* F) Now use the log of the housing price as the dependent variable to estimate the following model log(price) = β0 + β1sqrf t + β2bdrms + u 

reg lprice sqrft bdrms  
etable, showstars

* G) What is the (approximate) predicted percentage increase in house price given an additional 100 square foot, keeping the number of bedroom constant?

* 0.0003794x100 = 0.03794 = 3.79%

* The predicted percentage increase in house price given an additional 100 square foot is 3.79%

// questions done on 3/8/26 need to check back and do in R studio

