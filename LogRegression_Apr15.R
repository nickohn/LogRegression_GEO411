#Nick Ohnmeiss, GEO411, April 15th
#MTCARS REGRESSION
#Exploring the relationship between car weight and fuel efficiency

data(mtcars)

#look at the first 6 rows
head(mtcars)

plot(mtcars$wt, mtcars$mpg, 
     main = "Fuel Efficiency vs Car Weight", 
     xlab = "Weight (1000 lbs)", 
     ylab = "Miles per Gallon (mpg)")

#simple linear regression: mpg predicted by weight
m1 <- lm(mpg ~ wt, data = mtcars) #mpg ~ wt is read as: "mpg is modeled by wt" (y is modeled by x)
summary(m1)

#fitted vs residuals: Independence Assumption
#Random scatter around 0 = good fit
#Patterns or curves = model may be missing something
plot(m1$fitted.values, resid(m1),
     main = "Residuals: Linear Model",
     xlab = "Fitted Values",
     ylab = "Residuals")
abline(h = 0, col = "red")
#This model currently has a violation: U-shaped pattern


#Log transformation to mpg to address non-linearity ot heteroskedasticity
m2 <- lm(log(mpg) ~ wt, data = mtcars)
summary(m2)

#Check to see if the log transformation improved residual behavior
plot(m2$fitted.values, resid(m2),
     main = "Residuals: Log Model",
     xlab = "Fitted Values",
     ylab = "Residuals")
abline(h = 0, col = "red")

#Returns the intercept and slope from the log model
#Intercept: when weight is at zero pounds, the log of miles per gallon is 3.832
#Slope: for every one unit increase in weight, the miles per gallon decreases by 27%
coef(m2)

#R-squared for the linear model (predicting raw mpg) and transformed (predicting log-transformed mpg)
summary(m1)$r.squared
summary(m2)$r.squared
