###############################################
#
#   STAT6135 GENERALIZED LINEAR MODELS
#                 CW 6
#
###############################################

setwd("...") # set working dierectory
rm(list=ls()) # remove all objects

#------------------------------------------------------------------------------
# POISSON REGRESSION MODEL WITH CONTINUOUS COVARIATE
# CONSTANT EXPOSURE
#------------------------------------------------------------------------------

# Enter the data
words <- c(92,147,105,80,95,87,119,98,109,96)
weight <- c(30,75,25,50,50,50,80,25,50,10)
siblings <- c(0,1,1,0,0,0,1,1,1,0)

# Model with only an intercept
mod.null <- glm(words ~ 1, family = "poisson")
summary(mod.null)

# What is the expected value of the number of words under the null model?
exp(mod.null$coefficients)

# Alternatively, use the fitted values under the model produced by R
mod.null$fitted.values

# Model that includes the siblings variable
mod.siblings <- glm(words ~ siblings, family = "poisson")
summary(mod.siblings)

# Is the variable siblings significant in predicting the number of words?
# Check the z-test for the variable
# What is the expected increase in the number of words due to having siblings?
# Use the following command to answer the question
exp(mod.siblings$coefficients[2])

# Model including both the sibling and weight variables
mod.sw <- glm(words ~ siblings + weight, family = "poisson")
summary(mod.sw)

# expand.grid; the levels of the first variable vary fastest
expand.grid( c(1,2), c(1,2) )

# Now do the same with character vectors
Table <- expand.grid( c("aortic", "mitral"), c("<55", "55+") )
Table # Note that table with a lower case t is an R function, so it is better
	# to avoid using it as a variable name

# Construct a data frame with the factors, deaths and exposures
Table <- data.frame( Table, deaths = c(4,1,7,9), exposure = c(1259,2082,1417,1647) )
Table
names(Table)[1:2] <- c("valve", "age") # Name the factors
Table$rate <- Table$deaths / Table$exposure # Add rates to Table

attach(Table)

heart.valve.fit <- glm(deaths ~ valve + age + offset( log(exposure) ),
	family = "poisson")
summary(heart.valve.fit) # The residual deviance is the LRT (likelihood ratio test)
	# statistic

# To calculate the X^2 statistic, sum the squares of the Pearson residuals
sum( resid(heart.valve.fit, type = "pearson")^2 )

fitted.rate <- fitted(heart.valve.fit)/exposure
matrix(fitted.rate, ncol=2, byrow=T) # Look at the fitted rates as a matrix

#------------------------------------------------------------------------------
# MODEL SELECTION FOR POISSON MODELS FOR RATES
#------------------------------------------------------------------------------

heart.cons <- glm(deaths ~ 1 + offset( log(exposure) ), family = "poisson")
summary(heart.cons)

heart.age <- glm(deaths ~ age + offset( log(exposure) ), family = "poisson")
summary(heart.age)

anova(heart.cons, heart.age)

# P-value
1-pchisq(7.05, 1)

anova(heart.cons, heart.age, test="Chisq")

heart.age.valve <- glm(deaths ~ age + valve + offset( log(exposure) ),
	family = "poisson")
summary(heart.age.valve)
anova(heart.age, heart.age.valve, test = "Chisq")

#---------------------------------------------------------------------------------
# LUNG CANCER RATES EXAMPLE
#---------------------------------------------------------------------------------

rep(5, 3)
rep(1:3, 3:1) # "1" is repeated 3 times, then "2" twice and then "3" once

city <- factor( rep(c( "1", "2", "3", "4" ), 6 ) )
city # c( "1", "2", "3", "4" ) is repeated 6 times

age <- factor( rep( c("1", "2", "3", "4", "5", "6"), c(4, 4, 4, 4, 4, 4) ) )
age
# The first element of c("1", "2", "3", "4", "5", "6") is repeated 4 times, then
# the second, etc. Note that c(4, 4, 4, 4, 4, 4) could be replaced by rep(4, 6)

# Vector of cancer cases, 1st row, 2nd row, etc
cancer.cases <- c(11, 13, 4, 5, 11, 6, 8, 7, 11, 15, 7, 10, 10, 10, 11, 14, 11,
	12, 9, 8, 10, 2, 12, 7)

# Look at cancer cases as a matrix
matrix(cancer.cases, ncol = 4, byrow = T) # T is short for TRUE

# Vector of inhabitants, 1st row, 2nd row, etc
inhabitants <- c(3059, 2879, 3142, 2520, 800, 1083, 1050, 878, 710, 923, 895, 839,
	581, 834, 702, 631, 509, 634, 535, 539, 605, 782, 659, 619)

# Look at inhabitants as a matrix
matrix(inhabitants, ncol = 4, byrow = T)

apply( matrix(cancer.cases, ncol = 4, byrow = T), 1, sum ) # Calculate row sums
apply( matrix(cancer.cases, ncol = 4, byrow = T), 2, sum ) # Calculate column sums
apply( matrix(inhabitants, ncol = 4, byrow = T), 1, sum ) # Calculate row sums
apply( matrix(inhabitants, ncol = 4, byrow = T), 2, sum ) # Calculate column sums

# These row and column marginal totals are useful in checking that we have entered
# the data correctly

# Look at observed rates per 1000 as a matrix
matrix( cancer.cases / inhabitants * 1000, ncol = 4, byrow = T )

# Look at observed rates as a matrix, rounding to 2 decimal places
round( matrix( cancer.cases / inhabitants * 1000, ncol = 4, byrow = T ), 2 )

# CONSTANT RATES MODEL
lung.constant <- glm( cancer.cases ~ offset( log(inhabitants) ), family = "poisson" )
summary(lung.constant)

round( matrix( fitted(lung.constant), ncol = 4, byrow = T ), 2 )
round( matrix( fitted(lung.constant) / inhabitants * 1000, ncol = 4, byrow = T ), 2 )

# Calculate X^2 in two different ways
sum( residuals(lung.constant, type = "pearson")^2 )
sum( ( cancer.cases - fitted(lung.constant) )^2 / fitted(lung.constant) )

# AGE EFFECTS MODEL
lung.age <- glm( cancer.cases ~ age + offset( log(inhabitants) ),
	family = "poisson" )
summary(lung.age)

round( matrix( fitted(lung.age), ncol = 4, byrow = T ), 2 )
round( matrix( fitted(lung.age) / inhabitants * 1000, ncol = 4, byrow = T ), 2 )

X2.age <- sum( residuals(lung.age, type = "pearson")^2 ); X2.age
1-pchisq(X2.age, 18)

anova(lung.constant, lung.age, test = "Chisq")

# CITY EFFECTS MODEL
lung.city <- glm( cancer.cases ~ city + offset( log(inhabitants) ),
	family = "poisson" )
summary(lung.city)

X2.city <- sum( residuals(lung.city, type = "pearson")^2 ); X2.city

round( matrix( fitted(lung.city), ncol = 4, byrow = T ), 2 )
round( matrix( fitted(lung.city) / inhabitants * 1000, ncol = 4, byrow = T ), 2 )

# Compare the constant model with the city effects model
anova(lung.constant, lung.city, test = "Chisq")

AIC(lung.city)
AIC(lung.age)

# Model with age fits substantially better.

# ADDITIVE EFFECTS MODEL, intercept and age1 = 0 and city1 = 0
lung.additive.intercept1 <- glm( cancer.cases ~ age + city +
	offset( log(inhabitants) ), family = "poisson" )
summary(lung.additive.intercept1)

round( matrix( fitted(lung.additive.intercept1), ncol = 4, byrow = T ), 2 )
round( matrix( fitted(lung.additive.intercept1) /inhabitants * 1000, ncol = 4,
	byrow = T ), 2 )

anova(lung.age, lung.additive.intercept1, test = "Chisq")

# SATURATED MODEL

lung.saturated1 <- glm( cancer.cases ~ age * city + offset( log(inhabitants) ),
	family = "poisson" )
summary(lung.saturated1)

round( matrix( fitted(lung.saturated1), ncol = 4, byrow = T ), 2 )
round( matrix( fitted(lung.saturated1) / inhabitants * 1000, ncol = 4,
	byrow = T ), 2 )

# We can compare each model with the saturated model

anova(lung.constant, lung.saturated1, test = "Chisq")
anova(lung.city, lung.saturated1, test = "Chisq")
anova(lung.age, lung.saturated1, test = "Chisq")
anova(lung.additive.intercept1, lung.saturated1, test = "Chisq")


