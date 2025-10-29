###############################################
#
#   STAT6135 GENERALIZED LINEAR MODELS
#                 CW 7
#
###############################################

setwd("...") # set working dierectory
rm(list=ls()) # remove all objects

#---------------------------------------------------------------------------------
# SEX BIAS IN ADMISSIONS EXERCISE
#---------------------------------------------------------------------------------

# As the factor values repeat, it is more practical to enter the data using the
# expand.grid function to create a data frame
# LETTERS[1:6] are the first 6 capital letters, i.e., A, B, C, D, E, F
berk.data <- expand.grid( admit = c("yes", "no"), sex=c("male", "female"),
	dept = LETTERS[1:6] )
berk.data

# Build a data frame by combining the existing data frame with a vector of counts
berk.data <- cbind.data.frame( berk.data, count = c(512, 313, 89, 19, 353, 207, 17,
	8, 120, 205, 202, 391,138, 279, 131, 244, 53,138, 94, 299, 22, 351, 24, 317) )
berk.data
attach(berk.data)

# Note that expand.grid automatically defines admit, sex and dept as factors with
# the levels ordered as given rather than alphabetically
attributes(admit); attributes(sex); attributes(dept)

# Display the counts in an array format
berk.table <- array( count, dim = c(2, 2, 6), dimnames =
	list( c("yes", "no"), c("male", "female"), LETTERS[1:6] ) )
berk.table

fit.mutual <- glm(count ~ admit + sex + dept, family = poisson)
summary(fit.mutual)

# Display rounded fitted values in an array format
fitted.mutual <- array( fitted(fit.mutual), dim = c(2, 2, 6), dimnames =
	list(admit = c("yes", "no"), sex = c("male", "female"), dept = LETTERS[1:6]) )
round(fitted.mutual, 2)

# Fitted.mutual is an array indexed as [admission, sex, department]
fitted.mutual[,,3] # Table of admit x sex | department = C
fitted.mutual[1,,] # Table of sex x department | admit = yes

apply(fitted.mutual, c(2), sum) # Marginal table of sex; could write 2 instead of c(2)
apply(fitted.mutual, c(1,3), sum) # Marginal table of admit and department
apply(fitted.mutual, c(2,3), sum) # Marginal table of sex and department

fitted <- fitted.mutual
# Function to calculate the odds ratio (OR)
or <- function(table) table[1,1] * table[2,2] / (table[1,2] * table[2,1])

# ORs in partial tables
tab <- fitted[,,1]; tab # Table sex and admission in Department A
or(tab)
tab <- fitted[,1,c(1,2)]; tab # Table admission and departments (A, B) for males
or(tab)

# ORs in marginal tables
tab <- apply(fitted.mutual, c(1,2), sum); tab # Marginal table sex and admission
or(tab)

# Under mutual independence, P(S|A,D) = P(S|A) = P(S|D) = P(S)
prop.table( apply(fitted, 2, sum) ) # Distribution of sex
prop.table( fitted[,,1], 1) # Distribution of sex given admission in department A
prop.table( apply(fitted, c(2,3), sum), 2 ) # Distribution of sex given department
prop.table( apply(fitted, c(1,2), sum), 1 ) # Distribution of sex given admission

fit.sa <- glm(count ~ sex + admit + dept + sex:admit, family = poisson)

# Recall that sex * admit is equivalent to sex + admit + sex:admit
# An alternative way to fit this model is by using the update function
# fit.sa <- update(fit.mutual, ~ . + admit:sex) # Add the admit:sex term
summary(fit.sa)
fitted.sa <- array( fitted(fit.sa), dim = c(2, 2, 6), dimnames =
	list( c("yes", "no"), c("male", "female"), LETTERS[1:6] ) )
round(fitted.sa, 2)

fitted <- fitted.sa

## Association between (A,S) and D
# Partial tables
tab <- fitted[,1,c(1,2)]; tab # Table admission and department (A,B) for males
or(tab)
tab <- fitted[1,,c(2,5)]; tab # Table sex and department (B,E) for admitted
or(tab)
# Marginal tables
tab <- apply(fitted, c(1,3), sum); tab # Marginal table admission and department
or(tab[,c(1,4)]) # OR comparing departments A and C.

## Association between A and S for different departments
# Partial tables
tab <- fitted[,,1]; tab # Table sex and admission in Department A
or(tab)
tab <- fitted[,,4]; tab #table sex and admission in Department D
or(tab)
# Marginal table
tab <- apply(fitted, c(1,2), sum); tab # Marginal table admission and sex
or(tab)
# All of them are the same.

prop.table(fitted[,,1]) # Joint distribution of sex and admission in Department A
prop.table(fitted[,,3]) # Joint distribution of sex and admission in Department C
prop.table( apply(fitted, c(1,2), sum) ) # Joint distribution of sex and admission

prop.table(apply(fitted, c(2,3), sum), 2) # Distribution of sex given department
prop.table( apply(fitted, 2, sum) ) # Distribution of sex
prop.table(apply(fitted, c(1,3), sum), 2) # Distribution of admission given department
prop.table( apply(fitted, 1, sum) ) # Distribution of admission

prop.table(apply(fitted, c(1,2), sum), 1) # Distribution of sex given admission
prop.table(apply(fitted, c(1,2), sum), 2) # Distribution of admission given sex

fit.da <- glm(count ~ admit + sex + dept + dept:admit, family = poisson)
summary(fit.da)
round( array( fitted(fit.da), dim = c(2, 2, 6), dimnames =
	list( c("yes", "no"), c("male", "female"), LETTERS[1:6] ) ), 2 )
fitted.da <- round( array( fitted(fit.da), dim = c(2, 2, 6), dimnames =
	list( c("yes", "no"), c("male", "female"), LETTERS[1:6] ) ), 2 )

fit.ds <- glm(count ~ admit + sex + dept + dept:sex, family = poisson)
summary(fit.ds)
round( array( fitted(fit.ds), dim = c(2, 2, 6), dimnames =
	list( c("yes", "no"), c("male", "female"), LETTERS[1:6] ) ), 2 )
fitted.ds <- round( array( fitted(fit.ds), dim = c(2, 2, 6), dimnames =
	list( c("yes", "no"), c("male", "female"), LETTERS[1:6] ) ), 2 )

fit.ds.da <- glm(count ~ dept*sex + dept*admit, family = poisson)
summary(fit.ds.da)
fitted.ds.da <- array( fitted(fit.ds.da), dim = c(2, 2, 6), dimnames =
	list( c("yes", "no"), c("male", "female"), LETTERS[1:6] ) )
round(fitted.ds.da,2)

fitted <- fitted.ds.da
tab <- fitted[,,1]; tab # Table sex and admission in Department A
or(tab)
tab <- fitted[,,4]; tab # Table sex and admission in Department D
or(tab)

tab <- apply(fitted, c(1,2), sum); tab # Marginal table admission and sex
or(tab)

tab <- fitted[1,,c(1,2)]; tab # Table sex and department (A,B) for admitted
or(tab)
tab <- fitted[2,,c(1,2)]; tab # Table sex and department (A,B) for not admitted
or(tab)
tab <- apply(fitted, c(2,3),s um); tab # Marginal table admission and department
or(tab[,c(1,2)])
tab <- fitted[1,,c(3,5)]; tab # Table sex and department (C,E) for admitted
or(tab)
tab <- fitted[2,,c(3,5)]; tab # Table sex and department (C,E) for not admitted
or(tab)
tab <- apply(fitted, c(2,3), sum); tab # Marginal table sex and department
or(tab[,c(3,5)])

tab <- fitted[,1,c(3,5)]; tab # Table admission and department (C,E) for males
or(tab)
tab <- fitted[,2,c(3,5)]; tab # Table admission and department (C,E) for females
or(tab)

fit.ds.sa <- glm(count ~ dept*sex + sex*admit, family = poisson)
summary(fit.ds.sa)
fitted.ds.sa <- array( fitted(fit.ds.sa), dim = c(2, 2, 6), dimnames =
list( c("yes", "no"), c("male", "female"), LETTERS[1:6] ) )
round(fitted.ds.sa, 2)

fit.sa.da <- glm(count ~ sex*admit + dept*admit, family = poisson)
summary(fit.sa.da )
fitted.sa.da <- array( fitted(fit.sa.da), dim = c(2, 2, 6), dimnames =
list( c("yes", "no"), c("male", "female"), LETTERS[1:6] ) )
round(fitted.sa.da, 2)

fit.all.pairs <- glm(count ~ (sex + dept + admit)^2, family = poisson)
summary(fit.all.pairs)
fitted.all.pairs <- array( fitted(fit.all.pairs), dim = c(2, 2, 6), dimnames =
list( c("yes", "no"), c("male", "female"), LETTERS[1:6] ) )
round(fitted.all.pairs, 2)

# All partial tables show association but this association is the same at all
# levels of the third variable

fitted <- fitted.all.pairs

# Partial tables of sex and Departments A and B for admitted and not admitted
tab <- fitted[1,,c(1,2)]; tab
or(tab)
tab <- fitted[2,,c(1,2)]; tab
or(tab)

# Partial tables of admission and sex for Departments C and E
tab <- fitted[,,3]; tab
or(tab)
tab <- fitted[,,5]; tab
or(tab)

# Partial tables of admission and Departments C and E for males and females
tab <- fitted[,1,c(3,5)]; tab
or(tab)
tab <- fitted[,2,c(3,5)]; tab
or(tab)

fit.saturated <- glm(count ~ dept*sex*admit, family = poisson)
summary(fit.saturated)
fitted.saturated <- array( fitted(fit.saturated), dim = c(2, 2, 6), dimnames =
	list( c("yes", "no"), c("male", "female"), LETTERS[1:6] ) )
# Notice that the saturated model fits the data perfectly
fitted.saturated - berk.table

# anova(model, fit.saturated, test = "LRT")

# Reconsider the model of sex and admission conditionally independent given department
# Investigate lack of fit using residual diagnostics

adj.residuals <- rstandard(fit.ds.da, type = "pearson")
round( array(adj.residuals, dim = c(2, 2, 6), dimnames =
	list (c("yes", "no"), c("male", "female"), LETTERS[1:6] ) ), 2 )

# Calculate observed odds ratios for each department
for(i in 1:6) print( berk.table[1,1,i] * berk.table[2,2,i] /
	(berk.table[1,2,i] * berk.table[2,1,i]) )

# Create new dataset excluding Department A
berk.data.new <- berk.data[berk.data$dept!= "A",]
# Fit the model sex and admission conditionally independent given department:
# dept*sex + dept*admit = dept*(sex + admit)
fit.ds.da.new <- glm(count ~ dept*sex + dept*admit, family = poisson, data=berk.data.new)
summary(fit.ds.da.new)
fit.saturated.new <- glm(count ~ dept*sex*admit, family = poisson, data=berk.data.new)
summary(fit.saturated.new)
anova(fit.ds.da.new, fit.saturated.new, test = "LRT")

# Understanding the association between sex, admissions and department (B to F)
obs <- array( berk.data.new$count, dim = c(2, 2, 5), dimnames =
list( c("yes", "no"), c("male", "female"), LETTERS[2:6] ) )
prop.table(apply(obs, c(1,3), sum), 2) # Distribution of admission given department
prop.table(apply(obs, c(2,3), sum), 2) # Distribution of sex given department
prop.table(apply(obs, c(1,2), sum), 2) # Distribution of admissions given sex
