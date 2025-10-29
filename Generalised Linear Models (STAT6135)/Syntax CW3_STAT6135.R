###############################################
#
#   STAT6135 GENERALIZED LINEAR MODELS
#                 CW 3
#
###############################################

setwd("...") # set working dierectory
rm(list=ls()) # remove all objects

#--------------------------------------------------------------------------------
# PREMIER LEAGUE GOALS
#--------------------------------------------------------------------------------

## DATA INPUT AND SIMPLE CALCULATIONS

# Put the counts into the vector goals and sum it to obtain the total
goals <- c(992,1001,1000,1012,975,944,931,1002,942,1053,1063,1066,1063,1052,975,
            1026,1064,1018)
# "c" means "combine"
sum(goals)

# Divide each count by the total, multiply by 100 and display rounded percentage
percent.goals <- goals / sum(goals) * 100
round( percent.goals, digits = 1 )

# Check if rounded percentages sum to 100.0%
sum( round( percent.goals, digits = 1 ) )

# Using the automatic functions in R
table(goals)
round(prop.table(goals), 4)

## PLOTS OF FREQUENCY DISTRIBUTION AND PERCENTAGE DISTRIBUTION

# Use the sequence operator, a colon (:), to generate 0, 1, ..., 17
season <- 0:17

# Plot frequency distribution of goals by season with dotted horizontal line for
# expected number of goals assuming the equiprobability model is true
# abline adds a line to a plot; here a horizontal line of line type 2 (lty = 2 is
# a dotted line)
# h = vector of y-coordinates for horizontal lines across plot, here just one line
expected.goals <- sum(goals) / length(goals)
plot( season, goals )
abline( h =  expected.goals, lty = 2 )

# Plot percentage distribution of goals by season with dotted horizontal line of
# expected percentage of goals assuming the equiprobability model is true
plot( season, percent.goals )
abline( h = c( 100 / 18 ), lty = 2 )

## CALCULATE GOODNESS-OF-FIT STATISTICS

# Calculate the X^2 goodness-of-fit statistic

X2 <- sum(( goals - expected.goals )^2 / expected.goals )
X2

# pchisq( q, df ) is the cumulative distribution function for the X^2 distribution
# q = quantile, df = degrees of freedom and 1 - pchisq( statistic, df ) is the
# p-value for the given value of the test statistic
1 - pchisq( X2, 17 ) # p-value for Pearson X^2 on 17 df

# R calculates the chi-squared statistic using the function chisq.test.
# Type ?chisq.test to learn how
chisq.test(goals)

## RESIDUALS

res.goals <- goals - expected.goals
std.goals <- res.goals / sqrt(expected.goals)
adj.goals <- res.goals / sqrt( var(res.goals) )

par(mfrow=c(3,1))
plot(season, res.goals)
abline(h=0)
plot(season, std.goals)
abline(h=0)
plot(season, adj.goals)
abline(h=0)

#--------------------------------------------------------------------------------
# HAIR AND EYE COLOUR
#--------------------------------------------------------------------------------

## CHI-SQUARED TEST FOR A 2-WAY CONTINGENCY TABLE

# Enter the data directly in R
eye <- c("brown", "hazel", "green", "blue")
hair <- c("black", "brunette", "red", "blond")
count <- c(68,119,26,7,15,54,14,10,5,29,14,16,20,84,17,94)
counts <- matrix(c(count), dimnames = list( c(hair),c(eye) ), nrow=4, ncol=4)
counts <- t(counts) # transpose the matrix
counts

# Calculating the row and column margins and the total of the table
rowt <- rowSums(counts)
colt <- colSums(counts)
tot <- sum(counts)

# Computation of expected counts under the null hypothesis of independence
ind <- matrix( NA, length(rowt), length(colt) )
for ( i in 1: length(rowt) )
{
    for ( j in 1:length(colt) )
        ind[i,j] <- rowt[i]*colt[j]/tot
}
ind

# Alternatively,
ind <- rowt %*% t(colt) / tot
ind

# Construct the chi-squared test statistic as follows
test <- sum( (counts-ind)^2 / ind )
test

# Degrees of freedom for the hair and eye example are (4-1) * (4-1) = 9
( critical.value <- qchisq(0.95, 9) )


# Alternatively, the p-value can be computed as follows
1 - pchisq(test, 9)

# Or using the chisq.test function
chisq.test(counts)

#---------------------------------------------------------------------------------
# DEATH PENALTY
#---------------------------------------------------------------------------------

## DATA INPUT AND SIMPLE CALCULATIONS

defendant <- c("white", "black")
penalty <- c("yes"," no")
count <- c(53, 15, 430, 176)
counts <- matrix(c(count), dimnames = list( c(defendant), c(penalty) ), nrow=2,ncol=2)
counts		

## JOINT, CONDITIONAL AND MARGINAL DISTRIBUTIONS

prop.table(counts) # joint distribution
prop.table(counts,1) # conditional distribution by rows
prop.table(counts,2) # conditional distribution by columns
prop.table( rowSums(counts) ) # marginal distribution of defendant
prop.table( colSums(counts) ) # marginal distribution of penalty

## ODDS, LOG-ODDS AND 95% CONFIDENCE INTERVAL FOR ODDS RATIO

( OR <- counts[2,2] * counts[1,1] / (counts[1,2] * counts[2,1]) ) # odds ratio
LOR <- log(OR) # log-odds ratio
VLOR <-  sum(1/counts) # estimated variance of log-odds ratio
VLOR
CI_LOR <- c(LOR - 1.96 * sqrt(VLOR), LOR + 1.96 * sqrt(VLOR))
CI_LOR
CI_OR <- exp(CI_LOR)
CI_OR
