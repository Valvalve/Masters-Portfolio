set.seed(42)
df<-read.table("C:/Users/Kevin/OneDrive - University of Southampton/Documents/GLM CW/expenditure.txt",header=TRUE)
head(df)
tail(df)

#1.
hist(df$expenditure, main="Expenditure Histogram", xlab="Expenditure")

plot(df$expenditure,df$income)
plot(df$expenditure,df$house.ten)
plot(df$expenditure,df$sex.hh)
plot(df$expenditure,df$lab.force)
plot(df$expenditure,df$hh.size)
plot(df$expenditure,df$hh.adults)

boxplot(df)

#2.
par(mfrow=c(2,2))
?lm()
m.q2 <- lm(df$expenditure ~ df$income)
summary(m.q2)

plot(df$income, df$expenditure, ylab="Expenditure", xlab="Income", main="Expenditure on Income Model", pch=20)
abline(m.q2, col="red",lwd=2)
resid(m.q2)
rstandard(m.q2)

qqnorm(rstandard(m.q2), main = "Model 1 Q-Q Plot")
qqline(rstandard(m.q2))

plot(m.q2$fitted, resid(m.q2),pch=20, main="Model 1 Raw Residuals", ylab="??", xlab="Fitted") # Raw residuals
abline(h=0, col="red", lwd=2) # Adds a constant line at 0.
plot(m.q2$fitted, rstandard(m.q2),pch=20, main="Model 1 Standardised Residuals", ylab="Standard", xlab="Fitted") # standardised residuals
abline(h=0, col="red", lwd=2)

#3.
par(mfrow=c(2,2))
?lm()
income_squared <- df$income*df$income
m.q3 <- lm(df$expenditure ~ df$income + income_squared)
summary(m.q3)

plot(df$income, df$expenditure, ylab="Expenditure", xlab="Income", main="Expenditure on Income + Income Squared", pch=20)
abline(m.q3, col="red",lwd=2) ## NEED FIXING. REMOVE THE SCATTER PLOT
resid(m.q3)
rstandard(m.q3)

qqnorm(rstandard(m.q3), main = "Model 2 Q-Q Plot")
qqline(rstandard(m.q3))

plot(m.q3$fitted, resid(m.q3),pch=20, main="Model 2 Raw Residuals", ylab="??", xlab="Fitted") # Raw residuals
abline(h=0, col="red", lwd=2) # Adds a constant line at 0.
plot(m.q3$fitted, rstandard(m.q3),pch=20, main="Model 2 Standardised Residuals", ylab="Standard", xlab="Fitted") # standardised residuals
abline(h=0, col="red", lwd=2)


#4.
par(mfrow=c(2,2))
?lm()
m.q4 <- lm(log(df$expenditure) ~ df$income)
summary(m.q4)

plot(df$income,log(df$expenditure) , ylab="Expenditure", xlab="Income", main="Log Expenditure on Income Model", pch=20)
abline(m.q4, col="red",lwd=2)
resid(m.q4)
rstandard(m.q4)

qqnorm(rstandard(m.q4), main = "Model 3 Q-Q Plot")
qqline(rstandard(m.q4))

plot(m.q4$fitted, resid(m.q4),pch=20, main="Model 3 Raw Residuals", ylab="??", xlab="Fitted") # Raw residuals
abline(h=0, col="red", lwd=2) # Adds a constant line at 0.
plot(m.q4$fitted, rstandard(m.q4),pch=20, main="Model 3 Standardised Residuals", ylab="Standard", xlab="Fitted") # standardised residuals
abline(h=0, col="red", lwd=2)


#5.
par(mfrow=c(2,2))
?lm()
m.q5 <- lm(log(df$expenditure) ~ df$income + income_squared)
summary(m.q5)

plot(df$income,log(df$expenditure) , ylab="Expenditure", xlab="Income", main="Log Expenditure on Income + Income Squared", pch=20)
abline(m.q5, col="red",lwd=2) ## NEED FIXING. REMOVE THE SCATTER PLOT 
resid(m.q3)
resid(m.q5)
rstandard(m.q5)

qqnorm(rstandard(m.q5), main = "Model 4 Q-Q Plot")
qqline(rstandard(m.q5))

plot(m.q5$fitted, resid(m.q5),pch=20, main="Model 4 Raw Residuals", ylab="??", xlab="Fitted") # Raw residuals
abline(h=0, col="red", lwd=2) # Adds a constant line at 0.
plot(m.q5$fitted, rstandard(m.q5),pch=20, main="Model 4 Standardised Residuals", ylab="Standard", xlab="Fitted") # standardised residuals
abline(h=0, col="red", lwd=2)


# NOTE: NEED TO DO LEVERAGE ANALYSIS AND OUTLIERS

hats.m1 <- as.data.frame(hatvalues(m.q2))

par(mfrow=c(2,2))
plot(cooks.distance(m.q2), pch=20, ylab="Cooks Distance", xlab="Index", main="Model 1 Cooks Distance")
plot(cooks.distance(m.q3), pch=20, ylab="Cooks Distance", xlab="Index", main="Model 2 Cooks Distance")
plot(cooks.distance(m.q4), pch=20, ylab="Cooks Distance", xlab="Index", main="Model 3 Cooks Distance")
plot(cooks.distance(m.q5), pch=20, ylab="Cooks Distance", xlab="Index", main="Model 4 Cooks Distance")

