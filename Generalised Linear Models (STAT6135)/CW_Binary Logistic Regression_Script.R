data <- read.table("logistic.dat", header = T,
                   colClasses = c( rep("factor", 3), "numeric") )
# colClasses indicates the type of the variable
attach(data)
head(data)


levels(hgsex) <- c("male", "female")
levels(hlstat) <- c("excellent", "good", "average", "poor", "very poor")
levels(vs2gp) <- c("<3", "3+")

mod0 <- glm(vs2gp ~ 1, family = "binomial")
summary(mod0)


fitted(mod0)

mod1 <- glm(vs2gp ~ hgsex, family = "binomial")
summary(mod1)


mod2 <- glm(vs2gp ~ hgsex + hlstat, family = "binomial")
summary(mod2)

anova(mod1, mod2, test="LRT")


newdata <- expand.grid(levels(hlstat), levels(hgsex))
# New dataset with all possible covariate patterns
colnames(newdata) <- c("hlstat", "hgsex")
newdata$mod2ugprob <- predict(mod2, newdata, type = "response")
newdata

mod3 <- glm(vs2gp ~ hgsex + hlstat+linc, family="binomial")
summary(mod3)

head( fitted(mod3) )  # Fitted probabilities
head( predict(mod3, type = "response") )

head( predict(mod3) ) # Fitted logit
head( predict(mod3, type = "link") )

r.stand <- rstandard(mod3) # Standardized residuals
r.pearson <- residuals( mod3, type = c("pearson") )
r.deviance <- residuals(mod3, type = c("deviance") )


plot( predict(mod3), rstandard(mod3) )

install.packages("pscl") 

library(pscl)
( 1 - logLik(mod3) / logLik(mod0) )[1]

n <- length(vs2gp)
rcs <- 1 - exp( logLik(mod0) * (2/n) - logLik(mod3) * (2/n) )
rcs[1]

( rcs * ( 1 / (1 - exp( logLik(mod0) * (2/n)) ) ) )[1] 

pR2(mod3)


YhatP <- fitted(mod3)
boxplot( YhatP ~ vs2gp, ylab = "Fitted probability", xlab = "y", ylim = c(0,1) )
abline(h = 0.5, lty = 2, col = 2)


c <- 0.5
Yfac <- cut(YhatP, breaks = c(0, c, 1), labels = c(0, 1))
aa <- as.matrix(table(Yfac, vs2gp))
(aa[1,1]+aa[2,2])/sum(aa) # Correct classification rate
aa[2,2]/sum(aa[,2]) # Sensitivity for c = 0.5
aa[1,1]/sum(aa[,1]) # Specificity for c = 0.5


install.packages("ROCR") # If not installed, run this first
library(ROCR)

pred <- data.frame(vs2gp, YhatP)
pred <- pred[order(vs2gp),]
pred <- prediction(pred$YhatP, pred$vs2gp)
perf <- performance(pred, "tpr", "fpr")
plot(perf); abline(0, 1)

performance(pred, "auc")@y.values



table(vs2gp)
prop.table( table(vs2gp) )
table(hgsex, vs2gp)
prop.table( table(hgsex, vs2gp), 1 )  # Row percentages
table(hlstat, vs2gp)
prop.table( table(hlstat, vs2gp), 2 ) # Column percentages


tab <- prop.table( table(hgsex, vs2gp), 1 )
par( mfrow = c(1, 1), mar = c(5, 5, 5, 5) ) # Set the margins for the plot window
barplot( t(tab), legend.text=T, args.legend = list( x="topright",
                                                    inset=c(-0.4, 0) ) )
tab <- prop.table( table(hlstat, vs2gp), 1 )
plot( tab[,2], xlab = "hlstat", ylab = "proportion", col = 4, pch = 20,
      ylim = c(0, 1), xlim = c(0, 6) )

groups <- 20
qq <- quantile( linc, seq(0, 1, 1/groups) )
cat.inc <- cut( linc, breaks = qq, labels = c(1 : groups) )


aa <- prop.table( table(cat.inc, vs2gp), 1 )
# Calculating the proportions of y = 1 for each group
mid.point <- qq[ -(groups+1) ] + (qq[-1] - qq[ -(groups+1) ])/2


plot(mid.point, aa[,2], xlab = "linc", ylab = "proportion", col = 4, pch = 20)



data.group <- aggregate( vs2gp ~ hgsex + hlstat,
                         FUN = function(x) c( succ = length( x[ x=="3+" ] ), n=length(x) ) )
data.group <- data.frame(data.group[,1:2], n = data.group$vs2gp[,2],
                         p = data.group$vs2gp[,1]/data.group$vs2gp[,2] )

logitp <- log(aa[,2]/(aa[,1]))
plot(mid.point, logitp, xlab = "linc", ylab = "logit", col = 4, pch = 20)
abline( lm(logitp ~ mid.point) )

mod2g <- glm(p ~ hgsex + hlstat, data=data.group, family="binomial", weights=n)


summary(mod2g)
summary(mod2)

newdata <- expand.grid( levels(hlstat), levels(hgsex) )
# New dataset with all possible covariate patterns
colnames(newdata) <- c("hlstat", "hgsex")
newdata$mod2gprob <- predict(mod2g, newdata, type="response")
newdata$mod2ugprob <- predict(mod2, newdata, type="response")
newdata

plot( predict(mod2g), rstandard(mod2g) )
abline(h = -1.96, lty = 3, col = 2)
abline(h = 1.96, lty = 3, col = 2)


mod.int <- glm( vs2gp ~ linc + hgsex * hlstat, family = "binomial")
anova(mod3, mod.int, test = "LRT")
summary(mod.int)


mod2.c <- glm(vs2gp ~ hgsex + as.numeric(hlstat), family = "binomial")
summary(mod2.c)
summary(mod2)
plot( fitted(mod2.c), fitted(mod2) )
abline(0, 1)
newdata$mod2cprob <- predict(mod2.c, newdata, type = "response")
newdata
