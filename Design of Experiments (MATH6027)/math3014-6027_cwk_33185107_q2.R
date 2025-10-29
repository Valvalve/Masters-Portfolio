#Loading Dataset
exercise <- data.frame(
  Subject = rep(1:3, rep(8, 3)),
  Day = rep(1:8, 3),
  Treatment = c(2, 8, 6, 7, 5, 4, 1, 3, 6, 5, 8, 2, 1, 7, 3, 4, 
                7, 6, 2, 4, 8, 3, 5, 1),
  Y = c(45, 27, 40, 17, 30, 29, 34, 21, 25, 20, 23, 32, 36, 13, 
        18, 22, 18, 32, 28, 24, 20, 20, 25, 34) 
)

#a.
#Making into factors
exercise$Subject <- factor(exercise$Subject)
exercise$Day <- factor(exercise$Day)
exercise$Treatment <- factor(exercise$Treatment)

#Fitting unit block treatment linear model and some model diagnostics.
m1 <- lm(Y ~ Subject + Day + Treatment, data = exercise)
summary(m1)
anova(m1)
par(mfrow = c(2, 2))
plot(m1)

#Carrying out Tukey pairwise test for treatment at a 5% significant level
library(emmeans)
emm <- emmeans(m1, ~ Treatment)
pairs(emm, adjust = "tukey")
plot(emm)

#The fitted model is Y ~ Subject + Day + Treatment.
#From the ANOVA table, Treatment is significant (Pr = 0.02383), Subject is marginally significant (Pr = 0.06364) and Day is 
#not significant (Pr = 0.40619) at a 5% significance level. As Treatment is significant this indicates that the pulse recovery time differs
#significantly between at least some of the eight treatments. The marginal significance of Subject suggests there may be variability in response between subjects.
#The non-significance of Day indicates that the timing of the treatment across days had no detectable effect on pulse recovery. 
#The results justify including Subject as a blocking factor to reduce variability, for Day it may have had less influence, 
#and as Treatment effect is significant a further analysis via a Tukey test is appropriate to determine which specific treatment pair differs.
#There seems to be a moderate sign of heteroskedasticity for the residual plot. 
#For the qq-plot the normality assumption seems to hold reasonably well albeit point 19 seems like an anomaly. 
#In the Cooks distance plot of residual vs Leverage, it shows that point 19 is of high leverage and influence as it sits near he Cooks distance threshold.
#A Tukey pairwise comparison at the 5% significance level revealed that only the pair between Treatment 2 and Treatment 7 was significantly different.


#b.

#NOTE: When running the following dataset make sure to run it 1 time or for every time its ran it will create more columns in the exercise dataset.

#Loading Dataset
treatment_design <- data.frame(
  Treatment = 1:8,
  D = factor(c(1, 3, 1, 3, 1, 3, 1, 3)), #Duration
  S = factor(c(40, 40, 60, 60, 40, 40, 60, 60)), #Speed
  P = factor(c("hand","hand","hand","hand","foot","foot","foot","foot"))
)
#Merging additional dataset to exercise dataset
exercise <- merge(exercise, treatment_design, by="Treatment")

#Coded variables for contrasts
exercise$Dn <- ifelse(exercise$D == 1, -1, +1) #1min as -1, 3min as +1
exercise$Sn <- ifelse(exercise$S == 40, -1, +1) #40rpm as -1, 60rpm as +1
exercise$Pn <- ifelse(exercise$P == "foot", -1, +1) #foot as -1, hand as +1

#The fitted model specified in the question and some model diagnostics.
m2 <- lm(Y ~ Subject + Day + Dn * Sn + Dn * Pn + Sn * Pn, data = exercise)
summary(m2)
par(mfrow = c(2,2))
plot(m2)

#Carrying out which factorial effects are significantly different from zero at an experiment-wise 5% level
library(emmeans)
#?joint_tests
emm <- emmeans(m2, ~ Dn * Sn * Pn)
joint_tests(emm)

#To investigate the factorial structure of the treatments a model with three main effects and all two factor 
#interactions was fitted as required by the question, the model is given as: Y ~ Subject + Day + Dn * Sn + Dn * Pn + Sn * Pn,
#where Dn, Sn and Pn are coded using orthogonal contrasts, where each factor took levels -1 and +1. 

#From the fitted summary of the model the estimated effects are as follows:
#Dn - Estimate = 2.1540, Pr = 0.1362
#Sn - Estimate = -5.3214, Pr = 0.0017
#Pn - Estimate = 2.5112, Pr = 0.0838
#Dn:Sn - Estimate = 1.1049, Pr = 0.4103
#Dn:Pn - Estimate = -1.3348, Pr = 0.2794
#Sn:Pn - Estimate = -0.6049, Pr = 0.5804
#(NOTE: The estimates are from the model summary by running summary(m2))
#These values represent the average change in response due to each main effect or interaction in coded units.
#The join_tests function was used to test which factorial effects are significantly different from zero at an experiment-wise 5% level.
#Only the main effect Sn was significant at the 5% level (Pr = 0.0017) indicating that the speed of the treatment had a significant effect on pulse recovery time.

#In relation to part A, these findings are consistent with the results from the first model (part A), where the treatment effect was significant. From part A, 
#the Tukey test indicated that the treatment 2 and treatment 7 were significantly different, these two treatments differ in speed (40 vs 60) which also matches the 
#significant main effect found in the model in part b which is also speed, thus concluding that exercise speed is a significant factor in pulse recovery time.

#The standard errors of the contrasts estimator differ, due to the row column design and uneven replication of treatments across the subjects and days. 
#Some of the contrasts are estimated with more information than others, hence leading to the differences in precision. 
#The inclusion of blocking factors such as Subject and Day uses up degrees of freedom and reduces the balance in treatment allocation. 
#For example, the influential observation point such as 19 also contribute to the variability, hence the standard errors vary across the contrasts.

























