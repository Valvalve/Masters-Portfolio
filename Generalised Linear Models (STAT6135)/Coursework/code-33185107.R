## R template from STAT6135 Assignment 2024-25 ##

## Task 1 ##

# Clear R workspace
rm(list=ls())

# Set the working directory to read the data for Task 1
setwd("C:/Users/Kevin/OneDrive - University of Southampton/Documents/GLM CW")

set.seed(42)

df<-read.table("expenditure.txt",header=TRUE)
head(df)
tail(df)

library(MASS)

######_Q1_#######################################################################.

hist(df$expenditure, main = "Distribution of Household Expenditure", xlab = "Expenditure (GBP)",border = "white")

boxplot(expenditure ~ house.ten, data = df, main = "Expenditure by Household Tenure", xlab = "Household Tenure", ylab = "Expenditure (GBP)", cex = 0.8)

boxplot(expenditure ~ sex.hh, data = df, main = "Expenditure by Sex of Household Head", xlab = "Sex of Household Head", ylab = "Expenditure (GBP)", cex = 0.8)

boxplot(expenditure ~ lab.force, data = df, main = "Expenditure by Employment Status", xlab = "Employment Status", ylab = "Expenditure (GBP)", cex = 0.8)

boxplot(expenditure ~ hh.size, data = df, main = "Expenditure by Household Size", xlab = "Household Size", ylab = "Expenditure (GBP)", cex = 0.8)

boxplot(expenditure ~ hh.adults, data = df, main = "Expenditure by Number of Adults in the Household", xlab = "Number of Adults", ylab = "Expenditure (GBP)", cex = 0.8)

plot(df$income, df$expenditure, main = "Scatter Plot of Expenditure vs Income", xlab = "Income (GBP)", ylab = "Expenditure (GBP)", cex = 0.5)



#Function for carrying out model checking plots
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
model_diagnostics <- function(model) {
  #ANOVA and Summary
  a<-anova(model)
  s<-summary(model)
  d<-AIC(model)
  
  #Checking assumptions of linear regression model:
  #Checking normality assumption
  #Checking Constant variance and outliers assumption
  #Leverage and Cooks distance for detection of influential points
  par(mfrow=c(2,2))
  plot(model, cex=0.5) 
  par(mfrow=c(1,1))
  
  return(list(anova = a, summary = s, aic = d ))
}
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++  

######_Q2_#######################################################################.

model_1 <- lm(expenditure ~ income, data=df)
model_diagnostics(model_1)

######_Q3_#######################################################################.
income_squared <- df$income*df$income
model_2 <- lm(expenditure ~ income + income_squared, data=df)
model_diagnostics(model_2)

######_Q4_#######################################################################.

model_3 <- lm(log(expenditure) ~ income, data=df)
model_diagnostics(model_3)

######_Q5_#######################################################################.

model_4 <- lm(log(expenditure) ~ income + income_squared, data=df)
model_diagnostics(model_4)

######_Q6_#######################################################################.
#ANOVA of all models for model selection. Look at AIC and adjusted R^2
anova(model_1, model_2)
anova(model_3, model_4)

summary(model_1)
summary(model_2)
summary(model_3)
summary(model_4)

AIC(model_1)
AIC(model_2)
AIC(model_3)
AIC(model_4)

#Note cannot compare adjusted residuals if comparing transformed responses.
#In conclusion model 4 is the best fitting model due to the following, model assumptions hold via interpreting the plots, AIC is the lowest among all models, adjusted R^2 values is the highest among all models.
#The ANOVA tables of  nested model 1 and model 2 suggest that the inclusion of income_squared is a significant predictor.
#The ANOVA tables of  nested model 3 and model 4 suggest that the inclusion of income_squared is a significant predictor, and  the AIC and adjusted R^2 also suggest model 4 is best fitting.
#Therefore model 4 is the chosen model.

######_Q7_#######################################################################.
model_4.1 <- lm(log(expenditure) ~ income + income_squared ,data=df)
model_diagnostics(model_4.1)

mod5 <- lm(log(expenditure) ~ income + income_squared + house.ten ,data=df)
model_diagnostics(mod5)

mod6 <- lm(log(expenditure) ~ income + income_squared + house.ten + sex.hh ,data=df)
model_diagnostics(mod6)

mod7 <- lm(log(expenditure) ~ income + income_squared + house.ten + lab.force ,data=df)
model_diagnostics(mod7)

mod8 <- lm(log(expenditure) ~ income + income_squared + house.ten + lab.force + hh.size ,data=df)
model_diagnostics(mod8)

mod9 <- lm(log(expenditure) ~ income + income_squared + house.ten + lab.force + hh.size + hh.adults ,data=df)
model_diagnostics(mod9)

anova(model_4.1, mod5) ##house.ten is significant
anova(mod5, mod6) ##sex.hh is not significant
anova(mod5, mod7) ##lab.force is significant
anova(mod7, mod8) ##hh.size is significant
anova(mod8, mod9) ##hh.adults is significant

#Now testing out interactions with income, for some predictors and household size with number of adults.

mod10 <- lm(log(expenditure) ~ income + income_squared + house.ten + lab.force + hh.size + hh.adults + house.ten:income ,data=df)
model_diagnostics(mod10)

mod11 <- lm(log(expenditure) ~ income + income_squared + house.ten + lab.force + hh.size + hh.adults + house.ten:income + lab.force:income ,data=df)
model_diagnostics(mod11)

mod12 <- lm(log(expenditure) ~ income + income_squared + house.ten + lab.force + hh.size + hh.adults + house.ten:income + lab.force:income + hh.adults:income ,data=df)
model_diagnostics(mod12)

mod13 <- lm(log(expenditure) ~ income + income_squared + house.ten + lab.force + hh.size + hh.adults + house.ten:income + lab.force:income + hh.adults:income + hh.size:hh.adults ,data=df)
model_diagnostics(mod13)

anova(mod9, mod10) ##house.ten:income is significant
anova(mod10, mod11) ##lab.force:income is significant
anova(mod11, mod12) ##hh.adults:income is significant
anova(mod12, mod13) ##hh.size:hh.adults is not significant

#So far model 13 seems to be the best fitting albeit income squared is not longer significant but for theoretical reasons, there are diminishing returns in expenditure at higher incomes, so keeping income squared.
summary(mod13)


AIC(mod10 ,mod11, mod12, mod13) ##mod 13 has lowest AIC by 1 point compared to model 13 but model 14 is not significant with the extra interaction.

#Extreme points
#Point 13 - 2 adults, Economically Inactive -> Retired?, House=Owned, income = 42, expenditure = 982.
#Point 789 - 1 adult, Economically Inactive, Private rented,          income = 0,  expenditure = 912.
#Now investigating model fit with out these points

df2 <- df[-c(13, 789), ]
income_squared_df2 <- df2$income*df2$income
mod12_df2 <- lm(log(expenditure) ~ income + income_squared_df2 + house.ten + lab.force + hh.size + hh.adults + house.ten:income + lab.force:income + hh.adults:income ,data=df2)
model_diagnostics(mod12_df2)

#Therefore model 13 with the two extreme points (13 and 789) removed is the best fitting model. Note: Income squared is now significant.




###############################################################################################################################################





## Task 2 ##

# Clear R workspace
rm(list=ls())


# Set the working directory to read the data for Task 2
setwd("C:/Users/Kevin/OneDrive - University of Southampton/Documents/GLM CW")

install.packages("pscl")
install.packages("VGAM")

library(VGAM)
library(pscl)
library(foreign)

df <- read.spss("FinalAssignmentData.sav", to.data.frame = TRUE)
head(df)
tail(df)

############################## Q1 ##############################################
#Null Hypothesis: All coefficients of the predictors are zero.
#Alternative Hypothesis: At least one of the coefficients for the predictors is not zero.

#Binary logistic regression is to be used to model Health2 as its a binary response.
?glm

mod0 <- glm(Health2 ~ 1, family = "binomial", data=df)

mod1 <- glm(Health2 ~ Ethnicity , family = "binomial", data=df)

mod2 <- glm(Health2 ~ Economic_activity, family = "binomial", data=df)

mod3 <- glm(Health2 ~ Marital_status, family = "binomial", data=df)

mod4 <- glm(Health2 ~ Ethnicity + Economic_activity , family = "binomial", data=df)

mod5 <- glm(Health2 ~ Ethnicity + Marital_status, family = "binomial", data=df)

mod6 <- glm(Health2 ~ Economic_activity + Marital_status, family = "binomial", data=df) ##This model has the lowest AIC.

mod7 <- glm(Health2 ~ Ethnicity + Economic_activity + Marital_status, family = "binomial", data=df)

#length(coef(mod7)) - 1 #df (model)





summary(mod0)
summary(mod1)
summary(mod2) 
summary(mod3)
summary(mod4)
summary(mod5)
summary(mod6)
summary(mod7)

AIC(mod0, mod1, mod2, mod3, mod4, mod5, mod6, mod7)

#Performing some likelihood ratio test for nested models.
anova(mod6,mod7,test="LRT") # Ethnicity is not significant ###
anova(mod5,mod7, test="LRT") # Economic_activity is highly significant
anova(mod4,mod7, test="LRT") # Martial_status is significant
#Therefore model 6 is an option. Continuing LRT tests for remaining nested models.
anova(mod3,mod6, test="LRT") # Economic_activity is highly significant. ###
anova(mod2,mod6, test="LRT") # Martial_status is significant ###
#According to the LRT for nested models, model 6 is the best fitting model, which is also supported by having the lowest AIC.

deviance(mod0)#Null model
deviance(mod1)#Model with Ethnicity
deviance(mod2)#Model with Economic_activity
deviance(mod3)#Model with Marital_status
deviance(mod4)#Model with Ethnicity + Economic_activity
deviance(mod5)#Model with Ethnicity + Marital_status
deviance(mod6)#Model with Economic_activity + Marital_status #deviance = 895.455
deviance(mod7)#Model with Ethnicity + Economic_activity + Marital_status #Smallest deviance = 895.4512
#Even though the saturated model got the smallest deviance value, model 6 has just a marginally larger value of deviance.
#Therefore model 6 seems to be the most optimal model according to AIC, LRT and deviance.

#Visual exploration of model 6 (model fit). ##NOT SURE ABOUT THE PLOTS.

head( fitted(mod6) ) # Fitted probabilities
head( predict(mod6, type = "response") ) # Fitted probabilities
head( predict(mod6) ) # Fitted logit
head( predict(mod6, type = "link") ) # Fitted logit

r.stand <- rstandard(mod6) #Standardized residuals
r.pearson <- residuals( mod6, type = c("pearson") )
r.deviance <- residuals(mod6, type = c("deviance") )

plot( predict(mod6), rstandard(mod6) )
#Standardised residuals versus fitted values
abline(h = -1.96, lty = 3, col = 2)
abline(h = 1.96, lty = 3, col = 2)

#plot( linc, rstandard(mod6) ) #Standardised residuals versus covariates
#abline(h = -1.96, lty = 3, col = 2)
#abline(h = 1.96, lty = 3, col = 2)

#R^2 Statistics
pR2(mod6) #McFadden 0.14

############################## Q2 ##############################################
#Null Hypothesis: The coefficients of variable Age and Sex is zero.
#Alternative Hypothesis: At least one of the coefficients for the variable Age and Sex is not zero.

mod8 <- glm(Health2 ~ Economic_activity + Marital_status + Age, family = "binomial", data=df)

mod9 <- glm(Health2 ~ Economic_activity + Marital_status + Sex, family = "binomial", data=df)

mod10 <- glm(Health2 ~ Economic_activity + Marital_status + Age + Sex, family = "binomial", data=df)

length(coef(mod10)) - 1 #df (model)

AIC(mod6, mod8 ,mod9, mod10)

#Performing some likelihood ratio test for nested models.
anova(mod9,mod10,test="LRT") #Age is not a significant predictor
anova(mod8,mod10,test="LRT") #Sex is not a significant predictor

anova(mod6,mod9,test="LRT") #Sex is not a significant predictor
anova(mod6,mod8,test="LRT") #Age is not a significant predictor
#This means that neither Age of Sex improves model fit of model 6.

deviance(mod6)
deviance(mod8)
deviance(mod9)
deviance(mod10)
#The deviance for each model are all within 0.3 of each other. 
#Accounting for the LRT and AIC test, it still means that model 6 is the best fitting model.

############################## Q3 ##############################################
anova(mod6)
summary(mod6)

#Performing odds ratio and confidence interval.

#Calculate odds ratios and 95% confidence intervals
exp_coef <- exp(coef(mod6))  #Odds ratios
conf_int <- exp(confint(mod6))  #Confidence intervals

#Table summarising odds ratio and CI for model 6.
results <- data.frame(
  Term = names(coef(mod6)),
  Estimate = coef(mod6), 
  Odds_Ratio = exp_coef,
  CI_Lower = conf_int[, 1], 
  CI_Upper = conf_int[, 2],
  P_Value = summary(mod6)$coefficients[, 4]
)

# Print the results table
print(results)


############################## Q4 ##############################################
?VGAM
#Ordering Health3.
df$Health3 <- factor(df$Health3, levels = c("Good Health", "Fair Health", "Bad Health"), ordered = TRUE)
levels(df$Health3)
levels(df$Health3)[1]



#Fitting proportional odds models and doing model selection, then followed by proportional odds testing.

mod0_po <- vglm(Health3 ~ Economic_activity + Marital_status, data=df, family = cumulative(parallel = T) ) 

mod1_po <- vglm(Health3 ~ Economic_activity + Marital_status + Sex, data=df, family = cumulative(parallel = T) ) 

mod2_po <- vglm(Health3 ~ Economic_activity + Marital_status + Education, data=df, family = cumulative(parallel = T) )

mod3_po <- vglm(Health3 ~ Economic_activity + Marital_status + Ethnicity, data=df, family = cumulative(parallel = T) ) 

mod4_po <- vglm(Health3 ~ Economic_activity + Marital_status + Sex + Education, data=df, family = cumulative(parallel = T) ) 

mod5_po <- vglm(Health3 ~ Economic_activity + Marital_status + Sex + Ethnicity, data=df, family = cumulative(parallel = T) ) 

mod6_po <- vglm(Health3 ~ Economic_activity + Marital_status + Education + Ethnicity, data=df, family = cumulative(parallel = T) ) 

mod7_po <- vglm(Health3 ~ Economic_activity + Marital_status + Sex + Education + Ethnicity, data=df, family = cumulative(parallel = T) ) 

#length(coef(mod7_po)) - 1 #df (model)

AIC(mod0_po)
AIC(mod1_po)
AIC(mod2_po) #Lowest AIC
AIC(mod3_po)
AIC(mod4_po)
AIC(mod5_po)
AIC(mod6_po)
AIC(mod7_po)

deviance(mod0_po)
deviance(mod1_po)
deviance(mod2_po) #**
deviance(mod3_po)
deviance(mod4_po) #**
deviance(mod5_po)
deviance(mod6_po) #**
deviance(mod7_po) #Lowest deviance but models with ** are withing 1 deviance point of this model.

#Performing LRT for nested models.
anova(mod6_po,mod7_po,type=1) #Sex is not significant.
anova(mod5_po,mod7_po,type=1) #Education is significant.
anova(mod4_po,mod7_po,type=1) #Ethnicity is not significant.
#Choosing model 2 to now perform LRT with.
anova(mod0_po,mod2_po,type=1) #Education is highly significant.
#Therefore according to the LRT and AIC test model 2 is the best fitting model.
#Now performing proportional odds test.

anova(mod3_po,mod6_po,type=1)
anova(mod2_po,mod6_po,type=1)
anova(mod0_po,mod6_po,type=1)

#Fitting model 2 with out the assumption of proportional odds.
mod2_NOpo <- vglm(Health3 ~ Economic_activity + Marital_status + Education, data=df, family = cumulative(parallel = F ) )

#length(coef(mod2_NOpo)) - 1 #df (model)

##### ADD HYPOTHOESIS ########
#Testing proportional odds assumption using LRT.
anova(mod2_po, mod2_NOpo, type=1)
#Proportional odds assumption does not hold as it was found to be violated via the LRT.
#Fitting multinomial model.

multinomial_mod <- vglm(Health3 ~ Economic_activity + Marital_status + Education, data=df, family = multinomial(refLevel = "Good Health") )

#length(coef(multinomial_mod)) - 1 #df (model)

summary(mod2_po)
summary(mod2_NOpo)
summary(multinomial_mod)

AIC(mod2_po)
AIC(mod2_NOpo)
AIC(multinomial_mod)

deviance(mod2_po)
deviance(mod2_NOpo)
deviance(multinomial_mod)

#According to AIC, deviance, and similarity in the coefficients of the non proportional model, the multinomial model 2 is the best fitting.

#USE FOR TASK 1 LINEAR MODELS: https://online.stat.psu.edu/stat504/lesson/7/7.2

#Performing partial proportional odds model selection.
mod2_NOpo <- vglm(Health3 ~ Economic_activity + Marital_status + Education, data=df, family = cumulative(parallel = F ) ) ##Saturated model (all covariates with relaxed PO assumption)

mod3_ppo <- vglm(Health3 ~ Economic_activity + Marital_status + Education, data=df, family = cumulative(parallel = F ~ Economic_activity + Marital_status) )

mod4_ppo <- vglm(Health3 ~ Economic_activity + Marital_status + Education, data=df, family = cumulative(parallel = F ~ Economic_activity + Education) )

mod5_ppo <- vglm(Health3 ~ Economic_activity + Marital_status + Education, data=df, family = cumulative(parallel = F ~ Marital_status + Education) )

mod6_ppo <- vglm(Health3 ~ Economic_activity + Marital_status + Education, data=df, family = cumulative(parallel = F ~ Economic_activity) )

mod7_ppo <- vglm(Health3 ~ Economic_activity + Marital_status + Education, data=df, family = cumulative(parallel = F ~ Marital_status) )

mod8_ppo <- vglm(Health3 ~ Economic_activity + Marital_status + Education, data=df, family = cumulative(parallel = F ~ Education) )


anova(mod3_ppo, mod2_NOpo, type=1) #Not significant, thus prefer Model 3 ppo (education assumes PO)
anova(mod6_ppo, mod3_ppo, type=1) #Not significant, thus prefer Model 6 ppo
anova(mod7_ppo, mod3_ppo, type=1) #Significant which means 
#Conclusion Model 6 with relaxed assumption just for economic activity is the best fitting model.

AIC(mod2_NOpo)
AIC(mod3_ppo)
AIC(mod4_ppo)
AIC(mod5_ppo)
AIC(mod6_ppo) #Lowest
AIC(mod7_ppo)
AIC(mod8_ppo)

deviance(mod2_NOpo)
deviance(mod3_ppo)
deviance(mod4_ppo)
deviance(mod5_ppo)
deviance(mod6_ppo)
deviance(mod7_ppo)
deviance(mod8_ppo)

#length(coef(mod8_ppo)) - 1 #df (model)



#H0: Partial proportional odds hold for all predictors. 
#H1: Partial proportional odds do not hold for at least one predictor.


summary(multinomial_mod)
summary(mod6_ppo)

AIC(mod2_po)
AIC(mod2_NOpo)
AIC(multinomial_mod)
AIC(mod6_ppo) #Lowest
