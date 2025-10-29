set.seed(42)

df<-read.table("C:/Users/Kevin/OneDrive - University of Southampton/Documents/GLM CW/expenditure.txt",header=TRUE)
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


AIC(mod10 ,mod11, mod12, mod13, mod14) ##mod 14 has lowest AIC by 1 point compared to model 13 but model 14 is not significant with the extra interaction.

#Extreme points
#Point 13 - 2 adults, Economically Inactive -> Retired?, House=Owned, income = 42, expenditure = 982.
#Point 789 - 1 adult, Economically Inactive, Private rented,          income = 0,  expenditure = 912.
#Now investigating model fit with out these points

df2 <- df[-c(13, 789), ]
income_squared_df2 <- df2$income*df2$income
mod12_df2 <- lm(log(expenditure) ~ income + income_squared_df2 + house.ten + lab.force + hh.size + hh.adults + house.ten:income + lab.force:income + hh.adults:income ,data=df2)
model_diagnostics(mod12_df2)

#Therefore model 13 with the two extreme points (13 and 789) removed is the best fitting model. Note: Income squared is now significant.








