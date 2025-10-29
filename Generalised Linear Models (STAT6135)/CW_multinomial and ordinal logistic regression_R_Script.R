data <- read.table("logistic.dat", header = T)
colClasses <- c( rep("factor",3), "numeric") 

# colClasses indicates the type of the variable
attach(data)
head(data)
levels(hgsex) <- c("Male", "Female")

levels(hlstat) <- c("Excellent", "Good", "Average", "Poor", "Very Poor")
levels(vs2gp) <- c("<3", "3+")

library(VGAM)

mult <- vglm( hlstat ~ hgsex, family = multinomial(refLevel = 1) )
summary(mult)
levels(hlstat) # To remind us of the coding for the levels


newdata <- expand.grid( levels(hgsex) )  # New dataset with all
# possible covariate patterns
colnames(newdata) <- c("hgsex")
## Predicted values on the scale of the linear predictor (logit) ##
cbind( newdata, predict(mult, newdata, type = "link") )

cbind(newdata, predict( mult, newdata, type = "response") )

mult.linc <- vglm( hlstat ~ hgsex + linc, family = multinomial(refLevel = 1) )
summary(mult.linc)
anova(mult, mult.linc, type = 1)


ord <- vglm( as.ordered(hlstat) ~ hgsex, family = cumulative(parallel = T) )
summary(ord)

## Predicted probabilities ##
newdata <- expand.grid( levels(hgsex) ) # New dataset with all
# possible covariate patterns
colnames(newdata) <- c("hgsex")
cbind( newdata, predict(ord,newdata, type = "response") )

ord.np <- vglm( as.ordered(hlstat) ~ hgsex, family = cumulative(parallel = F) )
summary(ord.np)
anova(ord, ord.np, type = 1)

## Predicted probabilities ##
## Cumulative logit without proportional odds assumption
cbind(newdata, predict( ord.np, newdata, type = "response") )
## Multinomial model ##
cbind( newdata, predict(mult, newdata, type = "response") )


ord2 <- vglm( as.ordered(hlstat) ~ hgsex + linc,
              family = cumulative(parallel = F ~ linc) )
summary(ord2)

temp <- data.frame( ses = c(0,1) )
temp$well <- c(4,8)
temp$mild <- c(4,8)
temp$moderate <- c(5,2)
temp$impaired <- c(5,3)
temp

ord3 <- vglm( cbind(well, mild, moderate, impaired) ~ ses,
              family = cumulative(parallel = T), data = temp )

summary(ord3)


use <- c(5,7,11,20,47,49,54,53,76)
total <- c(30,33,35,40,67,61,63,59,80)
p <- use/total # Compute the probability of using contraception for each age
age <- seq(16, 24, by=1)
model_Null <- glm(p ~ 1, family = binomial, weights = total)
model_age <- glm(p ~ age, family = binomial, weights = total)
anova(model_Null, model_age, test = 'Chisq')



mod_logistic <- glm(vs2gp ~ hgsex, family = binomial)
newdata <- expand.grid( levels(hgsex) )
pr_logit <- predict(mod_logistic, newdata, type = "response")
## Probit regression model ##
mod_probit <- glm( vs2gp ~ hgsex, family = binomial(link = "probit") )
pr_probit <- predict(mod_probit, newdata, type = "response")

data.frame(hgsex, pr_probit, pr_logit)
