###############################################
#
#   STAT6135 GENERALISED LINEAR MODELS
#                 CW 8
#
###############################################

setwd("...") # set working dierectory
rm(list=ls()) # remove all objects

year <- seq(1:10)
death <- c(734, 516, 754, 877, 814, 362, 764, 809, 223, 1066)
accidents <- c(24, 25, 31, 31, 22, 21, 26, 20, 16, 22)
miles <- c(3863, 4300, 5027, 5481, 5814, 6033, 5877, 6223, 7433, 7107)

mod <- glm(death ~ year, offset = log(miles), family = "poisson")
summary(mod)
adj.res <- rstandard(mod, type = "pearson")
plot(adj.res)
abline(h = 0, lty = 2)
abline(h = c(-1.96, 1.96), lty = 2, col = 2)

# Quasi-Poisson for deaths
mod1 <- glm(death ~ year, offset = log(miles), family = "quasipoisson")
summary(mod1)

# Negative binomial
library(MASS)
mod2 <- glm.nb( death ~ year + offset( log(miles) ) )
summary(mod2)

logLik(mod)
logLik(mod2)
2*(logLik(mod2)[1] - logLik(mod)[1])
