#install.packages("readxl")
#install.packages("ggplot2")

#Loading libs
library(readxl)
library(ggplot2)


#Reading the carcass dataset
carcass <- as.data.frame(read_excel("carcass.xlsx"))

#===============
#Bland-Altman Plot function
bland_altman_plot <- function(test, reference,
                              title="Bland-Altman Plot",
                              ci_width=1.96,
                              point_color="black",
                              point_shape=16,
                              bias_line_color="blue",
                              loa_line_color="red") 
{
  #Calc mean and difference
  mean_vals <-(test+reference)/2
  diff_vals <-test-reference
  
  #Bias and LoA
  bias <-mean(diff_vals)
  sd_diff <-sd(diff_vals)
  loa_upper <-bias +ci_width*sd_diff
  loa_lower <-bias -ci_width*sd_diff
  
  #The actual BA plot
  ggplot(data = NULL,aes(x =mean_vals, y =diff_vals)) +
    geom_point(color =point_color, shape =point_shape) +
    geom_hline(yintercept =bias, color =bias_line_color, size = 1) +
    geom_hline(yintercept =loa_upper, color =loa_line_color, linetype="dashed") +
    geom_hline(yintercept =loa_lower, color =loa_line_color, linetype = "dashed") +
    labs(
      title=title,
      x ="Mean of Two Methods",
      y ="Difference (New - Standard)"
    ) +
    theme_minimal()
}
#===============


#================================== TASK 1 =====================================

#Bland-Altman Plot
bland_altman_plot(carcass$new, carcass$old, "Carcass Bland-Altman Plot")
#Negative bias
#singular point outside of LoA

#BA plot without regression line
p <-bland_altman_plot(carcass$new, carcass$old, "Carcass Bland–Altman Plot with Linear Regression")

#Fitting linear regression for proportional bias
mean_vals<-(carcass$new +carcass$old) / 2
diff_vals<-carcass$new -carcass$old
trend_model <- lm(diff_vals ~ mean_vals)

#Adding regression line to the existing BA plot (p) 
p + geom_smooth(aes(x =mean_vals, y =diff_vals),
                method = "lm", se = FALSE, color = "red")
#===================

#Doing hypothesis testing for bias
mean_vals <-(carcass$new +carcass$old)/2
diff_vals <-carcass$new -carcass$old

#Fitting linear regression model
trend_model <-lm(diff_vals ~ mean_vals)

#Summary of lm model
summary(trend_model)

#Extracting slope test
slope <-summary(trend_model)$coefficients[2,"Estimate"]
p_val <-summary(trend_model)$coefficients[2,"Pr(>|t|)"]

#Output results
list(
  slope = slope,
  p_value = p_val
)

#NOTE: Run all of the above code together to get the BA plot with the regression line added on.

#===================
#Verifying normality and homoscedasticity assumptions

#Normality of Differences.
qqnorm(carcass$new - carcass$old)
qqline(carcass$new - carcass$old)


#Differences, bias, sd and se.
diff_vals <- carcass$new - carcass$old
n  <- length(diff_vals)
bias_hat <- mean(diff_vals)
sd_hat   <- sd(diff_vals)
se_hat   <- sd_hat / sqrt(n)

#One-sample t-test for H0: delta = 0
tt <- t.test(diff_vals, mu =0,alternative ="two.sided")

#Output results
list(
  n = n,
  bias_mean = bias_hat,
  sd = sd_hat,
  se = se_hat,
  t_stat = unname(tt$statistic),
  df = unname(tt$parameter),
  p_value = tt$p.value,
  ci95 = tt$conf.int
)

#Power curve
deltas <-seq(0, 0.6, by = 0.01)
pw <-sapply(deltas, function(d)
  power.t.test(n = n, delta = d, sd = sd_hat,
               type = "one.sample",alternative = "two.sided")$power)

#Inspect couple of values
head(data.frame(delta =deltas, power =pw))

#Power plot
plot(deltas, pw, type ="l", xlab ="True bias (delta)",
     ylab ="Power (two-sided, alpha = 0.05)",
     main ="Power vs True Bias (n = 12, sd = observed)")
abline(h = 0.80,lty=2)

#Output intersection with 0.8 on power curve
delta_80 <- approx(pw, deltas, xout = 0.80)$y
delta_80

#Shapiro-Wilk test
sw <-shapiro.test(diff_vals)
sw

#Spearman correlation test
sp<-cor.test(abs(diff_vals), mean_vals, method="spearman", exact =FALSE)
sp

#=================================== TASK 2 ===================================
#Setting seed for reproducibility
set.seed(42)


#Finding the bias and the standard deviation of the carcass dataset
carcass.bias <-mean(carcass$new -carcass$old)
carcass.sd <- sd(carcass$new - carcass$old)

#Bootstrap loop
B <- 10000
within_loa <- replicate(B, {
  #Sampling 12 new obs
  sample12<-rnorm(12, mean = carcass.bias, sd = carcass.sd)
  
  #Calculating LoA
  loa_lower <-mean(sample12) -1.96 * sd(sample12)
  loa_upper <-mean(sample12) +1.96 * sd(sample12)
  
  #Sampling 1 new obs
  new_obs <- rnorm(1, mean =carcass.bias, sd = carcass.sd)
  new_obs >= loa_lower && new_obs <= loa_upper
})

#Proportion within LoA and 95% CI
coverage <- mean(within_loa)
se <- sqrt(coverage * (1 - coverage) / B)
ci <- c(lower = coverage -1.96 * se, upper=coverage + 1.96 * se)

c(coverage = coverage,CI_lower = ci[1], CI_upper = ci[2])


#================================= Task 3=======================================
#Setting seed for reproducibility
set.seed(42)

#1. Differences, Bias and SD
diff_vals <- carcass$new - carcass$old
n<- length(diff_vals)
df<- n - 1
carcass.bias <-mean(diff_vals)
carcass.sd <- sd(diff_vals)

#t-critical for 95% LoA with estimated SD
t_crit <- qt(0.975, df)

#2. Bootstrap loop
B <- 10000

within_t_loa <- replicate(B, {
  #Simulate a new sample of n differences
  s <-rnorm(n, mean = carcass.bias, sd = carcass.sd)
  sbias<-mean(s)
  ssd   <- sd(s)
  
  #t-based LoA for that sample
  ll <- sbias -t_crit * ssd * sqrt(1+ 1/n)
  uu <- sbias +t_crit * ssd * sqrt(1+ 1/n)
  
  # 1 new difference from the same difference distribution
  nd <- rnorm(1, mean =carcass.bias, sd = carcass.sd)
  
  #Check containment
  (nd >= ll) && (nd <=uu)
})

#Coverage estimate and 95% CI, normal approxiation.
coverage <- mean(within_t_loa)
se<- sqrt(coverage * (1 -coverage) / B)
ci<- c(lower = coverage -1.96 * se, upper = coverage +1.96 * se)

#Average LoA width across replicates
loa_widths <-replicate(B, {
  s <-rnorm(n, mean = carcass.bias, sd = carcass.sd)
  ssd <-sd(s)
  2 * t_crit * ssd * sqrt(1 +1/n)
})

#Show results as a list
results <-list(
  coverage =coverage,
  CI_lower=ci[1],
  CI_upper=ci[2],
  mean_LoA_width = mean(loa_widths)
)
results

#=============================== Task 4=========================================

#Simulating data for the bias removal example
set.seed(42)
n <-20
true_values <- rnorm(n, mean = 100, sd = 5)
bias <- 1.2
random_variability <- rnorm(n, mean = 0, sd = 2)
method1 <- true_values #Standard method
method2<- true_values + bias + random_variability #new method with bias

#BA plot before adjustment
bland_altman_plot(method2, method1,
                  title = "Bland–Altman Plot (Before Adjustment)")

#Applying bias adjustment. Subtracting mean difference from method 2.
diffs <- method2 -method1
method2_adj <- method2 - mean(diffs)

#BA plot after adjustment
bland_altman_plot(method2_adj, method1,
                  title ="Bland–Altman Plot (After Adjustment)")

#Actual bias for example
mean(diffs)