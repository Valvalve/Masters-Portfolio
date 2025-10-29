#=======================Task1============================================
#\u00B5g/m\u00B3 for units in graphs.

#Libraries for Task 1.
library(car)
library(ggplot2)
library(maps)

#1.2

#Loading data and reformatting
ny <- read.csv("NY_ozone_data.csv", header = TRUE)
ny$month_lab <-factor(ifelse(ny$month == 7, "Jul", "Aug"), levels = c("Jul","Aug"))
ny$date <- as.Date(sprintf("%04d-%02d-%02d",ny$year,ny$month, ny$day))

#Finds missing rows by counting up.
na_cols <-sort(colSums(is.na(ny)), decreasing = TRUE); print(na_cols[na_cols > 0])

#Basic summaries of o8hrmax
summary(ny$o8hrmax)
by(ny$o8hrmax,ny$month_lab, summary)

#1.3

#QQ-plots by month and some weird unicode to get units on graph.
par(mfrow=c(1,2))
hist(ny$o8hrmax, breaks=30, main="o8hrmax", xlab="\u00B5g/m\u00B3")
qqnorm(ny$o8hrmax[!is.na(ny$o8hrmax)]);qqline(ny$o8hrmax[!is.na(ny$o8hrmax)], col="red")
par(mfrow=c(1,1))

#Box-cox transformation
bc <- powerTransform(lm(o8hrmax ~1, data =ny), family = "bcPower")
lambda <- as.numeric(coef(bc))
confint(bc)
ny$o8_bc<-bcPower(ny$o8hrmax, lambda = lambda)

#QQ plot after the box-cox transformation
par(mfrow=c(1,2))
hist(ny$o8_bc,breaks=30, main=paste0("o8_bc (\u03BB=", round(lambda,3), ")"), xlab="Transformed Units")
qqnorm(ny$o8_bc[!is.na(ny$o8_bc)]);qqline(ny$o8_bc[!is.na(ny$o8_bc)], col="red")
par(mfrow=c(1,1))

#July vs august on transformed scale + paired t-test
sm_bc <-aggregate(o8_bc ~ site + month_lab, ny, mean, na.rm = TRUE)
sm_bc<-reshape(sm_bc, idvar="site", timevar="month_lab",direction="wide")
sm_bc <-sm_bc[complete.cases(sm_bc), ]
# Paired t-test
t_res<-t.test(sm_bc$o8_bc.Aug, sm_bc$o8_bc.Jul,paired=TRUE)
print(t_res)


#1.1 NY map like figure 6.3 Sahu (2022)
sites_map <-unique(ny[, c("site", "long", "lat")])
names(sites_map)<-c("site","Longitude", "Latitude")
sites_map$site <-as.integer(as.character(sites_map$site))
sites_map<- sites_map[order(sites_map$site), ]

ny_map <- map_data("state", "new york")

#Plotting
ggplot() +
  geom_polygon(data=ny_map, aes(long, lat, group = group), fill =NA, colour = "black", linewidth = 0.5) +
  coord_quickmap(xlim= range(ny_map$long), ylim = range(ny_map$lat)) +
  geom_point(data= sites_map, aes(Longitude,Latitude), shape = 21, fill = "black", size = 1) +
  geom_text(data = sites_map, aes(Longitude, Latitude, label = site), colour = "red", vjust =-0.6, size = 4) +
  labs(title = "The 28 air pollution monitoring sites in New York", x = "Longitude", y = "Latitude") +
  theme_bw() +
  theme(panel.background = element_rect(fill="grey95", colour = NA), plot.background  = element_rect(fill = "grey95", colour = NA))


#1.4 Temporal patterns and correltions.
#Finding state wide daily mean.
daily_bc <- aggregate(o8_bc ~ date, ny,mean, na.rm=TRUE)
#temporal plot of the mean.
ggplot(daily_bc, aes(date, o8_bc)) +
  geom_line() +
  geom_smooth(method= "loess", span=0.2,se=TRUE) +
  labs(x=NULL,y="Statewide daily mean (transformed o8)", title="o8_bc: Temporal trend (Jul–Aug 2006)") +
  theme_minimal()

#heatmap of o8hrmax per site per day
min_val<- min(ny$o8hrmax,na.rm =TRUE)
max_val<- max(ny$o8hrmax,na.rm = TRUE)
#Heatmap plot.
ggplot(ny, aes(date, factor(site), fill = o8hrmax)) +
  geom_tile() +
  scale_fill_viridis_c(
    na.value = "pink", limits =c(min_val,max_val), breaks= seq(min_val, max_val, length.out = 5),
    labels= scales::number_format(accuracy = 0.1)) +
  labs(x=NULL, y = "Site",fill  = "\u00B5g/m\u00B3",title ="o8hrmax: Daily 8-hour maximum average ozone concentration (\u00B5g/m\u00B3)") +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 6))

#Cross site correlation heatmap
wide_bc<- reshape(ny[, c("date","site","o8_bc")], idvar="date", timevar="site", direction="wide")
cors_bc<- cor(wide_bc[, -1], use="pairwise.complete.obs")
dfc<- as.data.frame(as.table(cors_bc)); names(dfc) <- c("Site_i","Site_j","corr")
#Getting rid of o8_bc prefix in site names.
dfc$Site_i<-as.integer(gsub("o8_bc.", "", dfc$Site_i))
dfc$Site_j<-as.integer(gsub("o8_bc.", "", dfc$Site_j))
#limit correlation to -1 to 1.
dfc$corr   <-pmax(pmin(dfc$corr, 1), -1)  

#correlation heatmap plot
ggplot(dfc, aes(Site_i, Site_j, fill = corr)) +
  geom_tile() +
  scale_fill_distiller(palette="RdBu", direction=-1, limits=c(-1,1), oob=scales::squish, na.value="grey85") +
  scale_x_continuous(breaks=1:28)+
  scale_y_continuous(breaks=1:28)+
  coord_fixed(expand = FALSE) +
  labs(x="Site", y="Site",title="o8_bc: Correlation between sites", fill="Correlation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle=90, vjust=0.5, size=7),axis.text.y=element_text(size=7))


#The distamce vs correlation plot section
site_ids <- as.integer(gsub("^o8_bc\\.", "",colnames(wide_bc)[-1]))

#create coordinates in that exact order
coords_all<- unique(ny[, c("site","utmx","utmy")])
coords_all$site<- as.integer(as.character(coords_all$site))
coords_ord<- coords_all[match(site_ids, coords_all$site),c("utmx","utmy")]

#the pairwisee distances and pair to correlations
D<- as.matrix(dist(coords_ord))
C<- cors_bc
k<-which(upper.tri(C),arr.ind = TRUE)

dc <- data.frame(dist = D[k],corr = C[k])

#the actual plot of correlation vs distance
ggplot(dc, aes(dist, corr))+
  geom_point(alpha = 0.6)+
  geom_smooth(method = "loess", se = FALSE) +
  labs(x = "Inter-site distance (UTM metres)",y="Correlation",title = "o8_bc: Correlation vs distance") +
  theme_minimal()


#=======================Task2============================================
#libraries for this task.
library(car)
library(MissMech)

#2.1 missing data patterns
#checks overall missing data, 
#identifies the site with the most missing days, and marks each missing entry
sites <-sort(unique(ny$site))
dates <-seq(as.Date("2006-07-01"), as.Date("2006-08-31"), by="day")
#merging data
g <- merge(expand.grid(site = sites, date = dates),ny[, c("site","date","o8_bc")], by = c("site","date"), all.x = TRUE)

#counts the fraction of NA values across all site-date pairs.
prop_missing <-mean(is.na(g$o8_bc))
cat("Overall missing proportion:", round(100*prop_missing,2), "%\n")

#counts how many days are missing for each site.
miss_by_site <- aggregate(is.na(o8_bc) ~ site, g, sum)
names(miss_by_site)[2] <- "n_missing_days"
miss_by_site <-miss_by_site[order(-miss_by_site$n_missing_days), ]
print(head(miss_by_site, 1))

#marks missing days
g$miss <-is.na(g$o8_bc)

#seeing mising days by month
g$month_lab <- factor(format(g$date, "%b"),levels = c("Jul","Aug"))
print(tapply(g$miss, g$month_lab, mean) *100)
print(table(g$month_lab, g$miss))

#seeing if missing dates are clustered
miss_by_date <- aggregate(miss ~ date, g, sum)
head(miss_by_date[order(-miss_by_date$miss),], 3)

#Longest consecutive gap per site
g <- g[order(g$site, g$date), ]
max_run<-by(g$miss, g$site, function(x) with(rle(x), if (any(values)) max(lengths[values]) else 0))
max_run<-data.frame(site = as.integer(names(max_run)),longest_gap_days = as.vector(max_run))
max_run[order(-max_run$longest_gap_days), ][1:5, ]

#Plot of missing dates per site
plot(miss_by_date$date, miss_by_date$miss, type= "h",xlab = "", ylab= "Sites missing", main= "Sites missing by date")

#2.2 missingness, Little and Rubin.

#rebuilding grid to include extra covariates
g <- merge(expand.grid(site = sites, date = dates),ny[, c("site","date","o8_bc","maxtemp","wdsp","rh")],by = c("site","date"), all.x = TRUE)
g$miss  <- as.integer(is.na(g$o8_bc))
g$month <- factor(ifelse(format(g$date, "%m")=="07", "Jul", "Aug"),levels = c("Jul","Aug"))

#MCAR test on transformed ozone
print(TestMCARNormality(g[, c("o8_bc","maxtemp","wdsp","rh")]))

#MAR test to see if missingness depend on the observed.
d<-g[complete.cases(g[, c("maxtemp","wdsp","rh")]), ]
fit1<-glm(miss ~ month + factor(site), family = binomial, data = d)
fit2 <-glm(miss ~ month + maxtemp + wdsp + rh + factor(site),family = binomial, data = d)

#Print the fitted models and anova results
print(anova(fit1,test ="Chisq"))
print(anova(fit2,test ="Chisq"))
summary(fit2)

#2.3
#Finding per site median
sm <-aggregate(o8_bc ~ site +month_lab, ny, median, na.rm = TRUE)

#Joining and filling only thr missing values 
ny <-merge(ny, sm, by = c("site","month_lab"), all.x = TRUE, suffixes = c("","_sm"))
ny$o8_bc_imp <-ifelse(is.na(ny$o8_bc), ny$o8_bc_sm, ny$o8_bc)
ny$o8_bc_sm <- NULL

#Checking NAs before and after imputation
cat("NAs before:", sum(is.na(ny$o8_bc))," | NAs after:", sum(is.na(ny$o8_bc_imp)), "\n")

#2.4
#Marking imputed rows
ny$was_imputed <- is.na(ny$o8_bc)
#Subsetting to site 23
wp <-subset(ny, site == 23)

#quick check to see how many imputations
print(with(wp,table(month_lab, was_imputed)))

#Welch t-test
#WITH imputations test
tt_all <-t.test(o8_bc_imp ~ month_lab,data = wp)
print(tt_all)

#WITHOUT imputations test
tt_obs <- t.test(o8_bc ~ month_lab,data=subset(wp, !was_imputed))
print(tt_obs)

#===============Task3========================================================
#3.1
#Creating data frame as required
sites_ref <-unique(ny[, c("site","long","lat","utmx","utmy")])
sites_ref <-sites_ref[order(sites_ref$site), ]
sites_ref

#3.2 creating dataframe as required again
means_28<-aggregate(cbind(o8_bc, maxtemp, wdsp, rh) ~ site,ny,mean, na.rm = TRUE)
sites28<-merge(sites_ref, means_28, by="site")
sites28

#3.3
#Loading library for this task
library(geoR)

#grabbing cooridinates
coords<- as.matrix(sites28[, c("utmx","utmy")])
z<- sites28$o8_bc

#creating variogram cloud
vg <-variog(coords = coords, data = z, option = "cloud")

#plot cloud with the lowess smooth line
plot(vg$u, vg$v, pch = 20, cex = .6, xlab = "Distance h (m, UTM)", ylab = "Semivariance γ(h)",main = "Variogram cloud — o8_bc (Box–Cox)")
lines(lowess(vg$u, vg$v, f = 0.3), col = "red", lwd = 2)

#=======================Task4==================================================

#4.1
#Test-site IDs from the brief
test_sites <-c(8,11,12,14,18,21,24,28)

#Row indices in sites28
valid_idx <-which(sites28$site %in% test_sites)

#splitting into train and test sets
test_sites28<-sites28[ valid_idx, ]
train_sites28<-sites28[-valid_idx, ]
test_sites28
train_sites28


#4.2
# Fit the model on the training set
lm_fit <-lm(o8_bc ~ maxtemp + wdsp+ rh, data = train_sites28)

# Inspect results
summary(lm_fit)

#check model fit
par(mfrow = c(2, 2))
plot(lm_fit)

#4.3
#Extract and merge
raw_means<- aggregate(o8hrmax ~ site, ny, mean, na.rm = TRUE)
te<- merge(test_sites28[,c("site","maxtemp","wdsp","rh")], raw_means, by = "site")
y <-te$o8hrmax

#do inverse box-cox transformation for o8_bc
inv_bc <- function(z, lambda) if (abs(lambda) < 1e-8) exp(z) else (pmax(1+lambda*z, 0))^(1/lambda)

#predict and fit
pr<- predict(lm_fit, newdata = te, interval = "prediction", level = 0.95)
fitR<- inv_bc(pr[,"fit"], lambda)
lwrR<- inv_bc(pr[,"lwr"],lambda)
uprR <- inv_bc(pr[,"upr"],lambda)

#validation metrics as required
lm_metrics <- c(
  RMSE= sqrt(mean((y - fitR)^2)),
  MAE = mean(abs(y-fitR)),
  Coverage= mean(y >= lwrR & y <= uprR)* 100
)
lm_metrics

#4.4
#loading necessary library for this task
library(bmstdr)

#rebuild data frame with o8hrmax instead of transformed version
raw_means <-aggregate(o8hrmax ~ site, ny, mean, na.rm = TRUE)
df28 <- merge(sites28[, c("site","long","lat","utmx","utmy","maxtemp","wdsp","rh")],raw_means, by="site")
#order by site number
df28 <- df28[order(df28$site), ]

#Indices of the 8 test sites (same split as 4.1)
test_sites <-c(8,11,12,14,18,21,24,28)
valid_idx <-which(df28$site %in% test_sites)

#Fitting the bayseian model with sqrt transformation
fitB <- Bsptime(formula = o8hrmax ~ maxtemp + wdsp + rh,data = df28, model = "lm", scale.transform = "SQRT", validrows = valid_idx,
                mchoice = FALSE,plotit = TRUE
                )

#extract validation metrics as required
bayes_metrics <-fitB$stats
bayes_metrics

#lis the previous linear model metrics
lm_metrics2 <- c(
  RMSE= unname(lm_metrics["RMSE"]),
  MAE = unname(lm_metrics["MAE"]),
  CRPS= NA_real_,
  Coverage= unname(lm_metrics["Coverage"])
)

#list the bayesian model metrics
bayes_metrics2 <- c(
  RMSE     = unname(bayes_metrics$rmse),
  MAE      = unname(bayes_metrics$mae),
  CRPS     = unname(bayes_metrics$crps),
  Coverage = unname(bayes_metrics$cvg)
)

#bind both lists into neat comparison
round(rbind(Classical_BC =lm_metrics2,Bayes_sqrt= bayes_metrics2), 3)


#============ Task 5===============================================

#Loading libraries quietly for this task
suppressPackageStartupMessages({
  library(tidymodels)
  library(dials)
  library(kableExtra)
  library(yardstick)
  library(skimr)
  library(dplyr)
  library(tidyr)
})

#Creating sites28_raw = sites28 but swappinng o8_bc for o8hrmax.
sites28_raw <-sites28
sites28_raw$o8hrmax <- ny |>
  group_by(site) |>
  summarise(o8hrmax =mean(o8hrmax, na.rm = TRUE)) |>
  pull(o8hrmax)

df <-sites28_raw

#Specifying the training and testing split
set.seed(42)
df_full <- df |>
  drop_na()

#Training and test sets like in task4.
test_sites <- c(8,11,12,14,18,21,24,28)
df_train<- df_full |>dplyr::filter(!site %in% test_sites)
df_test  <- df_full |>dplyr::filter( site %in% test_sites)

#Defining cross-validation, with 10 folds and 5 repeats for training set.
df_folds <- vfold_cv(df_train, v = 10,repeats = 5, strata = NULL)

#Specifying the recipe.
df_recipe <-recipe(o8hrmax ~ maxtemp + wdsp + rh + utmx + utmy, data = df_train) |>
  step_dummy(all_nominal_predictors())

#Specifying the engine to be used.
rf_spec <- rand_forest(
  mtry= tune(),
  min_n = tune(),
  trees= 1000
) |>
  set_mode("regression") |>
  set_engine("randomForest")

#setting up the tuning grid.
df_grid <- grid_regular(
  parameters(
    mtry(range =c(1, 5)),
    min_n(range =c(2L, 10L))
  ),
  levels = 5
)

#Setting up the workflow.
df_workflow<-workflow() |>
  add_recipe(df_recipe) |>
  add_model(rf_spec)

#Tuning
df_tune <- df_workflow |>
  tune_grid(
    resamples = df_folds,
    grid = df_grid,
    metrics = metric_set(rmse, mae),
    control =control_grid(save_pred =TRUE, verbose =FALSE)
  )

#Plot the tuning results
autoplot(df_tune) +
  ggtitle("Tuning Results for Random Forest Model") +
  xlab("Tuning Configuration") +
  ylab("RMSE / MAE") +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

#Show the best 3 models
df_tune |>
  show_best(metric = "rmse", n = 3) |>
  select(mtry, min_n, RMSE = mean, `Std. Error` = std_err) |>
  mutate(
    RMSE = round(RMSE, 3),
    `Std. Error` =round(`Std. Error`, 4)
  )

#Extracting the parameters from the best RF model.
best_params <-select_best(df_tune, metric = "rmse")

#Finalising the workflow.
final_df_workflow <- df_workflow |>
  finalize_workflow(best_params)

#Fitting the final model.
df_fit <- final_df_workflow |>
  fit(df_train)

#Predict on the test set
df_test_pred <- predict(df_fit, df_test) |>
  bind_cols(df_test)

#Metrics
rmse(df_test_pred, truth =o8hrmax, estimate =.pred)
mae(df_test_pred, truth =o8hrmax, estimate =.pred)








