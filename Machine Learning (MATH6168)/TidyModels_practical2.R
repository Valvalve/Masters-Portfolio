######### SECTION 3.1 #########
### Install and load the tidymodels and glmnet packages
if(!require("tidymodels")) install.packages("tidymodels")
library(tidymodels)  # for the parsnip package, along with the rest of tidymodels

if(!require("glmnet")) install.packages("glmnet")
library(glmnet)  # for penalised regression

#
#
#
######### SECTION 3.2#########
### Load the data
if(!require("MASS")) install.packages("MASS")
library(MASS)

data("Boston", package = "MASS")

### Data splitting - 80% training, 20% testing
library(rsample)

set.seed(123) # for reproducibility
Boston_split <- Boston |> 
  initial_split(prop = 0.8)
Boston_train <- training(Boston_split)
Boston_test <- testing(Boston_split)
dim(Boston_train)
dim(Boston_test)

summary(Boston_train)
summary(Boston_test)
#
#
#
######### SECTION 3.3#########
# make recipe: specify all variables and scale
library(recipes)
Boston_recipe <- recipe(medv ~ ., data=Boston_train) |>
  step_scale(all_predictors())

# specify the model
library(parsnip)
library(tune)
#
#
#
######### SECTION 3.3.1 #########
######### RIDGE REGRESSION #########
# mixture specifies the type of penalized regression: 0 is ridge regression
reg_mod_ridge <-
  set_engine(
    linear_reg(penalty = tune(), mixture = 0),
    "glmnet"
  )

penalty_grid <- grid_regular(penalty(), levels=100)

# set workflow
library(workflows)
Boston_wflow <- workflow() |>
  add_model(reg_mod_ridge) |>
  add_recipe(Boston_recipe)

# tune the penalty hyperparameter using cross-validation
set.seed(2021)

validation_split <- vfold_cv(Boston_train, v = 10, strata = medv)

penalty_ridge <- tune_grid(object = reg_mod_ridge, preprocessor = Boston_recipe, 
                         resamples = validation_split, grid = penalty_grid, 
                         metrics = metric_set(rmse))

show_best(penalty_ridge, metric = "rmse")

penalty_ridge_best <- penalty_ridge %>% select_best(metric = "rmse")
penalty_ridge_best$penalty

# now plug in the best penalty value
reg_mod_ridge_updated <- set_engine(
  # mixture specifies the type of penalized regression: 0 is ridge regression
  linear_reg(penalty = penalty_ridge_best$penalty, mixture = 0),
  "glmnet"
)

# and update the workflow
Boston_wflow_ridge_updated <- Boston_wflow |>
  update_model(reg_mod_ridge_updated)

# now fit the ridge regression model with the best penalty value on training data
ridge_fit <- 
  Boston_wflow_ridge_updated %>% 
  fit(data = Boston_train)

# inspect summary
tidy(ridge_fit)

# print only non-zero coefficients
options(max.print = 10)
ridge_fit %>% 
  tidy() %>% 
  arrange(desc(estimate)) %>% 
  filter(estimate > 0.001)

# now predict for test data
predictions_test_ridge <- predict(ridge_fit, Boston_test)
predictions_test_ridge %>% head()

# model accuracy metrics
library(yardstick)

# augment data set to include predictions
Boston_aug_ridge <- ridge_fit |>
  augment(Boston_test)

# RMSE between true (test) data and model predictions
rmse_ridge <- rmse_vec(truth = Boston_aug_ridge$medv, estimate = Boston_aug_ridge$.pred)
rmse_ridge # we want this as close to 0 as possible

# R-squared
r2_ridge <- rsq_vec(truth = Boston_aug_ridge$medv, estimate = Boston_aug_ridge$.pred)
r2_ridge # we want this as close to 1 as possible

# do plotting of predictions versus data
library(ggplot2)
p <- ggplot(Boston_aug_ridge, aes(x = medv, y = .pred)) +
  geom_abline(lty = 2) +
  geom_point(alpha = 0.5)
p + coord_obs_pred()
p+ggtitle('Ridge')
#
#
#
######### SECTION 3.3.2 #########
######### LASSO REGRESSION #########
# mixture specifies the type of penalized regression: 1 is lasso regression
reg_mod_lasso <-
  set_engine(
    linear_reg(penalty = tune(), mixture = 1),
    "glmnet"
  )

# update existing workflow
Boston_wflow_lasso <- Boston_wflow |>
  update_model(reg_mod_lasso)

penalty_lasso <- tune_grid(object = reg_mod_lasso, preprocessor = Boston_recipe, 
                           resamples = validation_split, grid = penalty_grid, 
                           metrics = metric_set(rmse))

show_best(penalty_lasso, metric = "rmse")

penalty_lasso_best <- penalty_lasso %>% select_best(metric = "rmse")
penalty_lasso_best$penalty

# now plug in the best penalty value
reg_mod_lasso_updated <- set_engine(
  # mixture specifies the type of penalized regression: 1 is lasso regression
  linear_reg(penalty = penalty_lasso_best$penalty, mixture = 1),
  "glmnet"
)

# and update the workflow
Boston_wflow_lasso_updated <- Boston_wflow_lasso |>
  update_model(reg_mod_lasso_updated)

# now fit the lasso regression model with the best penalty value
lasso_fit <- 
  Boston_wflow_lasso_updated %>% 
  fit(data = Boston_train)

# inspect summary
tidy(lasso_fit)

# print only non-zero coefficients
options(max.print = 10)
lasso_fit %>% 
  tidy() %>% 
  arrange(desc(estimate)) %>% 
  filter(estimate > 0.001)

# now predict for test data
predictions_test_lasso <- predict(lasso_fit, Boston_test)
predictions_test_lasso %>% head()

# model accuracy metrics

# augment data set to include predictions
Boston_aug_lasso <- lasso_fit |>
  augment(Boston_test)

# RMSE between true (test) data and model predictions
rmse_lasso <- rmse_vec(truth = Boston_aug_lasso$medv, estimate = Boston_aug_lasso$.pred)
rmse_lasso # we want this as close to 0 as possible

# R-squared
r2_lasso <- rsq_vec(truth = Boston_aug_lasso$medv, estimate = Boston_aug_lasso$.pred)
r2_lasso # we want this as close to 1 as possible

# plot predictions versus data
p <- ggplot(Boston_aug_lasso, aes(x = medv, y = .pred)) +
  geom_abline(lty = 2) +
  geom_point(alpha = 0.5)
p + coord_obs_pred()
p+ggtitle('Lasso')

#
#
#
######### SECTION 3.3.3 #########
######### ELASTIC NET REGRESSION #########
reg_mod_elasticnet <-
  set_engine(
    # now both penalty and mixture are tuned
    linear_reg(penalty = tune(), mixture = tune()),
    "glmnet"
  )

# update existing workflow
Boston_wflow_elasticnet <- Boston_wflow |>
  update_model(reg_mod_elasticnet)

param_grid_EN <- grid_regular(penalty(), mixture(), levels=100)

penalty_elasticnet <- tune_grid(object = reg_mod_elasticnet, preprocessor = Boston_recipe, 
                           resamples = validation_split, grid = param_grid_EN, 
                           metrics = metric_set(rmse))

show_best(penalty_elasticnet, metric = "rmse")

penalty_elasticnet_best <- penalty_elasticnet %>% select_best(metric = "rmse")
penalty_elasticnet_best$penalty
penalty_elasticnet_best$mixture

# now plug in the best penalty value
reg_mod_elasticnet_updated <- set_engine(
  linear_reg(penalty = penalty_elasticnet_best$penalty, mixture = penalty_elasticnet_best$mixture),
  "glmnet"
)

# and update the workflow
Boston_wflow_elasticnet_updated <- Boston_wflow_elasticnet |>
  update_model(reg_mod_elasticnet_updated)

# now fit the elastic net regression model with the best penalty and mixture values
elasticnet_fit <- 
  Boston_wflow_elasticnet_updated %>% 
  fit(data = Boston_train)

# inspect summary
tidy(elasticnet_fit)

# print only non-zero coefficients
options(max.print = 10)
elasticnet_fit %>% 
  tidy() %>% 
  arrange(desc(estimate)) %>% 
  filter(estimate > 0.001)

# now predict for test data
predictions_test_elasticnet <- predict(elasticnet_fit, Boston_test)
predictions_test_elasticnet %>% head()

# augment data set to include predictions
Boston_aug_elasticnet <- elasticnet_fit |>
  augment(Boston_test)

# model accuracy metrics
# RMSE between true (test) data and model predictions
rmse_elasticnet <- rmse_vec(truth = Boston_aug_elasticnet$medv, estimate = Boston_aug_elasticnet$.pred)
rmse_elasticnet # we want this as close to 0 as possible

# R-squared
r2_elasticnet <- rsq_vec(truth = Boston_aug_elasticnet$medv, estimate = Boston_aug_elasticnet$.pred)
r2_elasticnet # we want this as close to 1 as possible

# plot predictions versus data
p <- ggplot(Boston_aug_elasticnet, aes(x = medv, y = .pred)) +
  geom_abline(lty = 2) +
  geom_point(alpha = 0.5)
p + coord_obs_pred()
p+ggtitle('Elastic net')
#
#
#
######### SECTION 3.4 #########
# Now compare between models
rmse_ridge # ridge has the lowest rmse, i.e. most accurate
rmse_lasso # third best
rmse_elasticnet # second best

r2_ridge # third best
r2_lasso # lasso has the lowest r2
r2_elasticnet # second best

# ridge regression shrinks all coefficients towards zero, but does not set them 
# to 0, hence all predictors are included in the predictive model
# lasso does force coefficients of less important predictors to zero, 
# hence reduces model complexity
# elastic net does both shrinkage and reduces model complexity
# accounting for both accuracy (e.g. rmse) and model simplicity 
# (number of predictors retained), 
# we could choose elastic net (or lasso)
# some formal model selection criteria (e.g. AIC) can be used to choose between models
