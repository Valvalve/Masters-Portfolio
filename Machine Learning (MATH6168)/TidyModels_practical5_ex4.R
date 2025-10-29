######### SECTION 3.1 #########
### Install and load the tidymodels package
if(!require("tidymodels")) install.packages("tidymodels")
library(tidymodels)  # for the parsnip package, along with the rest of tidymodels
#
#
#
######### SECTION 4.2#########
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
#
#
#
######### SECTION 4.3#########
if(!require("rpart.plot")) install.packages("rpart.plot")
library("rpart.plot")

# specify tree
tree_spec <- decision_tree() |>
  set_engine("rpart")

# set regression mode
reg_tree_spec <- tree_spec |>
  set_mode("regression")

# fit regression tree
reg_tree_fit <- fit(reg_tree_spec, medv ~ ., Boston_train)
reg_tree_fit

# inspect predictive accuracy on testing data
augment(reg_tree_fit, new_data = Boston_test) |>
  rmse(truth = medv, estimate = .pred)

# visualise tree
reg_tree_fit |>
  extract_fit_engine() |>
  rpart.plot()

# next tune complexity 
# update workflow
reg_tree_wf <- workflow() |>
  add_model(reg_tree_spec |> set_args(cost_complexity = tune())) |>
  add_formula(medv ~ .)

set.seed(1234)
# use k-fold cross-validation
Boston_fold <- vfold_cv(Boston_train)

# grid range for complexity hyperparameter
param_grid <- grid_regular(cost_complexity(range = c(-4, -1)), levels = 10)

# tune cost complexity
tune_res <- tune_grid(
  reg_tree_wf, 
  resamples = Boston_fold, 
  grid = param_grid
)

# show which values of cost complexity give highest accuracy
autoplot(tune_res)

# select best value
best_complexity <- select_best(tune_res, metric = "rmse")

# update workflow
reg_tree_final <- finalize_workflow(reg_tree_wf, best_complexity)

# refit tree
reg_tree_final_fit <- fit(reg_tree_final, data = Boston_train)
reg_tree_final_fit

# visualise optimal tree
reg_tree_final_fit |>
  extract_fit_engine() |>
  rpart.plot()

# inspect testing accuracy
augment(reg_tree_final_fit, new_data = Boston_test) |>
  rmse(truth = medv, estimate = .pred)

# inspect scatterplot of predictions against testing values
augment(reg_tree_final_fit, new_data = Boston_test) |>
  ggplot(aes(medv, .pred)) +
  geom_abline() +
  geom_point(alpha = 0.5)

#
#
#
######### SECTION 4.4#########
# bagging tree
if(!require("randomForest")) install.packages("randomForest")
# a bagging model is the same as a random forest where mtry is equal to the number of predictors, .cols()
bagging_spec <- rand_forest(mtry = .cols()) |>
  set_engine("randomForest") |>
  set_mode("regression") # regression tree

# fit bagging regression tree
bagging_fit <- fit(bagging_spec, medv ~ ., data = Boston_train)

# inspect testing accuracy
augment(bagging_fit, new_data = Boston_test) |>
  rmse(truth = medv, estimate = .pred)

# inspect scatterplot of predictions against testing values
augment(bagging_fit, new_data = Boston_test) |>
  ggplot(aes(medv, .pred)) +
  geom_abline() +
  geom_point(alpha = 0.5)
#
#
#
######### SECTION 4.5#########
# random forest
# experiment with different values of mtry, or better, optimise
rf_spec <- rand_forest(mtry = 6) |>
  set_engine("randomForest") |>
  set_mode("regression")

# fit random forest regression model
rf_fit <- fit(rf_spec, medv ~ ., data = Boston_train)

# inspect testing accuracy
augment(rf_fit, new_data = Boston_test) |>
  rmse(truth = medv, estimate = .pred)

# inspect scatterplot of predictions against testing values
augment(rf_fit, new_data = Boston_test) |>
  ggplot(aes(medv, .pred)) +
  geom_abline() +
  geom_point(alpha = 0.5)

#
#
#
######### SECTION 4.6#########
# boosting
if(!require("xgboost")) install.packages("xgboost")

# set tree = 5000 to grow 5000 trees with a maximal depth of 4 by setting tree_depth = 4. 
# these values should be tuned for maximising predicting accuracy
boost_spec <- boost_tree(trees = 5000, tree_depth = 4) |>
  set_engine("xgboost") |>
  set_mode("regression")

# fit bossting tree model
boost_fit <- fit(boost_spec, medv ~ ., data = Boston_train)

# inspect testing accuracy
augment(boost_fit, new_data = Boston_test) |>
  rmse(truth = medv, estimate = .pred)

# inspect scatterplot of predictions against testing values
augment(boost_fit, new_data = Boston_test) |>
  ggplot(aes(medv, .pred)) +
  geom_abline() +
  geom_point(alpha = 0.5)

#
#
######### SECTION 4.7#########
# BART
tidymodels_prefer() # uses the conflicted package to handle common conflicts with tidymodels and other packages; without this command dbarts classification returns an error

if(!require("dbarts")) install.packages("dbarts")

# specify bart regression tree
# no of trees set needs tuning for maximised predictive accuracy
bart_spec <- bart() |> 
  set_engine("dbarts") |> 
  set_mode("regression")

# fit bart
bart_fit <- fit(bart_spec, medv ~ ., data = Boston_train)

# inspect testing accuracy
augment(bart_fit, new_data = Boston_test) |>
  rmse(truth = medv, estimate = .pred)

# inspect scatterplot of predictions against testing values
augment(bart_fit, new_data = Boston_test) |>
  ggplot(aes(medv, .pred)) +
  geom_abline() +
  geom_point(alpha = 0.5)
