######### SECTION 3.1 #########
### Install and load the tidymodels package
if(!require("tidymodels")) install.packages("tidymodels")
library(tidymodels)  # for the parsnip package, along with the rest of tidymodels

#
#
#
######### SECTION 3.2#########
### Load the data
if(!require("mlbench")) install.packages("mlbench")
library(mlbench)

data("PimaIndiansDiabetes2", package = "mlbench")

# Remove NAs
PimaIndiansDiabetes2 <- na.omit(PimaIndiansDiabetes2)

# Inspect the data
summary(PimaIndiansDiabetes2)

### Data splitting - 80% training, 20% testing
library(rsample)

set.seed(123) # for reproducibility
pima_split <- PimaIndiansDiabetes2 |> 
  initial_split(prop = 0.8)
pima_train <- training(pima_split)
pima_test <- testing(pima_split)
dim(pima_train)
dim(pima_test)

#
#
#
######### SECTION 3.3#########
# linear SVM
#
if(!require("kernlab")) install.packages("kernlab")
library(kernlab)

# create linear SVM specification by setting degree = 1 in a polynomial SVM model.
svm_linear_spec <- svm_poly(degree = 1) |>
  set_mode("classification") |>
  set_engine("kernlab", scaled = FALSE)

# define workflow by tuning cost hyperparameter with cross-validation
# original traing data set will be split into validation folds
svm_linear_wf <- workflow() |>
  add_model(svm_linear_spec |> set_args(cost = tune())) |>
  add_formula(diabetes ~ .)

set.seed(1234)
folds <- vfold_cv(pima_train, v=10, strata = diabetes)

# parameter grid
param_grid <- grid_regular(cost(), levels = 10)

# run CV
tune_res <- tune_grid(
  svm_linear_wf, 
  resamples = folds, 
  grid = param_grid
)

# plot CV results
autoplot(tune_res)

# optimal cost value
best_cost <- select_best(tune_res, metric = "accuracy")
best_cost$cost

# update workflow
svm_linear_final <- finalize_workflow(svm_linear_wf, best_cost)

# fit SVM on training data with tuned cost hyperparameter
svm_linear_fit <- svm_linear_final |> fit(pima_train)

## assess predictive model on testing data: gives predicted class, and predicted probability for every class (non-diseased, diseased)
bind_cols(
  predict(svm_linear_fit, pima_test),
  predict(svm_linear_fit, pima_test, type = "prob")
)

# confusion matrix
augment(svm_linear_fit, new_data = pima_test) |>
  conf_mat(truth = diabetes, estimate = .pred_class)

# correct classification rate (testing data)
augment(svm_linear_fit, new_data = pima_test) |>
  accuracy(truth = diabetes, estimate = .pred_class) 

# ROC curve
# with the roc_curve() function 
# we pass the predicted class probability (.pred_neg) instead of the 
# predicted class (.pred_class) from the confusion matrix or accuracy function
augment(svm_linear_fit, new_data = pima_test) |>
  roc_curve(truth = diabetes, .pred_neg) 

augment(svm_linear_fit, new_data = pima_test) |>
  roc_curve(truth = diabetes, .pred_neg) |>
  autoplot()

# AUC: want this close to 1
augment(svm_linear_fit, new_data = pima_test) |>
  roc_auc(truth = diabetes, .pred_neg)

#
#
#
######### SECTION 3.4#########
# non-linear SVM with a radial basis kernel

# specify non-linear SVM
svm_rbf_spec <- svm_rbf() |>
  set_mode("classification") |>
  set_engine("kernlab")

# specify workflow
svm_rbf_wf <- workflow() |>
  add_model(svm_rbf_spec |> set_args(cost = tune(), rbf_sigma = tune())) |>
  add_formula(diabetes ~ .)

# parameter grid
param_grid_CS <- grid_regular(cost(), rbf_sigma(), levels=10)

# run CV
tune_res <- tune_grid(
  svm_rbf_wf, 
  resamples = folds, 
  grid = param_grid_CS
)

# plot CV results
autoplot(tune_res)

# optimal hyperparameter values
best_cost_sigma <- select_best(tune_res, metric = "accuracy")
best_cost_sigma$cost
best_cost_sigma$rbf_sigma

# update workflow
svm_rbf_final <- finalize_workflow(svm_rbf_wf, best_cost_sigma)

# fit SVM on training data with tuned cost and sigma hyperparameters
svm_rbf_fit <- svm_rbf_final |> fit(pima_train)

## assess predictive model on testing data: gives predicted class, and predicted probability for every class (non-diseased, diseased)
bind_cols(
  predict(svm_rbf_fit, pima_test),
  predict(svm_rbf_fit, pima_test, type = "prob")
)

# confusion matrix
augment(svm_rbf_fit, new_data = pima_test) |>
  conf_mat(truth = diabetes, estimate = .pred_class)

# correct classification rate (testing data)
augment(svm_rbf_fit, new_data = pima_test) |>
  accuracy(truth = diabetes, estimate = .pred_class, type='prob') 

# ROC curve
# with the roc_curve() function 
# we pass the predicted class probability (.pred_neg) instead of the 
# predicted class (.pred_class) from the confusion matrix or accuracy function
augment(svm_rbf_fit, new_data = pima_test) |>
  roc_curve(truth = diabetes, .pred_neg) 

augment(svm_rbf_fit, new_data = pima_test) |>
  roc_curve(truth = diabetes, .pred_neg) |>
  autoplot()

# AUC: want this close to 1
augment(svm_rbf_fit, new_data = pima_test) |>
  roc_auc(truth = diabetes, .pred_neg)

# comparable results for linear SVM and non-linear SVM