# Final Project Week 7
# Regularization and Tree-Based Models
# Elastic Net, Decision Tree, Random Forest, Boosted Trees

library(dplyr)
library(tidyverse)
library(tidymodels)
library(glmnet)
library(xgboost)

# set seed for reproducibility
set.seed(123)

# 5-fold cross-validation stratified on win
cv_folds <- vfold_cv(df_train, v = 5, strata = win)

# ELASTIC NET -----------------------------------------------------------------
# elastic net model specification
# LLM CITATION: Used CLAUDE for making en_spec
en_spec <- logistic_reg(
  penalty = tune(),
  mixture = tune()
) %>% 
  set_engine("glmnet") %>% 
  set_mode("classification")

# elastic net workflow
en_workflow <- workflow() %>% 
  add_recipe(log_recipe) %>% 
  add_model(en_spec)

# tuning grid
en_grid <- grid_regular(
  penalty(range = c(-4, 0)),
  mixture(range = c(0, 1)),
  levels = 10
)

# tune with cross-validation
# en_tune <- tune_grid(
#   en_workflow,
#   resamples = cv_folds,
#   grid = en_grid
# )

# save elastic net tuning to avoid rerunning time
if (file.exists("final-project/models/en_tune.rds")) {
  en_tune <- readRDS("final-project/models/en_tune.rds")
} else {
  en_tune <- tune_grid(en_workflow, resamples = cv_folds, grid = en_grid)
  saveRDS(en_tune, "final-project/models/en_tune.rds")
}

# TO-DO: In the actual report, show all the steps/commented out code
# Include hidden code at the bottom and comment it out

# view elastic net model
autoplot(en_tune)

# show best combinations by roc_auc
show_best(en_tune, metric = "roc_auc")
best_en <- select_best(en_tune, metric = "roc_auc")

# finalize workflow
en_final <- en_workflow %>% 
  finalize_workflow(best_en)

# fit on training
en_fit <- en_final %>% 
  fit(data = df_train)

# evaluate on test
en_preds <- en_fit %>% 
  predict(df_test) %>% 
  bind_cols(df_test %>% select(win))

# confusion matrix
conf_mat(en_preds, truth = win, estimate = .pred_class)

# accuracy
accuracy(en_preds, truth = win, estimate = .pred_class)

# The Elastic Net model got 65.2% accuracy.

# DECISION TREE ---------------------------------------------------------------
# decision tree model specification
dt_spec <- decision_tree(
  cost_complexity = tune(),
  tree_depth = tune(),
  min_n = tune()
) %>% 
  set_engine("rpart") %>% 
  set_mode("classification")

# workflow
dt_workflow <- workflow() %>% 
  add_recipe(log_recipe) %>% 
  add_model(dt_spec)

# tuning grid
dt_grid <- grid_regular(
  cost_complexity(range = c(-4, -1)),
  tree_depth(range = c(1, 10)),
  min_n(range = c(2, 20)),
  levels = 5
)

# tune with cross-validation
# dt_tune <- tune_grid(
#   dt_workflow,
#   resamples = cv_folds,
#   grid = dt_grid
# )

# save decision tree tuning to avoid rerunning time
if (file.exists("final-project/models/dt_tune.rds")) {
  dt_tune <- readRDS("final-project/models/dt_tune.rds")
} else {
  dt_tune <- tune_grid(dt_workflow, resamples = cv_folds, grid = dt_grid)
  saveRDS(dt_tune, "final-project/models/dt_tune.rds")
}

# view decision tree model
autoplot(dt_tune)

# show best combination by roc_auc
show_best(dt_tune, metric = "roc_auc")
best_dt <- select_best(dt_tune, metric = "roc_auc")

# finalize workflow
dt_final <- dt_workflow %>% 
  finalize_workflow(best_dt)

# fit on training
dt_fit <- dt_final %>% 
  fit(data = df_train)

# evaluate on test set
dt_preds <- dt_fit %>% 
  predict(df_test) %>% 
  bind_cols(df_test %>% select(win))

# confusion matrix
conf_mat(dt_preds, truth = win, estimate = .pred_class)

# accuracy
accuracy(dt_preds, truth = win, estimate = .pred_class)

# The Decision Tree model got a 76.4% accuracy, which is much better than
# Elastic Net (65.2%). This is evident in its 338
# correct losses and 447 correct wins. However, it still has 67 false negatives
# and 175 false positives. It tends to over-predict wins.

# RANDOM FOREST ---------------------------------------------------------------
# random forest model specification
rf_spec <- rand_forest(
  mtry = tune(),
  trees = tune(),
  min_n = tune()
) %>% 
  set_engine("ranger") %>% 
  set_mode("classification")

# workflow
rf_workflow <- workflow() %>% 
  add_recipe(log_recipe) %>% 
  add_model(rf_spec)

# tuning grid
# LLM CITATION: used CLAUDE to make rf_grid
rf_grid <- grid_regular(
  mtry(range = c(1, 10)),
  trees(range = c(100, 600)),
  min_n(range = c(2, 20)),
  levels = 5
)

# tune with cross-validation
# rf_tune <- tune_grid(
#   rf_workflow,
#   resamples = cv_folds,
#   grid = rf_grid
# )

# save random forest tuning to avoid rerunning time
if (file.exists("final-project/models/rf_tune.rds")) {
  rf_tune <- readRDS("final-project/models/rf_tune.rds")
} else {
  rf_tune <- tune_grid(rf_workflow, resamples = cv_folds, grid = rf_grid)
  saveRDS(rf_tune, "final-project/models/rf_tune.rds")
}

# view decision tree model
autoplot(rf_tune)

# show best combination by roc_auc
show_best(rf_tune, metric = "roc_auc")
best_rf <- select_best(rf_tune, metric = "roc_auc")

# finalize workflow
rf_final <- rf_workflow %>% 
  finalize_workflow(best_rf)

# fit on training
rf_fit <- rf_final %>% 
  fit(data = df_train)

# evaluate on test
rf_preds <- rf_fit %>% 
  predict(df_test) %>% 
  bind_cols(df_test %>% select(win))

# confusion matrix
conf_mat(rf_preds, truth = win, estimate = .pred_class)

# accuracy
accuracy(rf_preds, truth = win, estimate = .pred_class)

# The Random Forest model has significantly better performance than all models.
# So far, Elastic Net has an accuracy of
# 65.2%, Decision Tree has an accuracy of 76.4%, and now Random Forest has an
# accuracy of 90.6%. 
# It looks like the Random Forest model is able to predict 471 correct losses
# and 459 correct wins. There are 55 false negatives and 42 false positives,
# which does not show any biases unlike Decision Tree. 

# BOOSTED TREES ---------------------------------------------------------------
# boosted trees model specification
# LLM CITATION: CLAUDE made bt_spec
bt_spec <- boost_tree(
  trees = tune(),
  learn_rate = tune(),
  tree_depth = tune(),
  min_n = tune(),
) %>% 
  set_engine("xgboost") %>% 
  set_mode("classification")

# workflow
bt_workflow <- workflow() %>% 
  add_recipe(log_recipe) %>% 
  add_model(bt_spec)

# tuning grid
# LLM CITATION: CLAUDE made bt_grid
bt_grid <- grid_regular(trees(range = c(100, 600)),
                        learn_rate(range = c(-3, -1)),
                        tree_depth(range = c(1, 10)),
                        min_n(range = c(2, 20)),
                        levels = 4)

# tune with cross-validation
# bt_tune <- tune_grid(
#   bt_workflow,
#   resamples = cv_folds,
#   grid = bt_grid
# )

# save boosted trees tuning to avoid rerunning time
if (file.exists("final-project/models/bt_tune.rds")) {
  bt_tune <- readRDS("final-project/models/bt_tune.rds")
} else {
  bt_tune <- tune_grid(bt_workflow, resamples = cv_folds, grid = bt_grid)
  saveRDS(bt_tune, "final-project/models/bt_tune.rds")
}

# view boosted trees model
bt_view <- autoplot(bt_tune)
bt_view

# show best combination by roc_auc
show_best(bt_tune, metric = "roc_auc")
best_bt <- select_best(bt_tune, metric = "roc_auc")

# finalize workflow
bt_final <- bt_workflow %>% 
  finalize_workflow(best_bt)

# fit on training
bt_fit <- bt_final %>% 
  fit(data = df_train)

# evaluate on test
bt_preds <- bt_fit %>% 
  predict(df_test) %>% 
  bind_cols(df_test %>% select(win))

# confusion matrix
conf_mat(bt_preds, truth = win, estimate = .pred_class)

# accuracy
accuracy(bt_preds, truth = win, estimate = .pred_class)

# The Boosted Trees model has the best performance compared to all of the other
# models. Just as a reminder, Elastic Net: 65.2%,
# Decision Tree: 76.4%, Random Forest: 90.6%, and Boosted Trees: 96%.
# In the confusion matrix, it shows the model predicting 492 correct Losses
# and 494 correct Wins. It incorrectly predicted 20 losses and 21 wins. This
# model is the best for its minimal and symmetrical errors. 

# EVALUATE TOP TWO MODELS -----------------------------------------------------
# Boosted Trees and Random Forest

# boosted trees prob and class predictions combined
bt_preds_full <- bt_fit %>% 
  predict(df_test, type = "prob") %>% 
  bind_cols(predict(bt_fit, df_test)) %>% 
  bind_cols(df_test %>% select(win))

# confusion matrix boosted trees
conf_mat(bt_preds_full, truth = win, estimate = .pred_class)

# accuracy boosted trees
accuracy(bt_preds_full, truth = win, estimate = .pred_class)

# roc auc boosted trees
roc_auc(bt_preds_full, truth = win, .pred_Win)

# sensitivity boosted trees
sensitivity(bt_preds_full, truth = win, estimate = .pred_class)

# specificity boosted trees
specificity(bt_preds_full, truth = win, estimate = .pred_class)

# precision boosted trees
precision(bt_preds_full, truth = win, estimate = .pred_class)

# f1 score
f_meas(bt_preds_full, truth = win, estimate = .pred_class)

# roc curve plot
roc_curve(bt_preds_full, truth = win, .pred_Loss) %>% 
  autoplot() +
  labs(title = "Boosted Trees ROC Curve")

# random forest prob and class predictions combined
rf_preds_full <- rf_fit %>% 
  predict(df_test, type = "prob") %>% 
  bind_cols(predict(rf_fit, df_test)) %>% 
  bind_cols(df_test %>% select(win))

# confusion matrix random forest
conf_mat(rf_preds_full, truth = win, estimate = .pred_class)

# accuracy random forest
accuracy(rf_preds_full, truth = win, estimate = .pred_class)

# roc auc random forest
roc_auc(rf_preds_full, truth = win, .pred_Win)

# sensitivity random forest
sensitivity(rf_preds_full, truth = win, estimate = .pred_class)

# specificity random forest
specificity(rf_preds_full, truth = win, estimate = .pred_class)

# precision random forest
precision(rf_preds_full, truth = win, estimate = .pred_class)

# f1 score
f_meas(rf_preds_full, truth = win, estimate = .pred_class)

# roc curve plot
roc_curve(rf_preds_full, truth = win, .pred_Loss) %>% 
  autoplot() +
  labs(title = "Random Forest ROC Curve")
