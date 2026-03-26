# Final Project Week 8
# Compare Model Performances
# Conduct Bias-Variance Analysis

library(tidyverse)

# set seed for reproducibility
set.seed(123)

# MODEL PERFORMANCE -----------------------------------------------------------

# cross-validation accuracy for baseline model
log_rs_metrics <- collect_metrics(log_rs)
log_rs_metrics

# cross-validation accuracy for elastic net model
en_tune_metrics <- show_best(en_tune, metric = "roc_auc")
en_tune_metrics

# cross-validation accuracy for decision tree model
dt_tune_metrics <- show_best(dt_tune, metric = "roc_auc")
dt_tune_metrics

# cross-validation accuracy for random forest model
rf_tune_metrics <- show_best(rf_tune, metric = "roc_auc")
rf_tune_metrics

# cross-validation accuracy for boosted trees model
bt_tune_metrics <- show_best(bt_tune, metric = "roc_auc")
bt_tune_metrics

# training accuracy for baseline model
train_preds_log <- log_fit %>% 
  predict(df_train) %>% 
  bind_cols(df_train %>% select(win))

# training accuracy for elastic net model
train_preds_en <- en_fit %>% 
  predict(df_train) %>% 
  bind_cols(df_train %>% select(win))

# training accuracy for decision tree model
train_preds_dt <- dt_fit %>% 
  predict(df_train) %>% 
  bind_cols(df_train %>% select(win))

# training accuracy for random forest model
train_preds_rf <- rf_fit %>% 
  predict(df_train) %>% 
  bind_cols(df_train %>% select(win))

# training accuracy for boosted trees model
train_preds_bt <- bt_fit %>% 
  predict(df_train) %>% 
  bind_cols(df_train %>% select(win))

# baseline regression model get training accuracy
accuracy(train_preds_log, truth = win, estimate = .pred_class) # .664

# elastic net model get training accuracy
accuracy(train_preds_en, truth = win, estimate = .pred_class) # .661

# decision tree model get training accuracy
accuracy(train_preds_dt, truth = win, estimate = .pred_class) # .822

# random forest model get training accuracy
accuracy(train_preds_rf, truth = win, estimate = .pred_class) # 1

# boosted trees model get training accuracy
accuracy(train_preds_bt, truth = win, estimate = .pred_class) # 1

# baseline regression model get cross-validation accuracy
log_cv_acc <- log_rs_metrics %>% 
  filter(.metric == "accuracy") %>% 
  pull(mean)
log_cv_acc # 0.6599

# elastic net model get cross-validation accuracy
en_cv_acc <- show_best(en_tune, metric = "accuracy", n = 1) %>% 
  pull(mean)
en_cv_acc # 0.6662

# decision tree model get cross-validation accuracy
dt_cv_acc <- show_best(dt_tune, metric = "accuracy", n = 1) %>% 
  pull(mean)
dt_cv_acc # 0.7344

# random forest model get cross-validation accuracy
rf_cv_acc <- show_best(rf_tune, metric = "accuracy", n = 1) %>% 
  pull(mean)
rf_cv_acc # 0.847

# boosted trees model get cross-validation accuracy
bt_cv_acc <- show_best(bt_tune, metric = "accuracy", n = 1) %>% 
  pull(mean)
bt_cv_acc # 0.9018

# # get test ROC AUC for baseline model
# log_preds_full <- log_fit %>% 
#   predict(df_test, type = "prob") %>% 
#   bind_cols(predict(log_fit, df_test)) %>% 
#   bind_cols(df_test %>% select(win))
# 
# # get test ROC AUC for elastic net model
# en_preds_full <- en_fit %>% 
#   predict(df_test, type = "prob") %>% 
#   bind_cols(predict(en_fit, df_test)) %>% 
#   bind_cols(df_test %>% select(win))
# 
# # get test ROC AUC for decision tree model
# dt_preds_full <- dt_fit %>% 
#   predict(df_test, type = "prob") %>% 
#   bind_cols(predict(dt_fit, df_test)) %>% 
#   bind_cols(df_test %>% select(win))
# 
# # get ROC AUC for baseline model
# roc_auc(log_preds_full, truth = win, .pred_Loss) # 0.727
# 
# # get ROC AUC for elastic net model
# roc_auc(en_preds_full, truth = win, .pred_Loss) # 0.727
# 
# # get ROC AUC for decision tree model
# roc_auc(dt_preds_full, truth = win, .pred_Loss) # 0.828
# 
# # get ROC AUC for random forest model
# roc_auc(rf_preds_full, truth = win, .pred_Loss) # 0.953
# 
# # get ROC AUC for boosted trees model
# roc_auc(bt_preds_full, truth = win, .pred_Loss) # 0.989
# 
# # BIAS-VARIANCE ANALYSIS ------------------------------------------------------
# 
# # bias-variance analysis plot
# # LLM CITATION: Used CLAUDE to generate bv analysis plot
# bv_data <- tibble(
#   model = c("Logistic Regression", "Elastic Net", "Decision Tree",
#             "Random Forest", "Boosted Trees"),
#   train_accuracy = c(0.664, 0.661, 0.822, 1, 1),
#   test_accuracy = c(0.659, 0.652, 0.764, 0.906, 0.96)
# ) %>% 
#   pivot_longer(cols = c(train_accuracy, test_accuracy),
#                names_to = "split",
#                values_to = "accuracy") %>% 
#   mutate(
#     model = factor(model, levels = c("Logistic Regression", "Elastic Net",
#                                      "Decision Tree", "Random Forest",
#                                      "Boosted Trees")),
#     split = factor(split, labels = c("Test", "Train"))
#   )
# 
# # bias-variance analysis plot print
# ggplot(bv_data, aes(x = model, y = accuracy, fill = split)) +
#   geom_bar(stat = "identity", position = "dodge") +
#   labs(title = "Bias-Variance Analysis: Training vs Test Accuracy",
#        x = "Model",
#        y = "Accuracy",
#        fill = "Split") +
#   theme(axis.text.x = element_text(angle = 15, hjust = 1))

# BIAS-VARIANCE ANALYSIS ------------------------------------------------------

# bias-variance analysis plot
# LLM CITATION: Used CLAUDE to generate bv plot
bv_data <- tibble(
  model = c("Logistic Regression", "Elastic Net", "Decision Tree", "Random Forest",
            "Boosted Trees"),
  cv_accuracy = c(log_cv_acc, en_cv_acc, dt_cv_acc, rf_cv_acc, bt_cv_acc),
  train_accuracy = c(0.664, 0.661, 0.822, 1, 1)
) %>% 
  pivot_longer(cols = c(cv_accuracy, train_accuracy),
               names_to = "split",
               values_to = "accuracy") %>% 
  mutate(
    model = factor(model, levels = c("Logistic Regression", "Elastic Net",
                                     "Decision Tree", "Random Forest",
                                     "Boosted Trees")),
    split = factor(split, labels = c("CV", "Train"))
  )

# print bias-variance analysis plot
ggplot(bv_data, aes(x = model, y = accuracy, fill = split)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = scales::percent(accuracy, accuracy = 0.1)),
            position = position_dodge(width = 0.9),
            vjust = -0.5, size = 3) +
  labs(title = "Bias-Variance Analysis: Cross-Validation vs Training Accuracy",
       x = "Model",
       y = "Accuracy",
       fill = "Split") +
  theme(axis.text.x = element_text(angle = 15, hjust = 1))

# TO-DO: Use training accuracy in bv plot
# Bias -> Going on the true value, and training has true value