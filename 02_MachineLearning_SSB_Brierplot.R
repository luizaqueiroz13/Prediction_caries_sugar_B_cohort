## Sugar-sweetened beverage (SSB) prediction
## Random Forest, Radial SVM, and XGBoost
## Five-fold outer cross-validation with five-fold model tuning
## No ROSE or SMOTE resampling is applied.

# -------------------- Packages -------------------- #

library(haven)
library(skimr)
library(dplyr)
library(foreign)
library(caret)
library(doParallel)
library(Boruta)
library(pROC)
library(Metrics)
library(rpart)
library(rpart.plot)
library(shapviz)
library(fastshap)
library(xgboost)
library(randomForest)
library(lightgbm)
library(tidyr)
library(ggplot2)
library(gt)
library(flextable)
library(officer)

# -------------------- Check the preprocessed dataset -------------------- #

# Run the SSB preprocessing script first.
# The preprocessing script must create the object named dados_dummy
# in the current R environment.

if (!exists("dados_dummy")) {
  stop(
    "The object 'dados_dummy' was not found. Run the SSB data ",
    "preprocessing script before running this machine learning script."
  )
}

if (!is.data.frame(dados_dummy)) {
  stop("The object 'dados_dummy' must be a data frame.")
}

# -------------------- Define the outcome and predictors -------------------- #

outcome_variable <- "SSBcriasemana"

if (!outcome_variable %in% names(dados_dummy)) {
  stop("The outcome variable SSBcriasemana was not found in dados_dummy.")
}

# Exclude observations with missing outcome values.
dados_ssb <- dados_dummy %>%
  filter(!is.na(.data[[outcome_variable]]))

# Outcome coding:
# c0 = 0 (no weekly SSB consumption)
# c1 = 1 (any weekly SSB consumption)
outcome_original <- as.character(dados_ssb[[outcome_variable]])

if (!all(outcome_original %in% c("0", "1"))) {
  stop(
    "SSBcriasemana must be coded exclusively as 0 and 1. ",
    "Check the observed values before proceeding."
  )
}

# The positive class (c1) is placed first for caret's two-class metrics.
y_all <- factor(
  ifelse(outcome_original == "1", "c1", "c0"),
  levels = c("c1", "c0")
)

cat("\nOriginal outcome distribution:\n")
print(table(y_all))

# Keep the predictor set used in the original SSB machine learning script.
predictors <- c(
  "Classe", "rendafp", "pss_categoria", "refri", "cervejag",
  "maepufa_new", "perioeke_dic", "gengiva", "IPV15"
)

missing_predictors <- setdiff(predictors, names(dados_ssb))

if (length(missing_predictors) > 0) {
  stop(
    "The following predictors were not found in dados_dummy: ",
    paste(missing_predictors, collapse = ", ")
  )
}

# Select predictors and assign descriptive English names.
x_all <- dados_ssb %>%
  dplyr::select(all_of(predictors)) %>%
  rename(
    economy_class = Classe,
    income = rendafp,
    perceived_stress = pss_categoria,
    soda_mother = refri,
    beer_mother = cervejag,
    pufa_mother = maepufa_new,
    perio_mother_dic = perioeke_dic,
    self_perception_gingiva = gengiva,
    visible_plaque_child = IPV15
  )

# Recode visible plaque in children:
# 1 = Yes; 2 = No; preserve other values and missing values.
x_all <- x_all %>%
  mutate(
    visible_plaque_child = case_when(
      as.character(visible_plaque_child) == "1" ~ "1",
      as.character(visible_plaque_child) == "2" ~ "0",
      TRUE ~ as.character(visible_plaque_child)
    )
  )

# Define variable types as in the original SSB analysis.
x_all <- x_all %>%
  mutate(
    income = suppressWarnings(as.numeric(as.character(income))),
    economy_class = factor(economy_class, ordered = TRUE),
    perceived_stress = factor(perceived_stress, ordered = TRUE),
    soda_mother = factor(soda_mother),
    beer_mother = factor(beer_mother),
    pufa_mother = factor(pufa_mother),
    perio_mother_dic = factor(perio_mother_dic),
    self_perception_gingiva = factor(self_perception_gingiva),
    visible_plaque_child = factor(visible_plaque_child)
  )

stopifnot(nrow(x_all) == length(y_all))

cat("\nNumber of observations:", nrow(x_all), "\n")
cat("Number of predictors:", ncol(x_all), "\n")
cat("\nOutcome distribution:\n")
print(table(y_all))

# -------------------- Cross-validation control -------------------- #

# Five-fold cross-validation is used for hyperparameter tuning.
# No resampling method (ROSE or SMOTE) is specified or applied.
fitControl_cate <- trainControl(
  method = "cv",
  number = 5,
  savePredictions = "final",
  classProbs = TRUE,
  summaryFunction = twoClassSummary
)

# -------------------- Initialize result objects -------------------- #

set.seed(123)

actual_cat <- NULL

pred_cat_m1 <- probs_cat_m1 <- examples_ID_m1 <- NULL  # Random Forest
pred_cat_m2 <- probs_cat_m2 <- examples_ID_m2 <- NULL  # Radial SVM
pred_cat_m3 <- probs_cat_m3 <- examples_ID_m3 <- NULL  # XGBoost

# -------------------- Outer cross-validation -------------------- #

set.seed(123)
folds <- createMultiFolds(y_all, k = 5, times = 1)

for (f in seq_along(folds)) {

  cat("\nOuter fold:", f, "\n")

  # Split the data into outer training and validation sets.
  x_train_raw <- x_all[folds[[f]], , drop = FALSE]
  y_train_cate <- y_all[folds[[f]]]

  x_test_raw <- x_all[-folds[[f]], , drop = FALSE]
  y_test_cate <- y_all[-folds[[f]]]

  # One-hot encode categorical predictors using the training data.
  dummies_model <- dummyVars(~ ., data = x_train_raw)

  x_train <- data.frame(
    predict(dummies_model, newdata = x_train_raw)
  )

  x_test <- data.frame(
    predict(dummies_model, newdata = x_test_raw)
  )

  # Impute missing values using the training data.
  imputation_model <- preProcess(
    x_train,
    method = "knnImpute"
  )

  x_train <- data.frame(
    predict(imputation_model, newdata = x_train)
  )

  x_test <- data.frame(
    predict(imputation_model, newdata = x_test)
  )

  # Normalize predictors using parameters estimated in the training data.
  meanscale_modelX <- preProcess(
    x_train,
    method = c("center", "scale")
  )

  x_train <- data.frame(
    predict(meanscale_modelX, newdata = x_train)
  )

  x_test <- data.frame(
    predict(meanscale_modelX, newdata = x_test)
  )

  # -------------------- Class weights -------------------- #

  # Retain the class-weighting approach from the original SSB script.
  # These weights are not a resampling procedure.
  weights <- ifelse(y_train_cate == "c1", 2, 1)

  # -------------------- Hyperparameter tuning -------------------- #

  # Random Forest (ranger)
  grid_ranger <- expand.grid(
    mtry = c(5, 10, 20),
    splitrule = "gini",
    min.node.size = c(1, 5)
  )

  # Radial Support Vector Machine
  grid_svm <- expand.grid(
    C = c(0.1, 1, 5, 10),
    sigma = c(0.001, 0.01, 0.05)
  )

  # XGBoost
  grid_xgb <- expand.grid(
    nrounds = c(150, 300),
    max_depth = c(3, 5),
    eta = c(0.05, 0.1),
    gamma = 0,
    colsample_bytree = 0.8,
    min_child_weight = c(1, 3),
    subsample = 0.8
  )

  # -------------------- Model training -------------------- #

  set.seed(123)

  # Model 1: Random Forest
  m1_rf <- train(
    x = x_train,
    y = y_train_cate,
    method = "ranger",
    trControl = fitControl_cate,
    tuneGrid = grid_ranger,
    metric = "ROC",
    weights = weights
  )

  # Model 2: Radial SVM
  m2_svm <- train(
    x = x_train,
    y = y_train_cate,
    method = "svmRadial",
    trControl = fitControl_cate,
    tuneGrid = grid_svm,
    metric = "ROC",
    weights = weights
  )

  # Model 3: XGBoost
  m3_xgb <- train(
    x = x_train,
    y = y_train_cate,
    method = "xgbTree",
    trControl = fitControl_cate,
    tuneGrid = grid_xgb,
    metric = "ROC",
    weights = weights
  )

  # -------------------- Outer validation -------------------- #

  # The outer validation set is not used for model training.
  ids_fold <- rownames(x_test_raw)

  # Random Forest predictions
  p1 <- predict(m1_rf, x_test, type = "prob")
  probs_cat_m1 <- rbind(probs_cat_m1, p1)
  pred_cat_m1 <- c(
    pred_cat_m1,
    colnames(p1)[apply(p1, 1, which.max)]
  )
  examples_ID_m1 <- c(examples_ID_m1, ids_fold)

  # Radial SVM predictions
  p2 <- predict(m2_svm, x_test, type = "prob")
  probs_cat_m2 <- rbind(probs_cat_m2, p2)
  pred_cat_m2 <- c(
    pred_cat_m2,
    colnames(p2)[apply(p2, 1, which.max)]
  )
  examples_ID_m2 <- c(examples_ID_m2, ids_fold)

  # XGBoost predictions
  p3 <- predict(m3_xgb, x_test, type = "prob")
  probs_cat_m3 <- rbind(probs_cat_m3, p3)
  pred_cat_m3 <- c(
    pred_cat_m3,
    colnames(p3)[apply(p3, 1, which.max)]
  )
  examples_ID_m3 <- c(examples_ID_m3, ids_fold)

  # Store the observed outcomes once; they are shared by all models.
  actual_cat <- c(actual_cat, as.character(y_test_cate))
}

# -------------------- Model evaluation -------------------- #

actual_cat <- factor(actual_cat, levels = c("c1", "c0"))

pred_cat_m1 <- factor(pred_cat_m1, levels = c("c1", "c0"))
pred_cat_m2 <- factor(pred_cat_m2, levels = c("c1", "c0"))
pred_cat_m3 <- factor(pred_cat_m3, levels = c("c1", "c0"))

conf_matrix_m1 <- confusionMatrix(
  data = pred_cat_m1,
  reference = actual_cat,
  positive = "c1",
  mode = "everything"
)

conf_matrix_m2 <- confusionMatrix(
  data = pred_cat_m2,
  reference = actual_cat,
  positive = "c1",
  mode = "everything"
)

conf_matrix_m3 <- confusionMatrix(
  data = pred_cat_m3,
  reference = actual_cat,
  positive = "c1",
  mode = "everything"
)

cat("\nRandom Forest confusion matrix:\n")
print(conf_matrix_m1)

cat("\nRadial SVM confusion matrix:\n")
print(conf_matrix_m2)

cat("\nXGBoost confusion matrix:\n")
print(conf_matrix_m3)

# -------------------- ROC curves and AUC -------------------- #

roc_m1 <- pROC::roc(
  actual_cat, probs_cat_m1[, "c1"],
  levels = c("c0", "c1"), direction = "<", quiet = TRUE
)

roc_m2 <- pROC::roc(
  actual_cat, probs_cat_m2[, "c1"],
  levels = c("c0", "c1"), direction = "<", quiet = TRUE
)

roc_m3 <- pROC::roc(
  actual_cat, probs_cat_m3[, "c1"],
  levels = c("c0", "c1"), direction = "<", quiet = TRUE
)

auc_m1 <- as.numeric(pROC::auc(roc_m1))
auc_m2 <- as.numeric(pROC::auc(roc_m2))
auc_m3 <- as.numeric(pROC::auc(roc_m3))

# -------------------- Calculate performance metrics and 95% CIs -------------------- #

calculate_metrics_ci <- function(confusion_object) {

  cm <- confusion_object$table

  TN <- cm["c0", "c0"]
  FN <- cm["c0", "c1"]
  FP <- cm["c1", "c0"]
  TP <- cm["c1", "c1"]

  c(
    Accuracy = confusion_object$overall["Accuracy"],
    Accuracy_CI_lower = confusion_object$overall["AccuracyLower"],
    Accuracy_CI_upper = confusion_object$overall["AccuracyUpper"],
    Sensitivity = TP / (TP + FN),
    Sensitivity_CI_lower = binom.test(TP, TP + FN)$conf.int[1],
    Sensitivity_CI_upper = binom.test(TP, TP + FN)$conf.int[2],
    Specificity = TN / (TN + FP),
    Specificity_CI_lower = binom.test(TN, TN + FP)$conf.int[1],
    Specificity_CI_upper = binom.test(TN, TN + FP)$conf.int[2]
  )
}

results_ci <- rbind(
  Random_Forest = calculate_metrics_ci(conf_matrix_m1),
  Radial_SVM = calculate_metrics_ci(conf_matrix_m2),
  XGBoost = calculate_metrics_ci(conf_matrix_m3)
)

print(round(results_ci, 4))

# -------------------- AUC confidence intervals -------------------- #

ci_auc_m1 <- pROC::ci.auc(roc_m1)
ci_auc_m2 <- pROC::ci.auc(roc_m2)
ci_auc_m3 <- pROC::ci.auc(roc_m3)

auc_table <- data.frame(
  Model = c("Random Forest", "Radial SVM", "XGBoost"),
  AUC = c(auc_m1, auc_m2, auc_m3),
  CI95_lower = c(ci_auc_m1[1], ci_auc_m2[1], ci_auc_m3[1]),
  CI95_upper = c(ci_auc_m1[3], ci_auc_m2[3], ci_auc_m3[3])
) %>%
  mutate(
    `AUC (95% CI)` = sprintf(
      "%.3f (%.3f–%.3f)", AUC, CI95_lower, CI95_upper
    )
  )

print(auc_table[, c("Model", "AUC (95% CI)")], row.names = FALSE)

# -------------------- Consolidated performance table -------------------- #

performance_table <- data.frame(
  Model = c("Random Forest", "Radial SVM", "XGBoost"),
  Accuracy = results_ci[, "Accuracy"],
  Accuracy_lower = results_ci[, "Accuracy_CI_lower"],
  Accuracy_upper = results_ci[, "Accuracy_CI_upper"],
  Sensitivity = results_ci[, "Sensitivity"],
  Sensitivity_lower = results_ci[, "Sensitivity_CI_lower"],
  Sensitivity_upper = results_ci[, "Sensitivity_CI_upper"],
  Specificity = results_ci[, "Specificity"],
  Specificity_lower = results_ci[, "Specificity_CI_lower"],
  Specificity_upper = results_ci[, "Specificity_CI_upper"],
  AUC = c(auc_m1, auc_m2, auc_m3),
  AUC_lower = c(ci_auc_m1[1], ci_auc_m2[1], ci_auc_m3[1]),
  AUC_upper = c(ci_auc_m1[3], ci_auc_m2[3], ci_auc_m3[3])
)

# -------------------- Brier score and bootstrap 95% CIs -------------------- #

# Observed outcome: c0 = 0; c1 = 1.
observed_binary <- as.integer(actual_cat == "c1")

calculate_brier_ci <- function(probabilities, observed, B = 2000) {

  predicted_probability <- as.numeric(probabilities[, "c1"])
  n <- length(observed)

  bootstrap_scores <- replicate(B, {
    indices <- sample(seq_len(n), n, replace = TRUE)
    mean(
      (predicted_probability[indices] - observed[indices])^2,
      na.rm = TRUE
    )
  })

  c(
    Brier = mean(
      (predicted_probability - observed)^2,
      na.rm = TRUE
    ),
    CI95_lower = unname(quantile(bootstrap_scores, 0.025, na.rm = TRUE)),
    CI95_upper = unname(quantile(bootstrap_scores, 0.975, na.rm = TRUE))
  )
}

set.seed(123)
B <- 2000

brier_m1 <- calculate_brier_ci(probs_cat_m1, observed_binary, B)
brier_m2 <- calculate_brier_ci(probs_cat_m2, observed_binary, B)
brier_m3 <- calculate_brier_ci(probs_cat_m3, observed_binary, B)

brier_results <- rbind(
  Random_Forest = brier_m1,
  Radial_SVM = brier_m2,
  XGBoost = brier_m3
)

print(round(brier_results, 4))

# -------------------- Publication-ready performance table -------------------- #

performance_table$Brier <- brier_results[, "Brier"]
performance_table$Brier_lower <- brier_results[, "CI95_lower"]
performance_table$Brier_upper <- brier_results[, "CI95_upper"]

publication_table <- performance_table %>%
  mutate(
    `Accuracy (95% CI)` = sprintf(
      "%.3f (%.3f–%.3f)",
      Accuracy, Accuracy_lower, Accuracy_upper
    ),
    `Sensitivity (95% CI)` = sprintf(
      "%.3f (%.3f–%.3f)",
      Sensitivity, Sensitivity_lower, Sensitivity_upper
    ),
    `Specificity (95% CI)` = sprintf(
      "%.3f (%.3f–%.3f)",
      Specificity, Specificity_lower, Specificity_upper
    ),
    `AUC (95% CI)` = sprintf(
      "%.3f (%.3f–%.3f)", AUC, AUC_lower, AUC_upper
    ),
    `Brier score (95% CI)` = sprintf(
      "%.3f (%.3f–%.3f)", Brier, Brier_lower, Brier_upper
    )
  ) %>%
  select(
    Model,
    `Accuracy (95% CI)`,
    `Sensitivity (95% CI)`,
    `Specificity (95% CI)`,
    `AUC (95% CI)`,
    `Brier score (95% CI)`
  )

print(publication_table, row.names = FALSE)

publication_table %>%
  gt() %>%
  tab_header(
    title = "Performance and calibration of machine learning models"
  )

# -------------------- Export performance table to Word -------------------- #

ft <- flextable(publication_table)
ft <- autofit(ft)

doc <- read_docx()
doc <- body_add_par(
  doc,
  "Performance and calibration of machine learning models",
  style = "heading 1"
)
doc <- body_add_flextable(doc, ft)

print(doc, target = "SSB_model_performance_table.docx")

# -------------------- ROC curve plot -------------------- #

# Truncate AUC labels to two decimal places without rounding.
truncate_two_decimals <- function(x) {
  floor(x * 100) / 100
}

label_m1 <- formatC(truncate_two_decimals(auc_m1), format = "f", digits = 2)
label_m2 <- formatC(truncate_two_decimals(auc_m2), format = "f", digits = 2)
label_m3 <- formatC(truncate_two_decimals(auc_m3), format = "f", digits = 2)

png(
  "SSB_ROC_curve.png",
  width = 1200,
  height = 900,
  res = 150
)

plot(
  roc_m1,
  col = "#1c61b6",
  lwd = 2,
  main = "ROC curves",
  legacy.axes = TRUE,
  cex.axis = 0.8
)

lines(roc_m2, col = "#e41a1c", lwd = 3)
lines(roc_m3, col = "#4daf4a", lwd = 3)

legend(
  "bottomright",
  bty = "n",
  legend = c(
    paste0("Random Forest (AUC = ", label_m1, ")"),
    paste0("Radial SVM (AUC = ", label_m2, ")"),
    paste0("XGBoost (AUC = ", label_m3, ")")
  ),
  col = c("#1c61b6", "#e41a1c", "#4daf4a"),
  lwd = 2
)

dev.off()

# -------------------- Calibration plot -------------------- #

# Combine observed outcomes and predicted probabilities from all models.
calibration_data <- data.frame(
  observed = observed_binary,
  Random_Forest = as.numeric(probs_cat_m1[, "c1"]),
  Radial_SVM = as.numeric(probs_cat_m2[, "c1"]),
  XGBoost = as.numeric(probs_cat_m3[, "c1"])
)

# Reshape the data to long format.
calibration_long <- calibration_data %>%
  pivot_longer(
    cols = c(Random_Forest, Radial_SVM, XGBoost),
    names_to = "Model",
    values_to = "Predicted_probability"
  ) %>%
  filter(
    !is.na(observed),
    !is.na(Predicted_probability)
  )

# Divide predicted probabilities into 10 groups for each model.
calibration_summary <- calibration_long %>%
  group_by(Model) %>%
  mutate(group = ntile(Predicted_probability, 10)) %>%
  group_by(Model, group) %>%
  summarise(
    Mean_predicted_probability = mean(Predicted_probability),
    Observed_outcome_frequency = mean(observed),
    n = n(),
    .groups = "drop"
  )

# Plot calibration curves for the three models.
calibration_plot <- ggplot(
  calibration_summary,
  aes(
    x = Mean_predicted_probability,
    y = Observed_outcome_frequency,
    color = Model,
    group = Model
  )
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "gray50"
  ) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.5) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(
    x = "Mean predicted probability",
    y = "Observed outcome frequency",
    color = "Model"
  ) +
  theme_classic()

print(calibration_plot)

ggsave(
  filename = "SSB_calibration_plot.png",
  plot = calibration_plot,
  width = 7,
  height = 6,
  units = "in",
  dpi = 300,
  bg = "white"
)

# -------------------- SHAP analysis for XGBoost -------------------- #

# Fit a separate XGBoost model for SHAP interpretation.
# This explanatory model is fitted to the full available dataset;
# its SHAP values should not be interpreted as outer-fold test estimates.

set.seed(123)

x_all_shap_raw <- x_all

# One-hot encoding for the SHAP model.
dummies_model_shap <- dummyVars(
  ~ .,
  data = x_all_shap_raw
)

x_all_shap <- data.frame(
  predict(dummies_model_shap, newdata = x_all_shap_raw)
)

# Impute missing values.
imputation_model_shap <- preProcess(
  x_all_shap,
  method = "knnImpute"
)

x_all_shap <- data.frame(
  predict(imputation_model_shap, newdata = x_all_shap)
)

# Normalize predictors.
meanscale_model_shap <- preProcess(
  x_all_shap,
  method = c("center", "scale")
)

x_all_shap <- data.frame(
  predict(meanscale_model_shap, newdata = x_all_shap)
)

# Tune and train the XGBoost model using five-fold cross-validation.
ctrl_shap <- trainControl(
  method = "cv",
  number = 5,
  summaryFunction = twoClassSummary,
  classProbs = TRUE,
  savePredictions = "final"
)

set.seed(123)

weights_shap <- ifelse(y_all == "c1", 2, 1)

model_shap_xgb <- caret::train(
  x = x_all_shap,
  y = y_all,
  method = "xgbTree",
  trControl = ctrl_shap,
  metric = "ROC",
  weights = weights_shap
)

# Define the prediction wrapper for the positive class.
predict_ssb_probability <- function(object, newdata) {
  caret::predict.train(
    object,
    newdata = newdata,
    type = "prob"
  )[, "c1"]
}

# Calculate SHAP values for participants in the positive outcome class.
set.seed(123)

shap_values_ssb <- fastshap::explain(
  model_shap_xgb,
  X = x_all_shap,
  pred_wrapper = predict_ssb_probability,
  nsim = 100,
  shap_only = FALSE,
  newdata = x_all_shap[which(y_all == "c1"), , drop = FALSE]
)

# Create the SHAP visualization object.
shapviz_obj <- shapviz(shap_values_ssb)

# SHAP feature importance plot.
shap_importance_plot <- sv_importance(
  shapviz_obj,
  bar_width = 0.3,
  kind = "bar",
  max_display = 15
)

ggsave(
  "SSB_SHAP_feature_importance.png",
  plot = shap_importance_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# SHAP beeswarm plot.
shap_beeswarm_plot <- sv_importance(
  shapviz_obj,
  kind = "beeswarm",
  max_display = 15
)

ggsave(
  "SSB_SHAP_beeswarm.png",
  plot = shap_beeswarm_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# -------------------- Export model predictions and evaluation results -------------------- #

write.csv(
  publication_table,
  "SSB_model_performance_metrics.csv",
  row.names = FALSE
)

write.csv(
  calibration_summary,
  "SSB_calibration_data.csv",
  row.names = FALSE
)

write.csv(
  brier_results,
  "SSB_Brier_score_results.csv"
)

saveRDS(
  list(
    observed_class = actual_cat,
    predictions = list(
      random_forest = pred_cat_m1,
      radial_svm = pred_cat_m2,
      xgboost = pred_cat_m3
    ),
    probabilities = list(
      random_forest = probs_cat_m1,
      radial_svm = probs_cat_m2,
      xgboost = probs_cat_m3
    ),
    confusion_matrices = list(
      random_forest = conf_matrix_m1,
      radial_svm = conf_matrix_m2,
      xgboost = conf_matrix_m3
    ),
    roc_auc = list(
      random_forest = roc_m1,
      radial_svm = roc_m2,
      xgboost = roc_m3
    ),
    performance_metrics = publication_table,
    brier_scores = brier_results,
    calibration_data = calibration_summary,
    calibration_plot = calibration_plot,
    shap_model = model_shap_xgb,
    shap_values = shap_values_ssb
  ),
  "SSB_machine_learning_results.rds"
)

# -------------------- End of analysis -------------------- #
