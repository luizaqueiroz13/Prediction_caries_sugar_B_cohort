##Early childhood caries (ECC) prediction
## Linear SVM with SMOTE applied within training folds only
## Nested cross-validation: 5 outer folds and 5 inner folds

# -------------------- Packages -------------------- #

library(tidyverse)
library(caret)
library(pROC)
library(purrr)
library(precrec)

# IMPORTANT:
# caret's sampling = "smote" option uses the DMwR package.
# Install a compatible version of DMwR before running this script.
# If DMwR is unavailable for your R version, use a compatible
# SMOTE implementation and update the sampling configuration accordingly.

if (!requireNamespace("DMwR", quietly = TRUE)) {
  stop(
    "Package DMwR is not installed. caret's sampling = 'smote' ",
    "requires it. Install a compatible version before proceeding."
  )
}

# -------------------- Load the dataset -------------------- #

# Database.rds must have been created with saveRDS() and contain a data frame.
dados <- readRDS("Database.rds")

if (!is.data.frame(dados)) {
  stop("The object read from Database.rds is not a data frame.")
}

if (!"Caries_Child" %in% names(dados)) {
  stop("The outcome variable Caries_Child was not found in the dataset.")
}

# Exclude observations with missing outcome values.
dados_ecc <- dados[!is.na(dados$Caries_Child), ]

# Confirmed outcome coding:
# 0 = No (absence of caries)
# 1 = Yes (presence of caries)
#
# The positive class (Yes) is placed first because caret's prSummary
# treats the first factor level as the event of interest.
y_original <- as.character(dados_ecc$Caries_Child)

if (!all(y_original %in% c("0", "1"))) {
  stop(
    "Caries_Child must be coded exclusively as 0 = No and 1 = Yes. ",
    "Check the observed values before proceeding."
  )
}

y_all <- factor(
  ifelse(y_original == "1", "Yes", "No"),
  levels = c("Yes", "No")
)

cat("\nOriginal outcome distribution:\n")
print(table(y_all))

# Define model predictors.
predictors <- c(
  "educationy_p", "occu", "maternalage_p",
  "blockupf2", "gengiva", "cormae", "choc_soda"
)

missing_predictors <- setdiff(predictors, names(dados_ecc))
if (length(missing_predictors) > 0) {
  stop(
    "The following predictors were not found: ",
    paste(missing_predictors, collapse = ", ")
  )
}

x_all <- dados_ecc %>% dplyr::select(all_of(predictors))

# -------------------- Inner cross-validation control -------------------- #

# SMOTE is applied by caret within each inner training fold.
# The corresponding inner validation folds remain untouched.
fitControl <- trainControl(
  method = "cv",
  number = 5,
  savePredictions = "final",
  classProbs = TRUE,
  summaryFunction = prSummary,
  sampling = "smote"
)

# -------------------- Initialize result objects -------------------- #

actual_cat <- NULL
pred_cat_m1 <- NULL
probs_cat_m1 <- NULL
examples_ID_m1 <- NULL

# -------------------- Outer cross-validation -------------------- #

set.seed(123)
folds <- createFolds(y_all, k = 5, list = TRUE)

for (f in seq_along(folds)) {

  cat("\nOuter fold:", f, "\n")

  # Split the data into outer training and validation sets.
  x_train <- x_all[-folds[[f]], , drop = FALSE]
  y_train_cate <- y_all[-folds[[f]]]

  x_test <- x_all[folds[[f]], , drop = FALSE]
  y_test_cate <- y_all[folds[[f]]]

  # Identify near-zero-variance predictors using the outer training set only.
  nzv_model <- nearZeroVar(x_train)

  if (length(nzv_model) > 0) {
    x_train <- x_train[, -nzv_model, drop = FALSE]
    x_test  <- x_test[, -nzv_model, drop = FALSE]
  }

  # Convert factor predictors with numeric labels to numeric values.
  # This preserves the approach used in the original script.
  # If predictors contain text-based categories, an appropriate
  # categorical encoding must be defined before running this script.
  factor_vars <- names(x_train)[vapply(x_train, is.factor, logical(1))]

  for (v in factor_vars) {
    train_values <- as.character(x_train[[v]])
    train_numeric <- suppressWarnings(as.numeric(train_values))

    if (any(!is.na(train_values) & is.na(train_numeric))) {
      stop(
        "Predictor '", v, "' contains non-numeric factor levels. ",
        "Define an appropriate categorical encoding before proceeding."
      )
    }

    x_train[[v]] <- train_numeric
    x_test[[v]] <- suppressWarnings(
      as.numeric(as.character(x_test[[v]]))
    )
  }

  # Median imputation: estimate imputation parameters on the outer
  # training set and apply them to both training and validation sets.
  set.seed(451)
  imputation_modelX <- preProcess(x_train, method = "medianImpute")

  x_train <- data.frame(
    predict(imputation_modelX, newdata = x_train)
  )
  x_test <- data.frame(
    predict(imputation_modelX, newdata = x_test)
  )

  # Data normalization: estimate centering and scaling parameters
  # on the outer training set and apply them to both datasets.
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

  # -------------------- Hyperparameter tuning -------------------- #

  grid_svm <- expand.grid(
    C = c(0.25, 0.50, 1.0)
  )

  # -------------------- Model training -------------------- #

  # SMOTE is performed within the inner training folds through
  # trainControl(sampling = "smote"). Do not apply SMOTE manually
  # before train(), as this would expose synthetic observations
  # to the inner validation folds.
  set.seed(123)

  model_m1 <- train(
    x = x_train,
    y = y_train_cate,
    method = "svmLinear",
    metric = "AUC",
    tuneGrid = grid_svm,
    trControl = fitControl
  )

  # -------------------- Outer validation -------------------- #

  # The outer validation set is not resampled and is not used for training.
  p_m1 <- predict(model_m1, x_test, type = "prob")

  probs_cat_m1 <- rbind(probs_cat_m1, p_m1)

  predicted_fold <- colnames(p_m1)[
    apply(p_m1, 1, which.max)
  ]

  pred_cat_m1 <- c(pred_cat_m1, predicted_fold)
  actual_cat <- c(actual_cat, as.character(y_test_cate))
  examples_ID_m1 <- c(examples_ID_m1, rownames(x_test))
}

# -------------------- Model evaluation -------------------- #

actual_cat <- factor(actual_cat, levels = c("Yes", "No"))
pred_cat_m1 <- factor(pred_cat_m1, levels = c("Yes", "No"))

# Check that the predicted probability columns match the outcome classes.
if (!all(c("Yes", "No") %in% colnames(probs_cat_m1))) {
  stop("The probability columns do not match the expected Yes and No classes.")
}

conf_matrix_m1 <- caret::confusionMatrix(
  data = pred_cat_m1,
  reference = actual_cat,
  positive = "Yes",
  mode = "everything"
)

pr_m1 <- precrec::evalmod(
  scores = probs_cat_m1[, "Yes"],
  labels = actual_cat,
  posclass = "Yes"
)

cat("\nConfusion matrix:\n")
print(conf_matrix_m1)

cat("\nROC and Precision-Recall curves:\n")
print(pr_m1)

# -------------------- Bootstrap 95% confidence intervals -------------------- #

set.seed(123)
N_BOOT <- 1000
positive_class <- "Yes"

# Stratified bootstrap of predictions obtained from outer cross-validation.
# This procedure estimates uncertainty conditional on the existing
# out-of-fold predictions; it does not refit the complete modeling pipeline
# in each bootstrap sample.

boot_metrics <- function(actual, probs, predicted_class,
                          positive_class, n_boot = 1000, seed = 123) {

  set.seed(seed)

  results <- purrr::map_dfr(seq_len(n_boot), function(b) {

    positive_indices <- which(actual == positive_class)
    negative_indices <- which(actual != positive_class)

    boot_positive <- sample(
      positive_indices, length(positive_indices), replace = TRUE
    )
    boot_negative <- sample(
      negative_indices, length(negative_indices), replace = TRUE
    )
    boot_indices <- c(boot_positive, boot_negative)

    actual_boot <- actual[boot_indices]
    probability_boot <- probs[boot_indices, positive_class]
    predicted_boot <- predicted_class[boot_indices]

    if (length(unique(actual_boot)) < 2) {
      return(NULL)
    }

    curves_boot <- tryCatch(
      precrec::evalmod(
        scores = probability_boot,
        labels = actual_boot,
        posclass = positive_class
      ),
      error = function(e) NULL
    )

    if (is.null(curves_boot)) {
      return(NULL)
    }

    auc_values <- precrec::auc(curves_boot)
    roc_auc_boot <- auc_values$aucs[auc_values$curvetypes == "ROC"]
    pr_auc_boot <- auc_values$aucs[auc_values$curvetypes == "PRC"]

    confusion_boot <- tryCatch(
      caret::confusionMatrix(
        data = predicted_boot,
        reference = actual_boot,
        positive = positive_class,
        mode = "everything"
      ),
      error = function(e) NULL
    )

    if (is.null(confusion_boot)) {
      return(NULL)
    }

    data.frame(
      bootstrap = b,
      roc_auc = roc_auc_boot,
      pr_auc = pr_auc_boot,
      sensitivity = confusion_boot$byClass["Sensitivity"],
      specificity = confusion_boot$byClass["Specificity"],
      ppv = confusion_boot$byClass["Pos Pred Value"],
      npv = confusion_boot$byClass["Neg Pred Value"],
      f1 = confusion_boot$byClass["F1"]
    )
  })

  results <- results[complete.cases(results), ]

  cat(
    "Valid bootstrap samples:",
    nrow(results), "out of", n_boot, "\n"
  )

  results
}

# -------------------- Summarize estimates and 95% CIs -------------------- #

summarize_bootstrap <- function(bootstrap_data, actual, probs,
                                predicted_class, positive_class,
                                model_name) {

  full_curves <- precrec::evalmod(
    scores = probs[, positive_class],
    labels = actual,
    posclass = positive_class
  )

  full_auc <- precrec::auc(full_curves)

  full_confusion <- caret::confusionMatrix(
    data = predicted_class,
    reference = actual,
    positive = positive_class,
    mode = "everything"
  )

  point_estimates <- data.frame(
    metric = c(
      "ROC-AUC", "PR-AUC", "Sensitivity",
      "Specificity", "PPV", "NPV", "F1"
    ),
    estimate = round(c(
      full_auc$aucs[full_auc$curvetypes == "ROC"],
      full_auc$aucs[full_auc$curvetypes == "PRC"],
      full_confusion$byClass["Sensitivity"],
      full_confusion$byClass["Specificity"],
      full_confusion$byClass["Pos Pred Value"],
      full_confusion$byClass["Neg Pred Value"],
      full_confusion$byClass["F1"]
    ), 3)
  )

  bootstrap_summary <- bootstrap_data %>%
    summarise(
      across(
        c(roc_auc, pr_auc, sensitivity, specificity, ppv, npv, f1),
        list(
          ci_lower = ~ round(quantile(.x, 0.025, na.rm = TRUE), 3),
          ci_upper = ~ round(quantile(.x, 0.975, na.rm = TRUE), 3)
        )
      )
    )

  metric_names <- c(
    "roc_auc", "pr_auc", "sensitivity", "specificity",
    "ppv", "npv", "f1"
  )

  ci_table <- data.frame(
    metric = point_estimates$metric,
    estimate = point_estimates$estimate,
    ci_lower = round(
      as.numeric(bootstrap_summary[paste0(metric_names, "_ci_lower")]),
      3
    ),
    ci_upper = round(
      as.numeric(bootstrap_summary[paste0(metric_names, "_ci_upper")]),
      3
    )
  ) %>%
    mutate(
      result = paste0(
        estimate, " [", ci_lower, "\u2013", ci_upper, "]"
      ),
      model = model_name
    ) %>%
    select(model, metric, estimate, ci_lower, ci_upper, result)

  ci_table
}

# -------------------- Run bootstrap analysis -------------------- #

cat("\n========== Bootstrap 95% CIs ==========\n")
cat("\n--- Linear SVM ---\n")

bootstrap_svmlinear <- boot_metrics(
  actual_cat,
  probs_cat_m1,
  pred_cat_m1,
  positive_class,
  N_BOOT
)

ci_svmlinear <- summarize_bootstrap(
  bootstrap_svmlinear,
  actual_cat,
  probs_cat_m1,
  pred_cat_m1,
  positive_class,
  "Linear SVM"
)

cat("\nResults with 95% confidence intervals:\n")
print(ci_svmlinear)

# -------------------- Export results -------------------- #

write.csv(
  ci_svmlinear,
  "Results_SVM_Linear_SMOTE.csv",
  row.names = FALSE
)

saveRDS(
  list(
    confusion_matrix = conf_matrix_m1,
    probabilities = probs_cat_m1,
    predicted_class = pred_cat_m1,
    observed_class = actual_cat,
    bootstrap = bootstrap_svmlinear,
    metrics_ci95 = ci_svmlinear
  ),
  "Results_SVM_Linear_SMOTE.rds"
)


# -------------------- Brier score and calibration analysis -------------------- #

# The observed outcome is coded as:
# No  = 0 (absence of caries)
# Yes = 1 (presence of caries)
observed_binary <- as.integer(actual_cat == "Yes")

# Calculate the Brier score for the Linear SVM model.
# The Brier score is the mean squared difference between predicted
# probabilities and the observed binary outcome.
brier_svm <- mean(
  (probs_cat_m1[, "Yes"] - observed_binary)^2,
  na.rm = TRUE
)

# Calculate the ROC-AUC for the Linear SVM model.
roc_svmlinear <- pROC::roc(
  response = actual_cat,
  predictor = as.numeric(probs_cat_m1[, "Yes"]),
  levels = c("No", "Yes"),
  direction = "<",
  quiet = TRUE
)

# Create a summary table with discrimination and calibration metrics.
brier_auc_results <- data.frame(
  Model = "Linear SVM",
  AUC = as.numeric(pROC::auc(roc_svmlinear)),
  Brier_score = brier_svm
)

cat("\nAUC and Brier score:\n")
print(brier_auc_results)

# -------------------- Bootstrap 95% CI for the Brier score -------------------- #

set.seed(123)
B <- 2000

# Resample participants with replacement and calculate the Brier score
# in each bootstrap sample. The 2.5th and 97.5th percentiles are used
# as the lower and upper limits of the percentile 95% confidence interval.
calculate_brier_ci <- function(probabilities, observed, B = 2000) {

  predicted_probability <- as.numeric(probabilities[, "Yes"])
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

brier_ci_svm <- calculate_brier_ci(
  probabilities = probs_cat_m1,
  observed = observed_binary,
  B = B
)

brier_ci_results <- as.data.frame(
  t(brier_ci_svm)
)

cat("\nLinear SVM Brier score with 95% CI:\n")
print(round(brier_ci_results, 4))

# -------------------- Calibration plot -------------------- #

# Combine observed outcomes and predicted probabilities.
calibration_data <- data.frame(
  observed = observed_binary,
  Linear_SVM = as.numeric(probs_cat_m1[, "Yes"])
)

# Reshape the data to long format.
calibration_long <- calibration_data %>%
  tidyr::pivot_longer(
    cols = Linear_SVM,
    names_to = "Model",
    values_to = "Predicted_probability"
  ) %>%
  dplyr::filter(
    !is.na(observed),
    !is.na(Predicted_probability)
  )

# Divide predicted probabilities into 10 groups and calculate
# the mean predicted probability and observed outcome frequency
# within each group.
calibration_summary <- calibration_long %>%
  dplyr::group_by(Model) %>%
  dplyr::mutate(group = dplyr::ntile(Predicted_probability, 10)) %>%
  dplyr::group_by(Model, group) %>%
  dplyr::summarise(
    Mean_predicted_probability = mean(Predicted_probability),
    Observed_outcome_frequency = mean(observed),
    n = dplyr::n(),
    .groups = "drop"
  )

# Plot the calibration curve.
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

# Display the calibration plot.
print(calibration_plot)

# Save the calibration plot as a 300-dpi PNG file.
ggsave(
  filename = "calibration_plot_SVM_Linear.png",
  plot = calibration_plot,
  width = 7,
  height = 6,
  units = "in",
  dpi = 300,
  bg = "white"
)

# -------------------- Export Brier score and calibration results -------------------- #

write.csv(
  brier_auc_results,
  "Brier_AUC_Results_SVM_Linear.csv",
  row.names = FALSE
)

write.csv(
  brier_ci_results,
  "Brier_Score_CI95_SVM_Linear.csv",
  row.names = FALSE
)

write.csv(
  calibration_summary,
  "Calibration_Data_SVM_Linear.csv",
  row.names = FALSE
)

saveRDS(
  list(
    brier_auc = brier_auc_results,
    brier_ci95 = brier_ci_results,
    calibration_data = calibration_summary,
    calibration_plot = calibration_plot
  ),
  "Brier_Calibration_Results_SVM_Linear.rds"
)
