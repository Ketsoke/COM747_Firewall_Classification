# R/07_multinomial_logistic.R

# This also runs the feature checks and creates train_A, train_B,
# logs, partition, and actions from the saved project data.
source("R/05_feature_engineering.R")

training_labels <- factor(logs$Action[partition == "train"], levels = actions)
validation_logs <- logs[partition == "validation", , drop = FALSE]
validation_labels <- factor(validation_logs$Action, levels = actions)

# Use the same fixed values for both experiments.
# decay penalises large coefficients; validation macro-F1 chooses the value.
decay_grid <- c(0.001, 0.1, 1)

prepare_inputs <- function(training, validation) {
  numeric_names <- names(training)[vapply(training, is.numeric, logical(1))]
  centres <- vapply(training[numeric_names], mean, numeric(1))
  scales <- vapply(training[numeric_names], sd, numeric(1))
  scales[scales == 0] <- 1
  
  for (column in numeric_names) {
    training[[column]] <- (training[[column]] - centres[column]) / scales[column]
    validation[[column]] <- (validation[[column]] - centres[column]) / scales[column]
  }
  
  list(training = training, validation = validation,
       centres = centres, scales = scales)
}

score_predictions <- function(actual, predicted) {
  cm <- table(
    actual = factor(actual, levels = actions),
    predicted = factor(predicted, levels = actions)
  )
  correct <- diag(cm)
  support <- rowSums(cm)
  predicted_count <- colSums(cm)
  stopifnot(all(support > 0), sum(cm) == length(actual))
  
  # A class with no predictions receives zero precision and zero F1.
  precision <- correct / pmax(predicted_count, 1)
  recall <- correct / support
  f1 <- 2 * correct / (support + predicted_count)
  
  list(
    cm = cm,
    per_class = data.frame(
      action = actions, support = as.integer(support),
      precision = as.numeric(precision), recall = as.numeric(recall),
      f1 = as.numeric(f1)
    ),
    accuracy = sum(correct) / sum(cm),
    balanced_accuracy = mean(recall),
    macro_f1 = mean(f1),
    weighted_f1 = weighted.mean(f1, support)
  )
}

dir.create("models", showWarnings = FALSE)
dir.create("results/confusion_matrices", recursive = TRUE, showWarnings = FALSE)

run_logistic <- function(experiment, training_features) {
  validation_features <- make_features(validation_logs, experiment)
  inputs <- prepare_inputs(training_features, validation_features)
  fit_data <- inputs$training
  fit_data$action <- training_labels
  
  best_score <- -Inf
  best <- NULL
  tuning <- list()
  
  for (i in seq_along(decay_grid)) {
    decay <- decay_grid[i]
    cat("Fitting experiment", experiment, "with decay", decay, "\n")
    set.seed(42)
    
    fit <- nnet::multinom(
      action ~ ., data = fit_data, decay = decay,
      maxit = 1000, MaxNWts = 10000, trace = FALSE
    )
    
    predicted <- predict(fit, newdata = inputs$validation, type = "class")
    scores <- score_predictions(validation_labels, predicted)
    
    tuning[[i]] <- data.frame(
      experiment = experiment, decay = decay,
      converged = fit$convergence == 0, macro_f1 = scores$macro_f1
    )
    
    # Compare only converged fits. An exact tie keeps the first grid value.
    if (fit$convergence == 0 && scores$macro_f1 > best_score) {
      best_score <- scores$macro_f1
      best <- list(fit = fit, scores = scores, decay = decay)
    }
  }
  
  prefix <- paste0("logistic_", experiment)
  write.csv(do.call(rbind, tuning),
            file.path("results", paste0(prefix, "_tuning.csv")), row.names = FALSE)
  
  if (is.null(best)) {
    stop("No converged fit for experiment ", experiment,
         ". Inspect its tuning CSV before interpreting results.")
  }
  
  scores <- best$scores
  saveRDS(
    list(model = best$fit, experiment = experiment, decay = best$decay,
         centres = inputs$centres, scales = inputs$scales,
         predictors = names(training_features), actions = actions),
    file.path("models", paste0(prefix, ".rds"))
  )
  write.csv(scores$per_class,
            file.path("results", paste0(prefix, "_per_class.csv")), row.names = FALSE)
  write.csv(as.data.frame.matrix(scores$cm),
            file.path("results/confusion_matrices", paste0(prefix, "_validation.csv")))
  
  data.frame(
    model = "Multinomial logistic regression", experiment = experiment,
    split = "validation", decay = best$decay,
    accuracy = scores$accuracy, balanced_accuracy = scores$balanced_accuracy,
    macro_f1 = scores$macro_f1, weighted_f1 = scores$weighted_f1,
    reset_both_recall = scores$per_class$recall[scores$per_class$action == "reset-both"]
  )
}

result_A <- run_logistic("A", train_A)
result_B <- run_logistic("B", train_B)
comparison <- rbind(result_A, result_B)

write.csv(comparison, "results/logistic_validation.csv", row.names = FALSE)
print(comparison, row.names = FALSE, digits = 4)
cat("Change in validation macro-F1 (B minus A):",
    round(result_B$macro_f1 - result_A$macro_f1, 4), "\n")