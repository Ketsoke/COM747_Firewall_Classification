# R/11_heldout_evaluation.R

source("R/05_feature_engineering.R")
source("R/knn_helpers.R")

if (!requireNamespace("FNN", quietly = TRUE)) stop("Install FNN first.")
if (!requireNamespace("ranger", quietly = TRUE)) stop("Install ranger first.")

knn_model <- readRDS("models/knn_A.rds")
forest_model <- readRDS("models/forest_B.rds")

# Evaluate both selected models on exactly the same rows, in the same order.
test_rows <- which(partition == "test")
test_logs <- logs[test_rows, , drop = FALSE]
actual <- factor(test_logs$Action, levels = actions)

stopifnot(
  length(test_rows) == 11435L,
  !anyNA(actual),
  sum(actual == "reset-both") == 11L,
  knn_model$experiment == "A",
  knn_model$k == 3L,
  identical(levels(knn_model$train_y), actions),
  forest_model$num.trees == 300L,
  forest_model$mtry == 8L
)

# Experiment A: use the training means, scales, examples and labels saved
# with the selected KNN model.
features_A <- make_features(test_logs, "A")
stopifnot(identical(names(features_A), knn_model$predictors))

x_test <- encode_knn(features_A, knn_model$centres, knn_model$scales)
stopifnot(identical(colnames(x_test), colnames(knn_model$x_train)))

# Reproduce the validation neighbour-search procedure, including its
# handling of equal distances: request 15, then vote with the chosen k.
neighbours <- FNN::get.knnx(
  data = knn_model$x_train,
  query = x_test,
  k = 15L,
  algorithm = "kd_tree"
)$nn.index

pred_A <- vote_knn(neighbours, knn_model$train_y, knn_model$k, actions)

# Experiment B: predict with the saved forest and retrospective features.
features_B <- make_features(test_logs, "B")
pred_B <- predict(forest_model, data = features_B, num.threads = 2)$predictions

evaluate <- function(predicted, experiment, model_name) {
  predicted <- factor(as.character(predicted), levels = actions)
  stopifnot(length(predicted) == length(actual), !anyNA(predicted))
  
  cm <- table(actual = actual, predicted = predicted)
  correct <- diag(cm)
  support <- rowSums(cm)
  predicted_count <- colSums(cm)
  stopifnot(all(support > 0), sum(cm) == length(actual))
  
  precision <- correct / pmax(predicted_count, 1)
  recall <- correct / support
  f1 <- 2 * correct / (support + predicted_count)
  
  per_class <- data.frame(
    experiment = experiment,
    model = model_name,
    action = actions,
    support = as.integer(support),
    predicted_count = as.integer(predicted_count),
    correct = as.integer(correct),
    precision = as.numeric(precision),
    recall = as.numeric(recall),
    f1 = as.numeric(f1)
  )
  
  summary <- data.frame(
    experiment = experiment,
    model = model_name,
    split = "test",
    records = sum(cm),
    accuracy = sum(correct) / sum(cm),
    balanced_accuracy = mean(recall),
    macro_f1 = mean(f1),
    weighted_f1 = weighted.mean(f1, support),
    reset_both_correct = as.integer(correct["reset-both"]),
    reset_both_total = as.integer(support["reset-both"])
  )
  
  cm_path <- file.path(
    "results", "confusion_matrices",
    paste0("selected_", experiment, "_test.csv")
  )
  write.csv(as.data.frame.matrix(cm), cm_path)
  
  list(summary = summary, per_class = per_class)
}

eval_A <- evaluate(pred_A, "A", "KNN")
eval_B <- evaluate(pred_B, "B", "Random forest")

test_comparison <- rbind(eval_A$summary, eval_B$summary)
test_per_class <- rbind(eval_A$per_class, eval_B$per_class)

write.csv(test_comparison, "results/selected_test_metrics.csv", row.names = FALSE)
write.csv(test_per_class, "results/selected_test_per_class.csv", row.names = FALSE)

# Preserve paired predictions so later error analysis uses these exact results.
write.csv(
  data.frame(
    clean_row = test_rows,
    actual = actual,
    predicted_A = pred_A,
    predicted_B = pred_B
  ),
  "results/selected_test_predictions.csv",
  row.names = FALSE
)

print(test_comparison, row.names = FALSE, digits = 4)
print(subset(test_per_class, action == "reset-both"), row.names = FALSE, digits = 4)