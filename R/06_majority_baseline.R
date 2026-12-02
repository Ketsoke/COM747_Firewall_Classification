# R/06_majority_baseline.R

logs <- readRDS("data/firewall_clean.rds")
partition <- readRDS("data/firewall_split.rds")
actions <- c("allow", "deny", "drop", "reset-both")

stopifnot(length(partition) == nrow(logs), !anyNA(partition))

# Learn the majority action from training labels only.
train_y <- factor(logs$Action[partition == "train"], levels = actions)
validation_y <- factor(logs$Action[partition == "validation"], levels = actions)
stopifnot(length(train_y) == 34301L, length(validation_y) == 11434L,
          !anyNA(train_y), !anyNA(validation_y))

training_counts <- table(train_y)
majority_action <- names(training_counts)[which.max(training_counts)]

# Predict the same action for every validation record.
predicted <- factor(
  rep(majority_action, length(validation_y)),
  levels = actions
)

# Rows are actual actions; columns are predicted actions.
cm <- table(actual = validation_y, predicted = predicted)
correct <- diag(cm)
actual_count <- rowSums(cm)
predicted_count <- colSums(cm)

# Use zero precision when the model never predicts a class.
precision <- numeric(length(actions))
has_predictions <- predicted_count > 0
precision[has_predictions] <-
  correct[has_predictions] / predicted_count[has_predictions]

stopifnot(all(actual_count > 0))
recall <- correct / actual_count
f1 <- 2 * correct / (actual_count + predicted_count)

per_class <- data.frame(
  action = actions,
  support = as.integer(actual_count),
  precision = as.numeric(precision),
  recall = as.numeric(recall),
  f1 = as.numeric(f1)
)

metrics <- data.frame(
  model = "Majority baseline",
  split = "validation",
  predicted_action = majority_action,
  accuracy = sum(correct) / sum(cm),
  balanced_accuracy = mean(recall),
  macro_f1 = mean(f1),
  weighted_f1 = weighted.mean(f1, actual_count)
)

dir.create("results/confusion_matrices", recursive = TRUE, showWarnings = FALSE)
dir.create("models", showWarnings = FALSE)

write.csv(metrics, "results/baseline_validation_metrics.csv", row.names = FALSE)
write.csv(per_class, "results/baseline_validation_per_class.csv", row.names = FALSE)
write.csv(as.data.frame.matrix(cm),
          "results/confusion_matrices/baseline_validation.csv")
saveRDS(list(action = majority_action, levels = actions),
        "models/majority_baseline.rds")

print(cm)
print(metrics, row.names = FALSE, digits = 4)
print(per_class, row.names = FALSE, digits = 4)