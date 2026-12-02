# R/08_decision_tree.R

source("R/05_feature_engineering.R")

training_labels <- factor(logs$Action[partition == "train"], levels = actions)
validation_logs <- logs[partition == "validation", , drop = FALSE]
validation_labels <- factor(validation_logs$Action, levels = actions)

stopifnot(
  length(training_labels) == 34301L,
  length(validation_labels) == 11434L,
  !anyNA(validation_labels)
)

dir.create("models", showWarnings = FALSE)
dir.create("results/confusion_matrices", recursive = TRUE, showWarnings = FALSE)

run_tree <- function(experiment, training_features) {
  training_data <- training_features
  training_data$action <- training_labels
  validation_features <- make_features(validation_logs, experiment)
  
  # Grow one tree using training data. Then compare pruned versions of it.
  full_tree <- rpart::rpart(
    action ~ .,
    data = training_data,
    method = "class",
    parms = list(split = "gini"),
    control = rpart::rpart.control(
      cp = 0, minsplit = 10, minbucket = 3, maxdepth = 20, xval = 0
    )
  )
  
  # Largest penalty first: an exact macro-F1 tie favours the simpler tree.
  cp_grid <- c(0.01, 0.001, 0.0001, 0)
  tuning <- vector("list", length(cp_grid))
  best <- NULL
  best_f1 <- -Inf
  
  for (i in seq_along(cp_grid)) {
    cp <- cp_grid[i]
    tree <- rpart::prune(full_tree, cp = cp)
    prediction <- predict(tree, newdata = validation_features, type = "class")
    
    cm <- table(
      actual = validation_labels,
      predicted = factor(prediction, levels = actions)
    )
    stopifnot(sum(cm) == length(validation_labels))
    
    correct <- diag(cm)
    support <- rowSums(cm)
    predicted_count <- colSums(cm)
    
    precision <- correct / pmax(predicted_count, 1)
    recall <- correct / support
    f1 <- 2 * correct / (support + predicted_count)
    macro_f1 <- mean(f1)
    leaves <- sum(tree$frame$var == "<leaf>")
    
    tuning[[i]] <- data.frame(
      experiment = experiment, cp = cp, leaves = leaves, macro_f1 = macro_f1
    )
    
    if (macro_f1 > best_f1) {
      best_f1 <- macro_f1
      best <- list(
        model = tree, cm = cm,
        per_class = data.frame(
          action = actions, support = as.integer(support),
          precision = as.numeric(precision), recall = as.numeric(recall),
          f1 = as.numeric(f1)
        ),
        metrics = data.frame(
          model = "Decision tree", experiment = experiment, split = "validation",
          cp = cp, leaves = leaves,
          accuracy = sum(correct) / sum(cm),
          balanced_accuracy = mean(recall),
          macro_f1 = macro_f1,
          weighted_f1 = weighted.mean(f1, support),
          reset_both_correct = as.integer(correct["reset-both"]),
          reset_both_total = as.integer(support["reset-both"])
        )
      )
    }
  }
  
  prefix <- paste0("tree_", experiment)
  saveRDS(best$model, file.path("models", paste0(prefix, ".rds")))
  write.csv(do.call(rbind, tuning),
            file.path("results", paste0(prefix, "_tuning.csv")), row.names = FALSE)
  write.csv(best$per_class,
            file.path("results", paste0(prefix, "_per_class.csv")), row.names = FALSE)
  write.csv(as.data.frame.matrix(best$cm),
            file.path("results/confusion_matrices", paste0(prefix, "_validation.csv")))
  
  best$metrics
}

tree_A <- run_tree("A", train_A)
tree_B <- run_tree("B", train_B)
tree_comparison <- rbind(tree_A, tree_B)

write.csv(tree_comparison, "results/tree_validation.csv", row.names = FALSE)
print(tree_comparison, row.names = FALSE, digits = 4)