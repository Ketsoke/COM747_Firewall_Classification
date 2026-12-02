# R/09_random_forest.R

source("R/05_feature_engineering.R")

train_y <- factor(logs$Action[partition == "train"], levels = actions)
validation_logs <- logs[partition == "validation", , drop = FALSE]
validation_y <- factor(validation_logs$Action, levels = actions)

stopifnot(
  length(train_y) == 34301L,
  length(validation_y) == 11434L,
  !anyNA(train_y),
  !anyNA(validation_y)
)

dir.create("models", showWarnings = FALSE)
dir.create("results/confusion_matrices", recursive = TRUE, showWarnings = FALSE)

run_forest <- function(experiment, x_train) {
  x_validation <- make_features(validation_logs, experiment)
  p <- ncol(x_train)
  
  # Compare a small and a larger set of candidate predictors per split.
  mtry_values <- unique(c(floor(sqrt(p)), ceiling(p / 2)))
  grid <- expand.grid(
    mtry = mtry_values,
    min_node_size = c(5L, 1L)
  )
  
  tuning <- vector("list", nrow(grid))
  best_f1 <- -Inf
  best <- NULL
  
  for (i in seq_len(nrow(grid))) {
    mtry <- grid$mtry[i]
    node_size <- grid$min_node_size[i]
    
    cat("Fitting forest", experiment, "| mtry =", mtry,
        "| min.node.size =", node_size, "\n")
    
    fit <- ranger::ranger(
      x = x_train,
      y = train_y,
      num.trees = 300,
      mtry = mtry,
      min.node.size = node_size,
      respect.unordered.factors = "order",
      seed = 42,
      num.threads = 2,
      write.forest = TRUE
    )
    
    predicted <- predict(fit, data = x_validation, num.threads = 2)$predictions
    cm <- table(actual = validation_y, predicted = factor(predicted, levels = actions))
    
    correct <- diag(cm)
    support <- rowSums(cm)
    predicted_count <- colSums(cm)
    stopifnot(sum(cm) == length(validation_y), all(support > 0))
    
    precision <- correct / pmax(predicted_count, 1)
    recall <- correct / support
    f1 <- 2 * correct / (support + predicted_count)
    macro_f1 <- mean(f1)
    
    tuning[[i]] <- data.frame(
      experiment = experiment, mtry = mtry, min_node_size = node_size,
      macro_f1 = macro_f1
    )
    
    # An exact tie retains the first configuration in the grid.
    if (macro_f1 > best_f1) {
      best_f1 <- macro_f1
      best <- list(
        model = fit,
        cm = cm,
        per_class = data.frame(
          action = actions,
          support = as.integer(support),
          precision = as.numeric(precision),
          recall = as.numeric(recall),
          f1 = as.numeric(f1)
        ),
        metrics = data.frame(
          model = "Random forest",
          experiment = experiment,
          split = "validation",
          trees = 300,
          mtry = mtry,
          min_node_size = node_size,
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
  
  prefix <- paste0("forest_", experiment)
  saveRDS(best$model, file.path("models", paste0(prefix, ".rds")))
  write.csv(do.call(rbind, tuning),
            file.path("results", paste0(prefix, "_tuning.csv")), row.names = FALSE)
  write.csv(best$per_class,
            file.path("results", paste0(prefix, "_per_class.csv")), row.names = FALSE)
  write.csv(as.data.frame.matrix(best$cm),
            file.path("results/confusion_matrices", paste0(prefix, "_validation.csv")))
  
  best$metrics
}

forest_A <- run_forest("A", train_A)
forest_B <- run_forest("B", train_B)
forest_comparison <- rbind(forest_A, forest_B)

write.csv(forest_comparison, "results/forest_validation.csv", row.names = FALSE)
print(forest_comparison, row.names = FALSE, digits = 4)