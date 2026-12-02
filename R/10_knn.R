# R/10_knn.R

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

# Use one indicator column per category. The frozen factor levels from
# make_features() ensure training and validation have identical columns.
encode_knn <- function(features, centres, scales) {
  blocks <- lapply(names(features), function(name) {
    x <- features[[name]]
    
    if (is.numeric(x)) {
      block <- matrix((x - centres[[name]]) / scales[[name]], ncol = 1)
      colnames(block) <- name
      return(block)
    }
    
    stopifnot(is.factor(x), !anyNA(x))
    block <- outer(as.character(x), levels(x), FUN = "==") * 1
    colnames(block) <- paste(name, levels(x), sep = "__")
    block
  })
  
  result <- do.call(cbind, blocks)
  stopifnot(all(is.finite(result)))
  result
}

# Each neighbour has one vote. If classes tie on votes, use the class
# of the nearest neighbour among the tied classes.
vote_knn <- function(indices, labels, k, classes) {
  codes <- as.integer(labels)
  
  winners <- apply(indices[, seq_len(k), drop = FALSE], 1, function(row) {
    neighbours <- codes[row]
    votes <- tabulate(neighbours, nbins = length(classes))
    tied <- which(votes == max(votes))
    neighbours[which(neighbours %in% tied)[1]]
  })
  
  factor(classes[winners], levels = classes)
}

run_knn <- function(experiment, training_features) {
  validation_features <- make_features(validation_logs, experiment)
  numeric_names <- names(training_features)[
    vapply(training_features, is.numeric, logical(1))
  ]
  
  centres <- vapply(training_features[numeric_names], mean, numeric(1))
  scales <- vapply(training_features[numeric_names], sd, numeric(1))
  scales[scales == 0] <- 1
  
  x_train <- encode_knn(training_features, centres, scales)
  x_validation <- encode_knn(validation_features, centres, scales)
  stopifnot(identical(colnames(x_train), colnames(x_validation)))
  
  k_grid <- c(3L, 7L, 15L)
  cat("Finding validation neighbours for experiment", experiment, "\n")
  neighbours <- FNN::get.knnx(
    data = x_train, query = x_validation,
    k = max(k_grid), algorithm = "kd_tree"
  )$nn.index
  
  tuning <- vector("list", length(k_grid))
  best <- NULL
  best_f1 <- -Inf
  
  for (i in seq_along(k_grid)) {
    k <- k_grid[i]
    predicted <- vote_knn(neighbours, train_y, k, actions)
    cm <- table(actual = validation_y, predicted = predicted)
    stopifnot(sum(cm) == length(validation_y))
    
    correct <- diag(cm)
    support <- rowSums(cm)
    predicted_count <- colSums(cm)
    stopifnot(all(support > 0))
    
    precision <- correct / pmax(predicted_count, 1)
    recall <- correct / support
    f1 <- 2 * correct / (support + predicted_count)
    macro_f1 <- mean(f1)
    
    tuning[[i]] <- data.frame(experiment = experiment, k = k, macro_f1 = macro_f1)
    
    if (macro_f1 > best_f1) {
      best_f1 <- macro_f1
      best <- list(
        k = k,
        cm = cm,
        per_class = data.frame(
          action = actions, support = as.integer(support),
          precision = as.numeric(precision), recall = as.numeric(recall),
          f1 = as.numeric(f1)
        ),
        metrics = data.frame(
          model = "KNN", experiment = experiment, split = "validation",
          k = k, accuracy = sum(correct) / sum(cm),
          balanced_accuracy = mean(recall), macro_f1 = macro_f1,
          weighted_f1 = weighted.mean(f1, support),
          reset_both_correct = as.integer(correct["reset-both"]),
          reset_both_total = as.integer(support["reset-both"])
        )
      )
    }
  }
  
  prefix <- paste0("knn_", experiment)
  
  # KNN predicts from stored examples, so its model includes the training
  # matrix and labels as well as the chosen k and scaling parameters.
  saveRDS(
    list(k = best$k, x_train = x_train, train_y = train_y,
         centres = centres, scales = scales, actions = actions,
         experiment = experiment, predictors = names(training_features)),
    file.path("models", paste0(prefix, ".rds"))
  )
  write.csv(do.call(rbind, tuning),
            file.path("results", paste0(prefix, "_tuning.csv")), row.names = FALSE)
  write.csv(best$per_class,
            file.path("results", paste0(prefix, "_per_class.csv")), row.names = FALSE)
  write.csv(as.data.frame.matrix(best$cm),
            file.path("results/confusion_matrices", paste0(prefix, "_validation.csv")))
  
  best$metrics
}

knn_A <- run_knn("A", train_A)
knn_B <- run_knn("B", train_B)
knn_comparison <- rbind(knn_A, knn_B)

write.csv(knn_comparison, "results/knn_validation.csv", row.names = FALSE)
print(knn_comparison, row.names = FALSE, digits = 4)