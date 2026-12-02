# R/12_binary_classification.R

source("R/05_feature_engineering.R")
source("R/knn_helpers.R")

knn_A <- readRDS("models/knn_A.rds")
binary_levels <- c("Not Allowed", "Allowed")
k_grid <- c(3L, 7L, 15L)

to_binary <- function(action) {
  action <- as.character(action)
  stopifnot(!anyNA(action), all(action %in% actions))
  factor(ifelse(action == "allow", "Allowed", "Not Allowed"),
         levels = binary_levels)
}

# Reuse A's training-only encoding and the original training row order.
train_actions <- logs$Action[partition == "train"]
stopifnot(
  knn_A$experiment == "A",
  identical(as.character(knn_A$train_y), as.character(train_actions)),
  nrow(knn_A$x_train) == length(train_actions)
)
train_binary <- to_binary(train_actions)

find_neighbours <- function(rows) {
  features <- make_features(logs[rows, , drop = FALSE], "A")
  encoded <- encode_knn(features, knn_A$centres, knn_A$scales)
  stopifnot(identical(colnames(encoded), colnames(knn_A$x_train)))
  
  FNN::get.knnx(
    data = knn_A$x_train,
    query = encoded,
    k = max(k_grid),
    algorithm = "kd_tree"
  )$nn.index
}

binary_scores <- function(actual, predicted) {
  cm <- table(actual = actual, predicted = predicted)
  stopifnot(sum(cm) == length(actual), all(rowSums(cm) > 0))
  
  correct <- diag(cm)
  f1 <- 2 * correct / (rowSums(cm) + colSums(cm))
  
  list(
    cm = cm,
    accuracy = sum(correct) / sum(cm),
    macro_f1 = mean(f1)
  )
}

# Select k using validation records only.
validation_rows <- which(partition == "validation")
validation_actual <- to_binary(logs$Action[validation_rows])
validation_neighbours <- find_neighbours(validation_rows)

tuning <- data.frame(k = k_grid, validation_macro_f1 = NA_real_)

for (i in seq_along(k_grid)) {
  prediction <- vote_knn(
    validation_neighbours, train_binary, k_grid[i], binary_levels
  )
  tuning$validation_macro_f1[i] <-
    binary_scores(validation_actual, prediction)$macro_f1
}

# In an exact tie, which.max selects the first k in the declared grid.
best_k <- tuning$k[which.max(tuning$validation_macro_f1)]
write.csv(tuning, "results/binary_knn_tuning.csv", row.names = FALSE)

saveRDS(
  list(k = best_k, x_train = knn_A$x_train, train_y = train_binary,
       centres = knn_A$centres, scales = knn_A$scales,
       actions = binary_levels, predictors = knn_A$predictors,
       experiment = "C"),
  "models/knn_C_binary.rds"
)

# Evaluate once using the selected k.
test_rows <- which(partition == "test")
test_actual <- to_binary(logs$Action[test_rows])
test_prediction <- vote_knn(
  find_neighbours(test_rows), train_binary, best_k, binary_levels
)
result <- binary_scores(test_actual, test_prediction)
cm <- result$cm

false_allow <- as.integer(cm["Not Allowed", "Allowed"])
false_block <- as.integer(cm["Allowed", "Not Allowed"])
actual_not_allowed <- sum(cm["Not Allowed", ])
actual_allowed <- sum(cm["Allowed", ])

summary_C <- data.frame(
  k = best_k,
  test_records = sum(cm),
  accuracy = result$accuracy,
  macro_f1 = result$macro_f1,
  false_allow = false_allow,
  actual_not_allowed = actual_not_allowed,
  false_allow_rate = false_allow / actual_not_allowed,
  false_block = false_block,
  actual_allowed = actual_allowed,
  false_block_rate = false_block / actual_allowed
)

write.csv(summary_C, "results/binary_test_metrics.csv", row.names = FALSE)
write.csv(as.data.frame.matrix(cm),
          "results/confusion_matrices/binary_knn_test.csv")

print(tuning, row.names = FALSE, digits = 4)
print(cm)
print(summary_C, row.names = FALSE, digits = 4)