# R/17_predict_action.R

source("R/05_feature_engineering.R")
source("R/knn_helpers.R")

port_model <- readRDS("models/knn_A.rds")

predict_action <- function(source_port, destination_port) {
  valid_port <- function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x) &&
      x >= 0 && x <= 65535 && x == floor(x)
  }
  
  if (!valid_port(source_port) || !valid_port(destination_port)) {
    stop("Enter one whole number from 0 to 65535 for each port.")
  }
  
  # Build one input row using the names expected by make_features().
  record <- data.frame(
    "Source Port" = source_port,
    "Destination Port" = destination_port,
    check.names = FALSE
  )
  
  features <- make_features(record, "A")
  encoded <- encode_knn(features, port_model$centres, port_model$scales)
  stopifnot(identical(colnames(encoded), colnames(port_model$x_train)))
  
  # Match the evaluated workflow: retrieve 15 neighbours, vote with k = 3.
  neighbours <- FNN::get.knnx(
    data = port_model$x_train,
    query = encoded,
    k = 15L,
    algorithm = "kd_tree"
  )$nn.index
  
  prediction <- vote_knn(
    neighbours, port_model$train_y, port_model$k, port_model$actions
  )
  
  # Show the actual votes so you can explain how this output was produced.
  voters <- neighbours[1, seq_len(port_model$k)]
  data.frame(
    source_port = source_port,
    destination_port = destination_port,
    neighbour_votes = paste(port_model$train_y[voters], collapse = ", "),
    predicted_action = as.character(prediction)
  )
}