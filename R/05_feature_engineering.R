# R/05_feature_engineering.R

# Classify a port number by range. Keep port 0 separate because it
# actually appears in these logs and has a reserved designation.
port_range <- function(port) {
  category <- cut(
    port,
    breaks = c(-1, 0, 1023, 49151, 65535),
    labels = c("reserved_zero", "well_known", "registered", "dynamic")
  )
  category
}

# A small, explicit set of commonly recognised port conventions.
# These labels describe possible services; protocol and application are unknown.
service_hint <- function(port) {
  lookup <- c(
    "22" = "ssh", "25" = "smtp", "53" = "dns",
    "80" = "http", "123" = "ntp", "443" = "https",
    "445" = "smb", "3389" = "rdp"
  )
  
  hint <- unname(lookup[as.character(port)])
  hint[is.na(hint)] <- "other"
  factor(hint, levels = c(unname(lookup), "other"))
}

# Reuse this function later for training, validation and final testing.
make_features <- function(logs, experiment = c("A", "B")) {
  experiment <- match.arg(experiment)
  
  port_fields <- c("Source Port", "Destination Port")
  retrospective_fields <- c(
    "NAT Source Port", "NAT Destination Port", "Bytes",
    "Bytes Sent", "Bytes Received", "Packets", "Elapsed Time (sec)",
    "pkts_sent", "pkts_received"
  )
  
  required <- port_fields
  if (experiment == "B") required <- c(required, retrospective_fields)
  
  missing_fields <- setdiff(required, names(logs))
  if (length(missing_fields) > 0) {
    stop("Missing input columns: ", paste(missing_fields, collapse = ", "))
  }
  
  source <- logs[["Source Port"]]
  destination <- logs[["Destination Port"]]
  
  features <- data.frame(
    source_port = source,
    destination_port = destination,
    source_range = port_range(source),
    destination_range = port_range(destination),
    source_service_hint = service_hint(source),
    destination_service_hint = service_hint(destination)
  )
  
  if (experiment == "B") {
    extra <- logs[retrospective_fields]
    names(extra) <- c(
      "nat_source_port", "nat_destination_port", "bytes",
      "bytes_sent", "bytes_received", "packets", "elapsed_seconds",
      "packets_sent", "packets_received"
    )
    features <- cbind(features, extra)
  }
  
  rownames(features) <- NULL
  features
}

# Verify the range boundaries, including the transition to dynamic ports.
stopifnot(identical(
  as.character(port_range(c(0, 1, 1023, 1024, 49151, 49152, 65535))),
  c("reserved_zero", "well_known", "well_known", "registered",
    "registered", "dynamic", "dynamic")
))

# Use training rows only for this checkpoint.
logs <- readRDS("data/firewall_clean.rds")
partition <- readRDS("data/firewall_split.rds")
stopifnot(length(partition) == nrow(logs), !anyNA(partition))
train <- logs[partition == "train", , drop = FALSE]

train_A <- make_features(train, "A")
train_B <- make_features(train, "B")

stopifnot(
  nrow(train_A) == 34301L,
  ncol(train_A) == 6L,
  ncol(train_B) == 15L,
  identical(train_A, train_B[names(train_A)]),
  !anyNA(train_A),
  !anyNA(train_B),
  !("Action" %in% names(train_A)),
  !("Action" %in% names(train_B))
)

feature_dictionary <- data.frame(
  predictor = names(train_B),
  experiment = ifelse(names(train_B) %in% names(train_A), "A and B", "B only")
)
write.csv(feature_dictionary, "results/feature_dictionary.csv", row.names = FALSE)

cat("Experiment A:", nrow(train_A), "training rows,", ncol(train_A), "predictors\n")
cat("Experiment B:", nrow(train_B), "training rows,", ncol(train_B), "predictors\n")
print(head(train_A, 5), row.names = FALSE)