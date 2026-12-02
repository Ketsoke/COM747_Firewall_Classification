# R/04_exploratory_analysis.R

# 1. Load the cleaned records and the saved split.
required <- c("data/firewall_clean.rds", "data/firewall_split.rds")
if (!all(file.exists(required))) {
  stop("Open the coursework .Rproj and run the cleaning and splitting scripts first.")
}

logs <- readRDS(required[1])
partition <- readRDS(required[2])

stopifnot(
  length(partition) == nrow(logs),
  !anyNA(partition),
  all(partition %in% c("train", "validation", "test"))
)

train <- logs[partition == "train", , drop = FALSE]
actions <- c("allow", "deny", "drop", "reset-both")
train$Action <- factor(train$Action, levels = actions)

stopifnot(nrow(train) == 34301L, !anyNA(train$Action))
dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

# 2. Count the four actions and calculate their training percentages.
action_counts <- table(train$Action)
class_summary <- data.frame(
  action = names(action_counts),
  records = as.integer(action_counts),
  percent = round(100 * as.numeric(prop.table(action_counts)), 3)
)
write.csv(class_summary, "results/training_class_summary.csv", row.names = FALSE)

# 3. Describe traffic volume and duration separately for each action.
measures <- c("Bytes", "Packets", "Elapsed Time (sec)")

summarise_measure <- function(x) {
  c(
    records = length(x),
    zeros = sum(x == 0),
    mean = mean(x),
    median = median(x),
    q1 = unname(quantile(x, 0.25)),
    q3 = unname(quantile(x, 0.75)),
    p95 = unname(quantile(x, 0.95)),
    maximum = max(x)
  )
}

summary_rows <- list()
for (measure in measures) {
  for (action in actions) {
    values <- train[[measure]][train$Action == action]
    stats <- as.data.frame(as.list(summarise_measure(values)))
    summary_rows[[length(summary_rows) + 1L]] <-
      data.frame(action = action, measure = measure, stats)
  }
}

traffic_summary <- do.call(rbind, summary_rows)
write.csv(traffic_summary, "results/training_traffic_summary.csv",
          row.names = FALSE)

# 4. Count the recorded actions for each exact source/destination port pair.
port_pairs <- aggregate(
  x = list(records = rep.int(1L, nrow(train))),
  by = list(
    source_port = train[["Source Port"]],
    destination_port = train[["Destination Port"]],
    action = train$Action
  ),
  FUN = sum
)

# Each row of pair_counts represents one distinct port pair.
# Each column gives the number of training records for one action.
pair_counts <- reshape(
  port_pairs, idvar = c("source_port", "destination_port"),
  timevar = "action", direction = "wide"
)
count_columns <- paste0("records.", actions)
counts <- as.matrix(pair_counts[count_columns])
counts[is.na(counts)] <- 0L

pair_counts[count_columns] <- as.data.frame(counts)
pair_counts$total_records <- rowSums(counts)
pair_counts$distinct_actions <- rowSums(counts > 0)
mixed <- pair_counts$distinct_actions > 1L

pair_audit <- data.frame(
  training_records = nrow(train),
  distinct_port_pairs = nrow(pair_counts),
  pairs_with_multiple_actions = sum(mixed),
  records_in_mixed_pairs = sum(pair_counts$total_records[mixed]),
  minimum_port_only_training_errors =
    sum(pair_counts$total_records - apply(counts, 1, max))
)

stopifnot(sum(pair_counts$total_records) == nrow(train))
write.csv(pair_audit, "results/training_port_pair_audit.csv", row.names = FALSE)

mixed_pairs <- pair_counts[mixed, , drop = FALSE]
mixed_pairs <- mixed_pairs[order(-mixed_pairs$total_records), , drop = FALSE]
write.csv(mixed_pairs, "results/training_mixed_port_pairs.csv", row.names = FALSE)

# 5. Plot traffic volume by action. Adding 1 keeps zero-byte records visible.
png("figures/training_bytes_by_action.png",
    width = 1800, height = 1200, res = 180)

boxplot(
  log10(train[["Bytes"]] + 1) ~ train$Action,
  xlab = "Recorded firewall action",
  ylab = "log10(total bytes + 1)",
  main = "Traffic volume by recorded firewall action",
  col = c("#77B5D9", "#EDB66A", "#82C7A5", "#C3A4D5"),
  pch = 16, cex = 0.45
)
dev.off()

# Print the main checkpoints to the Console.
print(class_summary, row.names = FALSE)
print(pair_audit, row.names = FALSE)
print(head(mixed_pairs, 5), row.names = FALSE)