# R/13_port_pair_overlap.R

logs <- readRDS("data/firewall_clean.rds")
partition <- readRDS("data/firewall_split.rds")
pred <- read.csv("results/selected_test_predictions.csv",
                 stringsAsFactors = FALSE)

test_rows <- which(partition == "test")
train_rows <- which(partition == "train")
actions <- c("allow", "deny", "drop", "reset-both")

# Confirm the saved predictions still match the test records in order.
stopifnot(
  length(partition) == nrow(logs),
  identical(pred$clean_row, test_rows),
  identical(pred$actual, as.character(logs$Action[test_rows])),
  all(pred$predicted_A %in% actions)
)

pair_key <- function(data) {
  paste(data[["Source Port"]], data[["Destination Port"]], sep = ":")
}

train_pairs <- unique(pair_key(logs[train_rows, , drop = FALSE]))
test_pairs <- pair_key(logs[test_rows, , drop = FALSE])

seen <- test_pairs %in% train_pairs
group <- factor(
  ifelse(seen, "Seen in training", "Unseen in training"),
  levels = c("Seen in training", "Unseen in training")
)

# Use the four-class predictions from the selected port-only KNN.
correct <- pred$predicted_A == pred$actual

summarise_group <- function(label) {
  rows <- which(group == label)
  n <- length(rows)
  
  data.frame(
    port_pair_group = label,
    test_records = n,
    percent_of_test = 100 * n / nrow(pred),
    distinct_test_pairs = length(unique(test_pairs[rows])),
    correct = sum(correct[rows]),
    errors = sum(!correct[rows]),
    accuracy = if (n > 0) mean(correct[rows]) else NA_real_
  )
}

overlap <- do.call(rbind, lapply(levels(group), summarise_group))

# Show class composition as well: overall accuracy can differ simply
# because one group contains more records from an easier-to-predict class.
by_action <- as.data.frame(table(
  port_pair_group = group,
  actual = factor(pred$actual, levels = actions)
))
names(by_action)[3] <- "support"

correct_counts <- as.data.frame(table(
  port_pair_group = group[correct],
  actual = factor(pred$actual[correct], levels = actions)
))
by_action$correct <- correct_counts$Freq
by_action$recall <- with(
  by_action, ifelse(support > 0, correct / support, NA_real_)
)

stopifnot(
  sum(overlap$test_records) == 11435L,
  sum(overlap$correct) == sum(correct),
  sum(by_action$support) == nrow(pred)
)

write.csv(overlap, "results/test_port_pair_overlap.csv", row.names = FALSE)
write.csv(by_action, "results/test_port_pair_recall.csv", row.names = FALSE)

print(overlap, row.names = FALSE, digits = 4)
print(by_action, row.names = FALSE, digits = 4)


unseen_deny <- group == "Unseen in training" & pred$actual == "deny"
counts <- table(factor(pred$predicted_A[unseen_deny], levels = actions))

deny_breakdown <- data.frame(
  predicted_action = names(counts),
  records = as.integer(counts),
  percent_of_unseen_deny = round(100 * as.integer(counts) / sum(counts), 2)
)

write.csv(deny_breakdown, "results/unseen_deny_predictions.csv", row.names = FALSE)
print(deny_breakdown, row.names = FALSE)