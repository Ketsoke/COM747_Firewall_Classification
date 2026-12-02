# Reconstructed preparation stage 03. Run after stage 02, from the project root.
clean <- readRDS("data/firewall_clean.rds")
actions <- c("allow", "deny", "drop", "reset-both")
stopifnot(all(clean$Action %in% actions))
# Fix both the seed and sampling algorithm to reproduce the archived split.
set.seed(42, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
partition <- rep("test", nrow(clean))
for (action in actions) {
  indices <- which(clean$Action == action)
  rows <- indices[sample.int(length(indices))]
  n_train <- round(length(rows) * 0.60)
  n_validation <- round(length(rows) * 0.20)
  partition[rows[seq_len(n_train)]] <- "train"
  partition[rows[n_train + seq_len(n_validation)]] <- "validation"
}
split_counts <- table(factor(clean$Action, levels = actions),
                      factor(partition, levels = c("train", "validation", "test")))
stopifnot(sum(split_counts) == nrow(clean), all(split_counts > 0))
saveRDS(partition, "data/firewall_split.rds")
dir.create("results", showWarnings = FALSE)
write.csv(as.data.frame.matrix(split_counts), "results/split_counts.csv")
