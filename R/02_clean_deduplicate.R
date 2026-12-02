# Reconstructed preparation stage 02. Keep the first occurrence of each whole row.
source("R/01_import_audit.R")
clean <- raw[!repeats, , drop = FALSE]
rownames(clean) <- NULL
class_counts <- function(x) as.integer(table(factor(x, levels = actions)))
action_counts <- data.frame(action = actions, original = class_counts(raw$Action),
                            after_deduplication = class_counts(clean$Action))
stopifnot(anyDuplicated(clean) == 0L,
          sum(action_counts$after_deduplication) == nrow(clean))
saveRDS(clean, "data/firewall_clean.rds")
write.csv(action_counts, "results/action_counts.csv", row.names = FALSE)
