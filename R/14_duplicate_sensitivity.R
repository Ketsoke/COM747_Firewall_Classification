# R/14_duplicate_sensitivity.R

raw <- read.csv("data/main dataa.csv",
                check.names = FALSE, stringsAsFactors = FALSE)
clean <- readRDS("data/firewall_clean.rds")
partition <- readRDS("data/firewall_split.rds")
pred <- read.csv("results/selected_test_predictions.csv",
                 stringsAsFactors = FALSE)

actions <- c("allow", "deny", "drop", "reset-both")
test_rows <- which(partition == "test")

# Check that the saved predictions and the cleaned data still align.
stopifnot(
  identical(names(raw), names(clean)),
  !anyNA(raw),
  nrow(clean) == length(partition),
  identical(pred$clean_row, test_rows),
  identical(pred$actual, as.character(clean$Action[test_rows]))
)

# Count exact matches across all 12 original columns, including Action.
# The extra column identifies the original row in the cleaned dataset.
lookup <- clean
lookup$clean_row <- seq_len(nrow(clean))

matched <- merge(raw, lookup, by = names(raw), all.x = TRUE, sort = FALSE)
stopifnot(nrow(matched) == nrow(raw), !anyNA(matched$clean_row))

frequency <- tabulate(matched$clean_row, nbins = nrow(clean))
stopifnot(
  all(frequency >= 1L),
  sum(frequency) == 65532L,
  sum(frequency - 1L) == 8362L
)

test_weights <- frequency[test_rows]

# Construct a confusion matrix using the specified row weights.
score <- function(prediction, weights, experiment, weighting) {
  records <- data.frame(
    actual = factor(pred$actual, levels = actions),
    predicted = factor(prediction, levels = actions),
    weight = weights
  )
  stopifnot(!anyNA(records), all(weights >= 1))
  
  cm <- xtabs(weight ~ actual + predicted, data = records)
  correct <- diag(cm)
  support <- rowSums(cm)
  predicted_count <- colSums(cm)
  stopifnot(all(support > 0), sum(cm) == sum(weights))
  
  data.frame(
    experiment = experiment,
    weighting = weighting,
    evaluated_rows = sum(cm),
    accuracy = sum(correct) / sum(cm),
    balanced_accuracy = mean(correct / support),
    macro_f1 = mean(2 * correct / (support + predicted_count))
  )
}

once <- rep.int(1L, nrow(pred))

comparison <- rbind(
  score(pred$predicted_A, once,         "A - KNN",    "Distinct records"),
  score(pred$predicted_A, test_weights, "A - KNN",    "Original frequency"),
  score(pred$predicted_B, once,         "B - Forest", "Distinct records"),
  score(pred$predicted_B, test_weights, "B - Forest", "Original frequency")
)

# Show which logged actions gained the most weight in the test partition.
weight_summary <- aggregate(
  cbind(distinct_records = once, original_rows = test_weights),
  by = list(action = pred$actual),
  FUN = sum
)
weight_summary$extra_repeats <-
  weight_summary$original_rows - weight_summary$distinct_records

write.csv(comparison, "results/duplicate_sensitivity.csv", row.names = FALSE)
write.csv(weight_summary, "results/test_duplicate_counts.csv", row.names = FALSE)

print(comparison, row.names = FALSE, digits = 5)
print(weight_summary, row.names = FALSE)