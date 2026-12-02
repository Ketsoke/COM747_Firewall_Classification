# R/16_paper_results_table.R

test <- read.csv("results/selected_test_metrics.csv")
test <- test[order(test$experiment), ]

stopifnot(
  identical(as.character(test$experiment), c("A", "B")),
  all(test$split == "test"),
  all(test$records == 11435L),
  all(test$reset_both_total == 11L)
)

paper_table <- data.frame(
  Experiment = c("A: ports only", "B: retrospective"),
  Model = test$model,
  `Accuracy (%)` = sprintf("%.2f", 100 * test$accuracy),
  `Balanced accuracy` = sprintf("%.4f", test$balanced_accuracy),
  `Macro-F1` = sprintf("%.4f", test$macro_f1),
  `Weighted-F1` = sprintf("%.4f", test$weighted_f1),
  `reset-both correct / actual` = paste(test$reset_both_correct,
                                        test$reset_both_total, sep = "/"),
  check.names = FALSE
)

dir.create("report", showWarnings = FALSE)
write.csv(paper_table, "report/heldout_results_table.csv", row.names = FALSE)
print(paper_table, row.names = FALSE)