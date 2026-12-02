# R/15_model_comparison_figure.R

files <- c(
  "Logistic regression" = "results/logistic_validation.csv",
  "Decision tree"       = "results/tree_validation.csv",
  "Random forest"       = "results/forest_validation.csv",
  "KNN"                 = "results/knn_validation.csv"
)

comparison <- do.call(rbind, lapply(names(files), function(model) {
  x <- read.csv(files[[model]])
  stopifnot(nrow(x) == 2L, setequal(x$experiment, c("A", "B")),
            all(x$split == "validation"), all(is.finite(x$macro_f1)))
  
  data.frame(
    model = model,
    A = x$macro_f1[x$experiment == "A"],
    B = x$macro_f1[x$experiment == "B"]
  )
}))

baseline <- read.csv("results/baseline_validation_metrics.csv")$macro_f1
stopifnot(length(baseline) == 1L, is.finite(baseline))
comparison$gain <- comparison$B - comparison$A

write.csv(comparison, "results/validation_feature_comparison.csv",
          row.names = FALSE)

draw_comparison <- function() {
  y <- rev(seq_len(nrow(comparison)))
  par(mar = c(4.3, 8, 1.2, 0.8))
  plot(NA, xlim = c(0, 1), ylim = c(0.6, max(y) + 0.7),
       xlab = "Validation macro-F1", ylab = "", yaxt = "n",
       xaxs = "i", bty = "n")
  axis(2, at = y, labels = comparison$model, las = 1, tick = FALSE)
  abline(v = baseline, lty = 2, col = "grey55")
  segments(comparison$A, y, comparison$B, y, col = "grey50", lwd = 2)
  points(comparison$A, y, pch = 1, col = "#175581", cex = 1.3, lwd = 2)
  points(comparison$B, y, pch = 17, col = "#A34216", cex = 1.2)
  legend("topleft", legend = c("A: ports", "B: retrospective", "Majority baseline"),
         pch = c(1, 17, NA), lty = c(NA, NA, 2),
         col = c("#175581", "#A34216", "grey55"),
         horiz = TRUE, bty = "n", cex = 0.78)
}

pdf("figures/validation_model_comparison.pdf", width = 7, height = 3.6)
draw_comparison()
dev.off()

print(comparison, row.names = FALSE, digits = 4)