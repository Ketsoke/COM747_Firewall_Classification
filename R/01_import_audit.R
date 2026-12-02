# Reconstructed preparation stage 01. Run from the RStudio project root.
csv_path <- file.path("data", "main dataa.csv")
raw <- read.csv(csv_path, check.names = FALSE, stringsAsFactors = FALSE)
ports <- c("Source Port", "Destination Port", "NAT Source Port", "NAT Destination Port")
counters <- c("Bytes", "Bytes Sent", "Bytes Received", "Packets",
              "Elapsed Time (sec)", "pkts_sent", "pkts_received")
actions <- c("allow", "deny", "drop", "reset-both")
stopifnot(identical(names(raw), c(ports, "Action", counters)),
          all(vapply(raw[c(ports, counters)], is.numeric, logical(1))))
invalid_port <- function(x) {
  is.na(x) | !is.finite(x) | x != floor(x) | x < 0 | x > 65535
}
invalid_rows <- Reduce("|", lapply(raw[ports], invalid_port))
repeats <- duplicated(raw)
audit <- data.frame(
  records = nrow(raw), columns = ncol(raw), missing_cells = sum(is.na(raw)),
  exact_duplicate_rows = sum(repeats), unique_records = sum(!repeats),
  rows_with_invalid_ports = sum(invalid_rows),
  file_md5 = unname(tools::md5sum(csv_path))
)
column_audit <- data.frame(column = names(raw), missing = unname(colSums(is.na(raw))))
dir.create("results", showWarnings = FALSE)
write.csv(audit, "results/data_audit.csv", row.names = FALSE)
write.csv(column_audit, "results/column_audit.csv", row.names = FALSE)
stopifnot(!anyNA(raw), !any(invalid_rows), all(raw$Action %in% actions))
