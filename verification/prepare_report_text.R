# Run from the repository root with the two official DHS reports in reports/.
if (!requireNamespace("pdftools", quietly = TRUE)) stop("Install pdftools first.")
destination <- file.path("results", "reconciliation", "sources")
dir.create(destination, recursive = TRUE, showWarnings = FALSE)
for (document in c("FR359", "FR395")) {
  input <- file.path("reports", paste0(document, ".pdf"))
  pages <- pdftools::pdf_text(input)
  marked <- paste0("\n--- PDF PAGE ", seq_along(pages), " ---\n", pages)
  writeLines(marked, file.path(destination, paste0(document, ".txt")), useBytes = TRUE)
}
