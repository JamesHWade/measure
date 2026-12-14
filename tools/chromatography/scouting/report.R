# Execute the published guide once and export exactly what it scored.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, dir.exists(args[[1]]))
out <- normalizePath(args[[1]])
analysis <- new.env()
rmarkdown::render(
  "vignettes/articles/howto-lc-retention.Rmd",
  output_format = rmarkdown::html_document(
    self_contained = TRUE,
    mathjax = NULL,
    theme = "flatly",
    code_folding = "hide",
    toc = TRUE,
    toc_float = TRUE
  ),
  output_dir = out,
  envir = analysis,
  quiet = TRUE
)
report <- analysis$report
widths <- analysis$width_report
panels <- analysis$panel_report
pairs <- analysis$pairs
keys <- c("run_id", "analyte_id")
stopifnot(
  nrow(report) == 350L,
  !anyDuplicated(report[keys]),
  identical(sort(unique(report$split)), c("holdout", "repeat", "train")),
  identical(report[keys], widths[keys]),
  identical(report$predicted, widths$predicted_time),
  nrow(panels) == 50L,
  !anyDuplicated(panels$run_id),
  !anyDuplicated(pairs[c("run_id", "evidence", "analyte_1", "analyte_2")])
)
write_report <- function(data, file) {
  utils::write.csv(data, file.path(out, file), row.names = FALSE, na = "")
}
write_report(report, "report.csv")
write_report(widths, "width-report.csv")
write_report(panels, "panel-report.csv")
write_report(pairs, "pairs.csv")
print(analysis$scores, width = Inf)
print(analysis$width_scores)
