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
stopifnot(
  nrow(report) == 350L,
  !anyDuplicated(report[c("run_id", "analyte_id")]),
  identical(sort(unique(report$split)), c("holdout", "repeat", "train"))
)
utils::write.csv(
  report,
  file.path(out, "report.csv"),
  row.names = FALSE,
  na = ""
)
print(analysis$scores, width = Inf)
