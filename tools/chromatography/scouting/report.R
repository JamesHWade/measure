# Execute each published guide once and export exactly what it scored.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, dir.exists(args[[1]]))
out <- normalizePath(args[[1]])
tutorial <- new.env(parent = globalenv())
rmarkdown::render(
  "vignettes/lc-separation.Rmd",
  output_dir = out,
  params = list(articles = "./"),
  envir = tutorial,
  quiet = TRUE
)

render_guide <- function(file) {
  analysis <- new.env(parent = globalenv())
  rmarkdown::render(
    file.path("vignettes/articles", file),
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
  analysis
}
analysis <- render_guide("howto-lc-retention.Rmd")
report <- analysis$report
widths <- analysis$width_report
panels <- analysis$panel_report
pairs <- analysis$pairs
decisions <- analysis$decisions
keys <- c("run_id", "analyte_id")
stopifnot(
  nrow(report) == 350L,
  !anyDuplicated(report[keys]),
  identical(sort(unique(report$split)), c("holdout", "repeat", "train")),
  identical(report[keys], widths[keys]),
  identical(report$predicted, widths$predicted_time),
  nrow(panels) == 50L,
  !anyDuplicated(panels$run_id),
  identical(decisions$run_id, panels$run_id),
  identical(
    unname(decisions$critical_resolution),
    unname(panels$observed_critical_resolution)
  ),
  all(is.na(decisions$method_feasible)),
  !anyDuplicated(pairs[c("run_id", "evidence", "analyte_1", "analyte_2")])
)
write_report <- function(data, file) {
  utils::write.csv(data, file.path(out, file), row.names = FALSE, na = "")
}
write_report(report, "report.csv")
write_report(widths, "width-report.csv")
write_report(panels, "panel-report.csv")
write_report(pairs, "pairs.csv")
write_report(decisions, "decisions.csv")
print(analysis$scores, width = Inf)
print(analysis$width_scores)

timing <- render_guide("howto-lc-timing.Rmd")
stopifnot(
  nrow(timing$scores) == 48L,
  nrow(timing$folds) == 48L * 30L * 7L,
  nrow(timing$transfer) == 10L * 20L * 7L,
  nrow(timing$panels) == 10L * 20L,
  all(timing$folds$run_id %in% report$run_id[report$split == "train"]),
  !any(timing$transfer$run_id %in% timing$folds$run_id),
  !anyDuplicated(timing$folds[c("candidate_id", keys)]),
  !anyDuplicated(timing$transfer[c("candidate_id", keys)]),
  !anyDuplicated(timing$panels[c("candidate_id", "run_id")])
)
write_report(timing$scores, "timing-grid.csv")
write_report(timing$folds, "timing-folds.csv")
write_report(timing$transfer, "timing-transfer.csv")
write_report(timing$panels, "timing-panels.csv")
print(timing$chosen)
print(timing$transfer_scores)
print(timing$panel_scores)

comparison <- render_guide("howto-lc-models.Rmd")
stopifnot(
  nrow(comparison$scores) == 4L,
  all(comparison$scores$status == "complete"),
  all(comparison$scores$compared == 187L),
  nrow(comparison$folds) == 4L * 30L * 7L,
  nrow(comparison$fits) == 4L * 7L,
  nrow(comparison$transfer) == 4L * 20L * 7L,
  nrow(comparison$panels) == 4L * 20L,
  all(comparison$folds$run_id %in% report$run_id[report$split == "train"]),
  !any(comparison$transfer$run_id %in% comparison$folds$run_id),
  !anyDuplicated(comparison$fits[c("candidate_id", "analyte_id")]),
  !anyDuplicated(comparison$folds[c("candidate_id", keys)]),
  !anyDuplicated(comparison$transfer[c("candidate_id", keys)]),
  !anyDuplicated(comparison$panels[c("candidate_id", "run_id")])
)
write_report(comparison$folds, "model-folds.csv")
write_report(comparison$fits, "model-fits.csv")
write_report(comparison$transfer, "model-transfer.csv")
write_report(comparison$panels, "model-panels.csv")
print(comparison$scores)
print(comparison$transfer_scores)
print(comparison$panel_scores)

diagnostics <- render_guide("howto-lc-widths.Rmd")
predictions <- diagnostics$width_predictions
signals <- diagnostics$uv_check
# Check both worked examples against the independently verified comparison.
swaps <- diagnostics$swaps
first <- swaps[swaps$run_id == "Experiment_124", ]
second <- swaps[swaps$run_id == "Experiment_187", ]
stopifnot(
  nrow(first) == 1L,
  nrow(second) == 1L,
  all.equal(
    tutorial$comparison$resolution,
    c(first$plates_pred, first$observed)
  ),
  all.equal(
    tutorial$decisions$critical_resolution,
    c(second$plates_pred, second$floor_pred)
  ),
  identical(tutorial$decisions$meets_threshold, c(FALSE, TRUE))
)
stopifnot(
  nrow(predictions) == 350L,
  !anyDuplicated(predictions[keys]),
  all(
    predictions$prediction_status[predictions$status == "observed"] == "eluted"
  ),
  nrow(signals) == 9L,
  !anyDuplicated(signals[c("run_id", "feature_id")]),
  nrow(diagnostics$swaps) == 12L,
  !anyDuplicated(diagnostics$swaps$run_id)
)
write_report(predictions, "width-checks.csv")
write_report(signals, "uv-checks.csv")
write_report(diagnostics$swaps, "width-swaps.csv")
print(diagnostics$width_scores)

benchmark <- diagnostics$benchmark
benchmark_panels <- diagnostics$benchmark_panels
benchmark_scores <- diagnostics$benchmark_scores
stopifnot(
  nrow(benchmark) == 1400L,
  nrow(benchmark_panels) == 200L,
  nrow(benchmark_scores) == 20L,
  !anyDuplicated(benchmark[c("candidate_id", keys)]),
  !anyDuplicated(benchmark_panels[c("candidate_id", "run_id")]),
  !anyDuplicated(benchmark_scores[c("candidate_id", "split")]),
  all(table(benchmark$candidate_id) == 140L),
  all(table(benchmark_panels$candidate_id) == 20L),
  all(benchmark_scores$observed[benchmark_scores$split == "holdout"] == 101L),
  all(benchmark_scores$observed[benchmark_scores$split == "repeat"] == 16L)
)
write_report(benchmark, "benchmark-peaks.csv")
write_report(benchmark_panels, "benchmark-panels.csv")
write_report(benchmark_scores, "benchmark-scores.csv")
print(benchmark_scores)

neighbors <- render_guide("howto-lc-review.Rmd")
stopifnot(
  identical(neighbors$review$run_id, decisions$run_id),
  # Both guides must apply the same rule to the seven targets.
  identical(neighbors$review$named_status, decisions$status),
  nrow(neighbors$sensitivity) == 3L * 50L,
  !anyDuplicated(neighbors$sensitivity[c("run_id", "width_scale")]),
  nrow(neighbors$cycles) == 19L
)
write_report(neighbors$review, "neighbor-review.csv")
write_report(neighbors$sensitivity, "neighbor-widths.csv")
write_report(neighbors$cycles, "cycle-times.csv")
