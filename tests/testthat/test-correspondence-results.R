# Three annotated runs of compounds A, B and C. A and B swap places in run r2.
# C is absent from r2, and r3 holds an extra compound X.
# Every area is 10 times the concentration.
tracked_fixture <- function() {
  uv <- list(
    A = c(0.1, 0.9, 0.4, 0.1),
    B = c(0.8, 0.2, 0.1, 0.1),
    C = c(0.1, 0.1, 0.2, 0.9),
    X = c(0.1, 0.2, 0.9, 0.2)
  )
  truth <- c("A", "B", "C", "B", "A", "A", "B", "X", "C")
  peaks <- tibble::tibble(
    run_id = rep(c("r1", "r2", "r3"), c(3L, 2L, 4L)),
    feature_id = paste0("p", c(1:3, 1:2, 1:4)),
    location = c(4, 5, 7, 4.1, 5.1, 4, 5, 6.6, 7),
    width = c(0.4, 0.4, 0.4, 0.4, 0.4, 0.4, 0.4, 0.5, 0.5),
    area = c(100, 200, 50, 210, 90, 110, 190, 30, 60),
    height = area / 2,
    source_id = paste0("file-", run_id),
    uv_spectrum = uv[truth]
  )
  corr <- measure_correspondence(peaks, rt_sigma = 2, min_uv_cosine = 0.95)
  tracks <- corr$assignments$track_id[1:3]
  list(corr = corr, tracks = stats::setNames(tracks, c("A", "B", "C")))
}

# An exact line. Its perfect fit makes lm() warn.
linear_curve <- function(response = "area", scale = 10) {
  conc <- c(1, 5, 10, 20)
  data <- data.frame(conc, signal = scale * conc)
  names(data)[[2]] <- response
  suppressWarnings(measure_calibration_fit(
    data,
    stats::reformulate("conc", response),
    revision = "cal-1",
    conc_unit = "mg/L"
  ))
}

# One peak in run r2 could match either of two peaks in run r1.
ambiguous_fixture <- function() {
  peaks <- tibble::tibble(
    run_id = c("r1", "r1", "r2", "r3"),
    feature_id = c("q", "r", "p", "s"),
    location = c(4.98, 5.03, 5, 10),
    width = 0.2,
    area = c(100, 110, 105, 50)
  )
  corr <- measure_correspondence(peaks, rt_sigma = 0.5)
  list(corr = corr, track = corr$assignments$track_id[[1]])
}

test_that("concentrations follow a compound through a change in elution order", {
  input <- tracked_fixture()
  a <- measure_correspondence_quantify(
    input$corr,
    input$tracks[["A"]],
    linear_curve()
  )
  expect_identical(a$run_id, c("r1", "r2", "r3"))
  expect_identical(a$feature_id, c("p1", "p2", "p1"))
  expect_equal(a$reported_conc, c(10, 9, 11))
  expect_identical(a$outcome, rep("ok", 3))

  # The first peak of each run would mix compound B into the r2 result.
  first <- input$corr$assignments[input$corr$assignments$feature_id == "p1", ]
  expect_equal(first$area / 10, c(10, 21, 11))

  height <- measure_correspondence_quantify(
    input$corr,
    input$tracks[["A"]],
    linear_curve("height", scale = 5)
  )
  expect_equal(height$reported_conc, a$reported_conc)
  expect_identical(height$response_type, rep("height", 3))
})

test_that("missing, out-of-range and unusable peaks keep separate outcomes", {
  input <- tracked_fixture()
  c_track <- input$tracks[["C"]]
  result <- measure_correspondence_quantify(
    input$corr,
    c_track,
    linear_curve(),
    dilution_factor = c(r3 = 4, r1 = 2, r2 = 1)
  )
  expect_identical(result$outcome, c("ok", "missing_peak", "ok"))
  expect_equal(result$reported_conc, c(10, NA, 24))
  expect_identical(result$response, c(50, NA, 60))

  limited <- measure_correspondence_quantify(
    input$corr,
    c_track,
    linear_curve(),
    lloq = 5.5,
    uloq = 5.8,
    dilution_factor = 10
  )
  expect_identical(
    limited$outcome,
    c("below_lloq", "missing_peak", "above_uloq")
  )
  expect_equal(limited$estimated_conc, c(5, NA, 6))
  expect_identical(limited$reported_conc, rep(NA_real_, 3))

  peaks <- tibble::tibble(
    run_id = c("r1", "r2"),
    feature_id = "p",
    location = 4,
    area = c(NA, 100)
  )
  corr <- measure_correspondence(peaks)
  result <- measure_correspondence_quantify(
    corr,
    corr$tracks$track_id[[1]],
    linear_curve()
  )
  expect_identical(result$outcome, c("not_quantified", "ok"))
  expect_identical(result$feature_id, c("p", "p"))
})

test_that("an ambiguous match gets no response or concentration", {
  input <- ambiguous_fixture()
  result <- measure_correspondence_quantify(
    input$corr,
    input$track,
    linear_curve()
  )
  expect_identical(result$outcome, c("ok", "unresolved", "missing_peak"))
  expect_identical(result$response, c(100, NA, NA))
  expect_identical(result$reported_conc[2:3], c(NA_real_, NA_real_))
  expect_identical(result$feature_id[[2]], NA_character_)
  expect_identical(result$assignment_status[[2]], "unresolved_ambiguous")
})

test_that("revisions change new results and leave earlier ones alone", {
  input <- tracked_fixture()
  track <- input$tracks[["A"]]
  before <- measure_correspondence_quantify(input$corr, track, linear_curve())
  revised <- measure_correspondence_revise(
    input$corr,
    "unassign",
    revision = "corr-v2",
    run_ids = "r2",
    feature_ids = "p2",
    reason = "Peak shape is suspect"
  )
  after <- measure_correspondence_quantify(revised, track, linear_curve())

  expect_identical(after$outcome, c("ok", "unresolved", "ok"))
  expect_equal(after$reported_conc, c(10, NA, 11))
  expect_identical(after$correspondence_revision, rep("corr-v2", 3))
  expect_identical(before$correspondence_revision, rep("corr-v1", 3))
  expect_identical(before$calibration_revision, rep("cal-1", 3))
  expect_equal(before$reported_conc, c(10, 9, 11))

  conflicted <- input$corr
  conflicted$assignments$conflict_flag[[1]] <- "manual_conflict"
  result <- measure_correspondence_quantify(conflicted, track, linear_curve())
  expect_identical(result$outcome, c("unresolved", "ok", "ok"))
  expect_identical(result$reported_conc[[1]], NA_real_)

  stale <- input$corr
  stale$assignments$area[[1]] <- 5000
  expect_error(
    measure_correspondence_quantify(stale, track, linear_curve()),
    "stale"
  )
})

test_that("tracked peaks give an objective the right compounds", {
  input <- tracked_fixture()
  analytes <- input$tracks[c("A", "B")]
  objective <- function(run, ...) {
    measure_separation_objectives(
      run$peaks,
      expected_analytes = names(analytes),
      target_analyte = "A",
      require_complete = TRUE,
      unassigned = run$unassigned,
      ...
    )
  }

  r2 <- measure_correspondence_peaks(input$corr, "r2", analytes)
  expect_identical(r2$peaks$analyte, c("B", "A"))
  expect_identical(r2$peaks$location, c(4.1, 5.1))
  expect_identical(nrow(r2$unassigned), 0L)
  # Rs = 2 * (5.1 - 4.1) / (0.4 + 0.4)
  expect_equal(summary(objective(r2))$critical_resolution, 2.5)
  expect_true(summary(objective(r2))$acceptance_pass)

  r3 <- measure_correspondence_peaks(input$corr, "r3", analytes)
  expect_identical(r3$unassigned$peak_id, c("p3", "p4"))
  expect_identical(r3$unassigned$reason, rep("other_track", 2))
  # Rs = 2 * (6.6 - 5) / (0.4 + 0.5), between B and compound X
  expect_equal(summary(objective(r3))$unassigned_resolution, 3.2 / 0.9)
})

test_that("an unresolved compound cannot satisfy an objective", {
  input <- tracked_fixture()
  analytes <- input$tracks[c("A", "B")]
  revised <- measure_correspondence_revise(
    input$corr,
    "unassign",
    revision = "corr-v2",
    run_ids = "r2",
    feature_ids = "p2"
  )
  run <- measure_correspondence_peaks(revised, "r2", analytes)
  expect_identical(run$status$status, c("unresolved", "observed"))
  expect_identical(run$status$correspondence_revision, rep("corr-v2", 2))
  expect_identical(run$peaks$analyte, "B")
  expect_identical(run$unassigned$peak_id, "p2")
  expect_identical(run$unassigned$reason, "unresolved")

  result <- summary(measure_separation_objectives(
    run$peaks,
    expected_analytes = names(analytes),
    require_complete = TRUE,
    unassigned = run$unassigned
  ))
  expect_false(result$acceptance_pass)
  expect_identical(result$critical_resolution, NA_real_)
  expect_identical(result$n_unassigned, 1L)

  conflicted <- input$corr
  conflicted$assignments$conflict_flag[[5]] <- "manual_conflict"
  run <- measure_correspondence_peaks(conflicted, "r2", analytes)
  expect_identical(run$unassigned$reason, "conflict")
  expect_identical(run$status$status, c("unresolved", "observed"))
})

test_that("ambiguous peaks in a run stay unassigned", {
  input <- ambiguous_fixture()
  run <- measure_correspondence_peaks(
    input$corr,
    "r2",
    c(target = input$track)
  )
  expect_identical(nrow(run$peaks), 0L)
  expect_identical(run$status$status, "unresolved")
  expect_identical(run$unassigned$peak_id, "p")
  expect_identical(run$unassigned$reason, "unresolved")
  missing <- measure_correspondence_peaks(
    input$corr,
    "r3",
    c(target = input$track)
  )
  expect_identical(missing$status$status, "missing")
  expect_identical(missing$unassigned$reason, "other_track")
})

test_that("unusable inputs are explained", {
  input <- tracked_fixture()
  track <- input$tracks[["A"]]
  quantify <- function(...) {
    measure_correspondence_quantify(input$corr, track, ...)
  }
  ratio <- linear_curve("response_ratio")
  expect_snapshot(error = TRUE, {
    measure_correspondence_quantify(input$corr$assignments, track, ratio)
    measure_correspondence_quantify(input$corr, "nobody", linear_curve())
    quantify(ratio$model)
    quantify(ratio)
    quantify(linear_curve(), dilution_factor = 0)
    quantify(linear_curve(), dilution_factor = c(r1 = 1, r2 = 2))
    quantify(linear_curve(), lloq = 5, uloq = 5)
    measure_correspondence_peaks(input$corr, "r9", input$tracks)
    measure_correspondence_peaks(input$corr, "r1", unname(input$tracks))
    measure_correspondence_peaks(input$corr, "r1", c(A = track, B = track))
  })
})
