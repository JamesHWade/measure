# ==============================================================================
# Contract test: all step_measure_* print methods delegate to recipes::print_step()
# ==============================================================================

test_that("all step_measure_* print methods use recipes::print_step() cli output", {
  ns <- asNamespace("measure")
  print_methods <- grepv("^print\\.step_measure_", ls(ns))

  expect_gte(length(print_methods), 100L)

  for (method_name in print_methods) {
    fn <- get(method_name, envir = ns)
    body_text <- paste(deparse(body(fn)), collapse = "\n")
    expect_true(
      grepl("print_step\\(|print_measure_step\\(", body_text),
      info = paste0(
        method_name,
        " must delegate to recipes::print_step() or print_measure_step()."
      )
    )
  }
})

test_that("print_measure_step() emits cli bullet message and zero stdout", {
  rec <- recipes::recipe(water + fat + protein ~ ., data = meats_long) |>
    recipes::update_role(id, new_role = "id") |>
    step_measure_input_long(transmittance, location = vars(channel)) |>
    step_measure_snv()

  step_untrained <- rec$steps[[2]]
  ret_untrained <- NULL
  msg_untrained <- NULL
  stdout_untrained <- capture.output({
    msg_untrained <- capture.output(
      {
        ret_untrained <- print(step_untrained)
      },
      type = "message"
    )
  })
  expect_identical(ret_untrained, step_untrained)
  expect_length(stdout_untrained, 0L)
  expect_true(any(grepl("SNV transformation", msg_untrained)))

  rec_trained <- recipes::prep(rec)
  step_trained <- rec_trained$steps[[2]]
  ret_trained <- NULL
  msg_trained <- NULL
  stdout_trained <- capture.output({
    msg_trained <- capture.output(
      {
        ret_trained <- print(step_trained)
      },
      type = "message"
    )
  })
  expect_identical(ret_trained, step_trained)
  expect_length(stdout_trained, 0L)
  expect_true(any(grepl("SNV transformation.*Trained", msg_trained)))
})
