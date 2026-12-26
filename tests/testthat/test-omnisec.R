omnisec_export <- function(long = TRUE, uv = FALSE, edit = identity) {
  volume <- seq(6, 10, by = 0.1)
  peak <- exp(-0.5 * ((volume - 8) / 0.3)^2)
  cell <- function(x) formatC(x, format = "f", digits = 5)
  raw <- list(
    "Ret. Vol." = volume,
    RI = 93 + 190 * peak,
    RALS = 34 + 24 * peak,
    LALS = 206 + 14 * peak
  )
  if (uv) {
    raw$UV <- 2 + peak
  }
  raw[["IV - DP"]] <- 37 + 40 * peak
  raw[["IV -  IP"]] <- 33.4 + 0.1 * peak
  columns <- lapply(raw, cell)
  if (long) {
    used <- volume >= 7 & volume <= 9
    adjusted <- list(
      "Adjusted RI" = 190 * peak,
      "Adjusted RALS" = 24 * peak,
      "Adjusted LALS" = 14 * peak,
      "Adjusted IV - DP" = 40 * peak,
      "Adjusted IV -  IP" = 33.4 + 0.1 * peak,
      "Molecular Weight" = rep(4.85, length(volume))
    )
    columns <- c(
      columns,
      lapply(adjusted, function(x) ifelse(used, cell(x), ""))
    )
  }
  lines <- c(
    "Data File\tC:\\data\\run.vdt",
    "Sample ID\tPullulan 71k 1 mg_ml",
    "Date Acquired\tNov 06, 2017 - 12:13:04",
    "Solvent\tNaNO3 0,1M",
    "Column Set\tA4000",
    "Flow Rate (ml/min)\t 0.700",
    "Inj. Vol. (ul)\t100.000",
    "Det. Temp (Deg C)\t30.000",
    "",
    if (long) {
      c(
        "Parameter\tInput\tCalculated",
        "Sample Conc. (mg/ml)\t 1.000\t0.0",
        "Sample dn/dc (ml/g)\t 0.000\t 0.152",
        "",
        "Ret. Vol.\t  8.00",
        "Mw - (Daltons)\t 71000",
        ""
      )
    },
    paste(names(columns), collapse = "\t"),
    do.call(paste, c(columns, sep = "\t"))
  )
  path <- file.path(
    withr::local_tempdir(.local_envir = parent.frame()),
    "run-01.txt"
  )
  writeLines(edit(lines), path)
  path
}

test_that("raw signals and settings are read from an OmniSEC export", {
  record <- measure_read_omnisec(omnisec_export())
  expect_equal(record$curves$channel_id, c("ri", "rals", "lals", "dp", "ip"))
  expect_equal(record$curves$value_unit, c("mV", "mV", "mV", "kPa", "kPa"))
  expect_equal(unique(record$curves$axis_unit), "mL")
  expect_equal(record$injections$sample_id, "Pullulan 71k 1 mg_ml")
  expect_equal(record$injections$injection_id, "run-01")

  injection <- measure_omnisec_settings(omnisec_export())
  expect_equal(injection$sample_id, "Pullulan 71k 1 mg_ml")
  expect_equal(injection$injection_id, "run-01")
  expect_equal(injection$solvent, "NaNO3 0,1M")
  expect_equal(injection$flow_rate, 0.7)
  expect_equal(injection$injection_volume, 0.1)
  expect_equal(injection$concentration, 1)
  # Zero means that none was entered.
  expect_true(is.na(injection$dn_dc))

  data <- measure_record_table(record)
  expect_equal(max(data$ri[[1]]$value), 283)
  # The two pressures share a unit, so the bridge equation applies directly.
  dp <- data$dp[[1]]$value - 0.037
  ip <- data$ip[[1]]$value
  expect_equal(max(4 * dp / (ip - 2 * dp)), 4 * 0.04 / (33.5 - 0.08))
})

test_that("adjusted signals cover only the analysed range", {
  record <- measure_read_omnisec(omnisec_export(), signals = "adjusted")
  data <- measure_record_table(record)
  expect_equal(range(data$ri[[1]]$location), c(7, 9))
  expect_equal(max(data$dp[[1]]$value), 0.04)
  expect_error(
    measure_read_omnisec(omnisec_export(long = FALSE), signals = "adjusted"),
    "long export"
  )
  blank <- omnisec_export(edit = function(x) {
    at <- grep("^Ret. Vol.\tRI", x)
    x[-seq_len(at)] <- sub("^(([^\t]*\t){6}).*$", "\\1", x[-seq_len(at)])
    x
  })
  expect_error(measure_read_omnisec(blank, signals = "adjusted"), "blank")
  expect_equal(nrow(measure_read_omnisec(blank)$curves), 5)
})

test_that("short exports, extra detectors and folders are read", {
  expect_equal(nrow(measure_read_omnisec(omnisec_export(FALSE))$curves), 5)
  with_uv <- measure_read_omnisec(omnisec_export(uv = TRUE))
  expect_true("uv" %in% with_uv$curves$channel_id)

  path <- omnisec_export()
  file.copy(path, file.path(dirname(path), "run-02.txt"))
  runs <- measure_read_folder(dirname(path), reader = measure_read_omnisec)
  expect_equal(runs$injections$injection_id, c("run-01", "run-02"))
  expect_equal(unique(runs$injections$sample_id), "Pullulan 71k 1 mg_ml")
})

test_that("other text files are refused", {
  path <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("time\tRI", "1\t2"), path)
  expect_error(measure_read_omnisec(path), "not an OmniSEC")
  expect_error(measure_omnisec_settings(path), "not an OmniSEC")
})
