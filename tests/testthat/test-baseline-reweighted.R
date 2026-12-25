# Reference baselines from pybaselines 1.2.1, an independent implementation of
# the published algorithms: lam = 100, max_iter = 3, tol = 0. It counts from
# zero, so it solves four times.
# fmt: skip
reweighted_signal <- c(0.5179, 0.5249, 0.542, 0.5429, 0.5793, 0.599, 0.6223, 0.6374, 0.6642, 0.6831, 0.7082, 0.7964, 0.9369, 1.1949, 1.5019, 1.7574, 1.8019, 1.6061, 1.3479, 1.0974, 0.9768, 0.9503, 0.9707, 0.9751, 0.9842, 1.0204, 1.1081, 1.2643, 1.5019, 1.6849, 1.6574, 1.4755, 1.2708, 1.204, 1.1952, 1.1944, 1.2293, 1.2487, 1.2907, 1.2987)
# fmt: skip
reweighted_reference <- list(
  airpls = c(0.4853998933, 0.5075144332, 0.5296289731, 0.5517435131, 0.573858053, 0.5959725929, 0.6180871328, 0.6402016727, 0.6623162126, 0.6844002392, 0.7064232393, 0.7283382286, 0.7501195246, 0.7717414446, 0.793178306, 0.8144044261, 0.8353941223, 0.856121712, 0.8765615125, 0.8966878411, 0.9164750153, 0.9358973524, 0.9549291697, 0.973697929, 0.9923310923, 1.010982403, 1.029562587, 1.048078757, 1.066538025, 1.084947504, 1.103314307, 1.121645547, 1.139948335, 1.158229786, 1.176497011, 1.194757123, 1.213017236, 1.231277348, 1.249537461, 1.267797573),
  arpls = c(0.5005400882, 0.5203350467, 0.5403019049, 0.5606581062, 0.5816380509, 0.6032985882, 0.6256732003, 0.6487523978, 0.6724929674, 0.6967381793, 0.7212483774, 0.7456475258, 0.7694291056, 0.7925935102, 0.815176738, 0.8372147873, 0.8587436565, 0.8797993441, 0.9004178482, 0.9206351673, 0.9404872997, 0.9600285178, 0.9796761472, 0.9997502288, 1.020481043, 1.041852367, 1.06348517, 1.084785897, 1.10560642, 1.125801129, 1.145224415, 1.163730671, 1.181174286, 1.197409653, 1.212949515, 1.228372509, 1.24407978, 1.260132753, 1.276445069, 1.292816067),
  iarpls = c(0.5004515408, 0.5202656034, 0.5402531957, 0.5606341746, 0.5816458609, 0.6033482454, 0.6257778634, 0.6489277718, 0.6727562518, 0.6971063126, 0.7217354046, 0.7462609192, 0.7701648972, 0.7934305712, 0.8160412015, 0.8379800542, 0.8592303978, 0.8797755027, 0.8995986411, 0.9186830878, 0.9370121221, 0.9545690484, 0.9717350015, 0.9888484269, 1.00623742, 1.024092597, 1.042384202, 1.061045558, 1.08001108, 1.099215196, 1.118592342, 1.138076952, 1.157603467, 1.177106333, 1.196520041, 1.216047955, 1.23588024, 1.255990589, 1.276286897, 1.296604158)
)

test_that("reweighted baselines match an independent implementation", {
  y <- reweighted_signal
  expect_equal(
    .airpls_baseline(y, 100, max_iter = 4, tol = 0),
    reweighted_reference$airpls,
    tolerance = 1e-8
  )
  expect_equal(
    .arpls_baseline(y, 100, max_iter = 4, tol = 0),
    reweighted_reference$arpls,
    tolerance = 1e-8
  )
  expect_equal(
    .reweighted_baseline(
      y,
      100,
      max_iter = 4,
      reweight = .iarpls_weights,
      converged = .weights_settled(0)
    ),
    reweighted_reference$iarpls,
    tolerance = 1e-8
  )
})

test_that("reweighted baselines recover peak area on a curved baseline", {
  withr::local_seed(21)
  x <- seq(0, 10, length.out = 600)
  peaks <- 0.5 * dnorm(x, 3, 0.15) + 1.2 * dnorm(x, 6, 0.25)
  baseline <- 0.5 + 0.08 * x + 0.25 * exp(-x / 3)
  y <- peaks + baseline + rnorm(600, sd = 0.005)

  fits <- list(
    airpls = .airpls_baseline(y, 1e5, 50, 1e-3),
    arpls = .arpls_baseline(y, 1e5, 50, 1e-3),
    iarpls = .iarpls_baseline(y, 1e6, 1e4, 50, 1e-3)
  )
  for (name in names(fits)) {
    area <- sum(y - fits[[name]]) / sum(peaks)
    expect_lt(abs(area - 1), 0.05, label = paste(name, "area error"))
  }
})

test_that("arpls reports that ratio no longer has an effect", {
  data <- tibble::tibble(id = 1)
  data$.measures <- new_measure_list(list(
    new_measure_tbl(seq_along(reweighted_signal), reweighted_signal)
  ))
  lifecycle::expect_deprecated(
    recipe(data) |> step_measure_baseline_arpls(ratio = 0.01)
  )
})

test_that("the automatic step can run every method it can select", {
  data <- tibble::tibble(id = 1)
  data$.measures <- new_measure_list(list(new_measure_tbl(
    seq(0, 10, length.out = 300),
    dnorm(seq(0, 10, length.out = 300), 5, 0.3) + 0.5
  )))
  methods <- c(
    "rolling",
    "airpls",
    "arpls",
    "snip",
    "tophat",
    "morph",
    "minima"
  )
  for (method in methods) {
    trained <- prep(
      recipe(data) |> step_measure_baseline_auto(methods = method)
    )
    expect_equal(trained$steps[[1]]$selected_method, method)
    baked <- bake(trained, new_data = NULL)
    expect_length(baked$.measures[[1]]$value, 300)
  }
})
