# Transport for many rows at once. Each row has its own program, coefficients
# and clock. The quadrature rule matches the one-at-a-time functions, which
# remain the reference for these results.

# Program cells on the inlet clock, padded to a common number with empty holds.
# `extend` continues the last composition for that many minutes, and moves the
# end of the window with it.
.retention_batch_grid <- function(profiles, extend = 0) {
  cells <- lapply(profiles, function(profile) {
    n <- length(profile$time)
    .retention_quadratic_cells(list(
      duration = diff(profile$time),
      start = profile$fraction[-n],
      end = profile$fraction[-1L]
    ))
  })
  size <- max(lengths(lapply(cells, `[[`, "duration"))) + 1L
  pad <- function(field, fill) {
    rows <- Map(
      function(x, end) c(x[[field]], rep(end, size - length(x[[field]]))),
      cells,
      fill
    )
    matrix(unlist(rows), nrow = length(cells), byrow = TRUE)
  }
  last <- vapply(profiles, function(x) x$fraction[[length(x$fraction)]], 0)
  start <- pad("start", last)
  duration <- pad("duration", 0)
  duration[, size] <- extend
  list(
    duration = duration,
    start = start,
    end = pad("end", last),
    # Strongest solvent up to the start of each cell.
    highest = matrix(t(apply(start, 1, cummax)), nrow = length(cells)),
    first = vapply(profiles, function(x) x$fraction[[1]], numeric(1)),
    window_end = vapply(profiles, function(x) max(x$time), numeric(1)) +
      extend,
    delay = vapply(profiles, `[[`, numeric(1), "detector_delay")
  )
}

# `theta` has one row per calculation and columns ln_k0, slope and curvature.
# A peak that stays past the window has a missing time. A row outside the
# numerical range is marked instead of stopping the others.
.retention_batch <- function(grid, program, theta, hold_up, dwell) {
  n <- length(program)
  size <- ncol(grid$duration)
  node <- (.retention_quadratic_gauss$node + 1) / 2
  weight <- .retention_quadratic_gauss$weight / 2
  intercept <- theta[, 1]
  slope <- theta[, 2]
  curvature <- theta[, 3]
  # The migration rate relative to an unretained compound is 1 / k.
  rate <- function(fraction) {
    exp(slope * fraction - curvature * fraction^2 - intercept)
  }
  terms <- function(fraction) {
    e <- rate(fraction)
    list(e, e * fraction, e * fraction^2, e * (1 + e)^2)
  }
  duration <- grid$duration[program, , drop = FALSE]
  start <- grid$start[program, , drop = FALSE]
  change <- grid$end[program, , drop = FALSE] - start
  first <- grid$first[program]

  # Integrals of 1/k, fraction/k, fraction^2/k and (1 + k)^2/k^3 per cell.
  # The initial hold comes first.
  opening <- lapply(terms(first), `*`, dwell)
  totals <- rep(list(matrix(0, n, size)), 4L)
  for (i in seq_along(node)) {
    values <- terms(start + change * node[[i]])
    totals <- Map(function(x, y) x + weight[[i]] * y, totals, values)
  }
  totals <- lapply(totals, `*`, duration)

  cell <- integer(n) # zero while the crossing is in the initial hold
  before <- opening
  elapsed <- dwell
  open <- opening[[1]] < hold_up
  open[is.na(open)] <- FALSE
  for (i in seq_len(size)) {
    if (!any(open)) {
      break
    }
    reached <- open & before[[1]] + totals[[1]][, i] >= hold_up
    reached[is.na(reached)] <- FALSE
    cell[reached] <- i
    open <- open & !reached
    for (j in seq_along(before)) {
      before[[j]][open] <- before[[j]][open] + totals[[j]][open, i]
    }
    elapsed[open] <- elapsed[open] + duration[open, i]
  }

  # Solve for the share of the crossing cell. The integral increases with the
  # share, so bisect whenever a Newton step leaves the bracket.
  inside <- cell > 0L
  at <- cbind(seq_len(n), pmax(cell, 1L))
  length <- duration[at]
  base <- start[at]
  rise <- change[at]
  need <- hold_up - before[[1]]
  low <- numeric(n)
  high <- rep(1, n)
  share <- pmin(1, need / totals[[1]][at])
  share[!inside | !is.finite(share)] <- 0
  partial <- function(share) {
    sums <- rep(list(numeric(n)), 4L)
    for (i in seq_along(node)) {
      values <- terms(base + rise * share * node[[i]])
      sums <- Map(function(x, y) x + weight[[i]] * y, sums, values)
    }
    lapply(sums, function(x) x * length * share)
  }
  for (iteration in seq_len(100L)) {
    error <- partial(share)[[1]] - need
    high <- ifelse(error >= 0, pmin(high, share), high)
    low <- ifelse(error < 0, pmax(low, share), low)
    proposal <- share - error / (length * rate(base + rise * share))
    outside <- !is.finite(proposal) | proposal < low | proposal > high
    proposal[outside] <- (low + high)[outside] / 2
    moved <- abs(proposal - share)[inside]
    share[inside] <- proposal[inside]
    if (!base::length(moved) || max(moved, na.rm = TRUE) <= 1e-14) {
      break
    }
  }
  rest <- partial(share)
  adjusted <- ifelse(inside, elapsed + share * length, hold_up / rate(first))
  fraction <- ifelse(inside, base + rise * share, first)
  hold <- lapply(terms(first), `*`, adjusted)
  moments <- Map(
    function(x, y, z) ifelse(inside, x + y, z),
    before,
    rest,
    hold
  )

  time <- adjusted + hold_up + grid$delay[program]
  k <- 1 / rate(fraction)
  numerical <- !is.finite(opening[[1]]) |
    !is.finite(rowSums(totals[[1]])) |
    (!open & !(is.finite(time) & adjusted > 0 & is.finite(k)))
  time[open | numerical | time > grid$window_end[program]] <- NA_real_
  k[is.na(time)] <- NA_real_
  list(
    time = time,
    numerical = numerical,
    fraction = ifelse(is.na(time), NA_real_, fraction),
    highest = pmax(
      ifelse(inside, grid$highest[program, , drop = FALSE][at], 0),
      fraction
    ) *
      (k / k),
    mean_fraction = moments[[2]] / hold_up * (k / k),
    mean_square = moments[[3]] / hold_up * (k / k),
    # Change in minutes per unit of each coefficient and each clock constant.
    coefficients = cbind(
      ln_k0 = hold_up,
      slope = -moments[[2]],
      curvature = moments[[3]]
    ) *
      k,
    clock = cbind(
      hold_up_time = 1 + k,
      dwell_time = ifelse(inside, 1 - k * rate(first), 0) * (k / k)
    ),
    # Nominal FWHM at unit plate count.
    width = k * sqrt(8 * log(2) * hold_up * moments[[4]])
  )
}
