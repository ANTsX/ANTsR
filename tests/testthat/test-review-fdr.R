context("topological FDR thresholds (statFieldThresh / rftResults)")

# Gaussian field with nothing above the primary height except a few peaks
make_peak_field <- function(peaks = list(c(10, 10, 10, 4.5))) {
  set.seed(1)
  arr <- array(rnorm(20^3, sd = 0.5), dim = c(20, 20, 20))
  for (p in peaks) {
    arr[p[1], p[2], p[3]] <- p[4]
  }
  as.antsImage(arr)
}
res20 <- resels(makeImage(c(20, 20, 20), 1), c(1, 1, 1))

test_that("peak FDR never returns a height below the primary threshold", {
  z <- make_peak_field()
  primary <- qnorm(0.001, lower.tail = FALSE)
  u <- statFieldThresh(z, .05, 1, 1, c(1, 1, 1), res20, c(1, 1), "Z", "pFDR",
    pp = 0.001
  )
  expect_gte(u, primary)
  # the threshold is the observed height of the passing peak
  expect_equal(u, 4.5, tolerance = 1e-6)
})

test_that("peak FDR uses BH on conditional peak p-values, inclusive", {
  z <- make_peak_field(list(
    c(5, 5, 5, 6), c(15, 15, 15, 4.5), c(5, 15, 5, 3.2)
  ))
  primary <- qnorm(0.001, lower.tail = FALSE)
  Eu <- rftPval(3, 1, 0, primary, 1, res20, c(1, 1), "Z")$Ec
  peaks <- c(6, 4.5, 3.2)
  ps <- sapply(peaks, function(h) rftPval(3, 1, 0, h, 1, res20, c(1, 1), "Z")$Ec) / Eu
  pass <- which(sort(ps) <= seq_along(ps) / 3 * .05)
  expected <- if (length(pass)) peaks[order(ps)][max(pass)] else NA
  u <- tryCatch(
    statFieldThresh(z, .05, 1, 1, c(1, 1, 1), res20, c(1, 1), "Z", "pFDR"),
    error = function(e) NA
  )
  expect_equal(as.numeric(u), expected, tolerance = 1e-6)
  # a peak below the primary height is never a candidate
  expect_false(isTRUE(u < primary))
})

test_that("cluster FDR keeps the primary height and returns an extent", {
  arr <- array(0.1, dim = c(20, 20, 20))
  arr[3:7, 3:7, 3:7] <- 5 # 125-voxel cluster
  arr[15, 15, 15] <- 5 # single voxel
  z <- as.antsImage(arr)
  u <- statFieldThresh(z, .05, 1, 1, c(1, 1, 1), res20, c(1, 1), "Z", "cFDR")
  expect_equal(as.numeric(u), qnorm(0.001, lower.tail = FALSE))
  k <- attr(u, "k")
  expect_true(is.numeric(k) && k >= 1)
  expect_true(k <= 125)
  # rftResults drops clusters below the FDR extent
  out <- rftResults(z, res20, c(1, 1, 1), c(1, 1), "Z", threshType = "cFDR")
  expect_true(all(out$ClusterStats[, "Voxels"] >= k))
  expect_equal(as.numeric(out$threshold), as.numeric(u))
})

test_that("rftResults peak Z stays finite for strong peaks", {
  z <- make_peak_field(list(c(10, 10, 10, 10)))
  out <- rftResults(z, res20, c(1, 1, 1), c(1, 1), "Z", threshType = 3)
  expect_true(all(is.finite(out$PeakStats[, "Z"])))
  expect_equal(max(out$PeakStats[, "Z"]), 10, tolerance = 1e-3)
  # T field: the comparable Z matches the upper-tail conversion
  tout <- rftResults(z, res20, c(1, 1, 1), c(1, 20), "T", threshType = 3)
  expect_equal(
    max(tout$PeakStats[, "Z"]),
    round(qnorm(pt(10, 20, lower.tail = FALSE), lower.tail = FALSE), 4)
  )
  expect_true(all(is.finite(tout$PeakStats[, "Z"])))
})

test_that("local maxima: a single voxel peak counts once", {
  lm <- ANTsR:::.int_localMaxima
  a <- matrix(0, 7, 7)
  a[4, 4] <- 4.2
  expect_equal(lm(a, 3), 4.2)
  # a strictly greater neighbour removes it; ties with no greater
  # neighbour keep the whole plateau as one peak
  a[4, 5] <- 5
  expect_equal(lm(a, 3), 5)
  # below the height: not a candidate
  expect_length(lm(a, 6), 0)
})

test_that("local maxima: a connected flat plateau counts as one peak", {
  lm <- ANTsR:::.int_localMaxima
  a <- matrix(0, 9, 9)
  a[4:6, 4:6] <- 4.2
  expect_equal(lm(a, 3), 4.2)
  # diagonal contact joins plateaus (full connectivity)
  b <- matrix(0, 9, 9)
  b[2:3, 2:3] <- 4.2
  b[4, 4] <- 4.2
  expect_equal(lm(b, 3), 4.2)
  # two separate plateaus are two peaks
  b[8, 8] <- 4.2
  expect_equal(sort(lm(b, 3)), c(4.2, 4.2))
  # a plateau touching a strictly greater voxel is not a peak
  a[7, 6] <- 4.5
  expect_equal(lm(a, 3), 4.5)
  # a 3D plateau with a lower ridge still counts once
  z <- array(0, c(7, 7, 7))
  z[3:5, 3:5, 3:5] <- 4
  z[2, 4, 4] <- 3.5
  expect_equal(lm(z, 3), 4)
})

test_that("local maxima: non-finite voxels are treated as absent", {
  lm <- ANTsR:::.int_localMaxima
  for (bad in c(NA, NaN, Inf, -Inf)) {
    a <- matrix(0, 7, 7)
    a[4, 4] <- 4.2
    a[4, 5] <- bad
    # a non-finite neighbour neither blocks the finite peak nor is a peak
    expect_equal(lm(a, 3), 4.2)
    # an image whose only high voxel is non-finite has no peaks
    b <- matrix(0, 7, 7)
    b[4, 4] <- bad
    expect_length(lm(b, 3), 0)
  }
  # a non-finite voxel does not join plateaus on either side of it
  c1 <- matrix(0, 7, 7)
  c1[4, 2:3] <- 4.2
  c1[4, 4] <- NA
  c1[4, 5:6] <- 4.2
  expect_equal(lm(c1, 3), c(4.2, 4.2))
})

test_that("peak FDR is unchanged when a peak becomes a flat plateau", {
  # single peak at 4.2 versus the same peak expanded into a flat 3 x 3
  # plateau: same threshold
  mk <- function(plateau) {
    set.seed(1)
    arr <- array(rnorm(20^3, sd = 0.5), dim = c(20, 20, 20))
    if (plateau) arr[9:11, 9:11, 10] <- 4.2 else arr[10, 10, 10] <- 4.2
    as.antsImage(arr)
  }
  u1 <- statFieldThresh(mk(FALSE), .05, 1, 1, c(1, 1, 1), res20, c(1, 1), "Z", "pFDR")
  u9 <- statFieldThresh(mk(TRUE), .05, 1, 1, c(1, 1, 1), res20, c(1, 1), "Z", "pFDR")
  expect_equal(u1, 4.2, tolerance = 1e-6)
  expect_equal(u9, u1)

  # a weak plateau must count as one peak, not nine: with nine it would
  # inflate the BH denominator and leave zero discoveries
  arr <- array(0, c(20, 20, 20))
  arr[5, 5, 5] <- 4.2
  arr[14:16, 14:16, 14] <- 3.2
  u <- statFieldThresh(as.antsImage(arr), .1, 1, 1, c(1, 1, 1), res20,
    c(1, 1), "Z", "pFDR")
  expect_equal(u, 4.2, tolerance = 1e-6)
  arr1 <- arr
  arr1[14:16, 14:16, 14] <- 0
  arr1[15, 15, 14] <- 3.2
  expect_equal(
    statFieldThresh(as.antsImage(arr1), .1, 1, 1, c(1, 1, 1), res20,
      c(1, 1), "Z", "pFDR"),
    u
  )

  # the other direction: duplicating the stronger peak must not create
  # discoveries (nine copies of its p-value used to pass BH at 0.05)
  two <- function(plateau) {
    arr <- array(0, c(20, 20, 20))
    if (plateau) arr[4:6, 4:6, 5] <- 4.2 else arr[5, 5, 5] <- 4.2
    arr[15, 15, 14] <- 3.2
    as.antsImage(arr)
  }
  for (plateau in c(FALSE, TRUE)) {
    expect_error(
      statFieldThresh(two(plateau), .05, 1, 1, c(1, 1, 1), res20,
        c(1, 1), "Z", "pFDR"),
      "No voxels survive FDR threshold"
    )
  }
})

test_that("peak FDR ignores non-finite voxels", {
  arr <- array(0, c(20, 20, 20))
  arr[5, 5, 5] <- 4.2
  arr[5, 5, 6] <- NaN
  arr[12, 12, 12] <- Inf
  u <- statFieldThresh(as.antsImage(arr), .05, 1, 1, c(1, 1, 1), res20,
    c(1, 1), "Z", "pFDR")
  expect_equal(u, 4.2, tolerance = 1e-6)
})
