context("RFT / FDR inference fixes")

test_that("resels gives Worsley counts in 2D and 3D", {
  expect_equal(resels(makeImage(c(10, 10), 1), c(1, 1)), c(1, 18, 81, 0))
  expect_equal(
    resels(makeImage(c(10, 10, 10), 1), c(1, 1, 1)),
    c(1, 27, 243, 729)
  )
})

test_that("estSmooth runs on 2D and 3D masks", {
  set.seed(1)
  m3 <- makeImage(c(10, 10, 10), 1)
  es <- estSmooth(matrix(rnorm(8 * 1000), nrow = 8), m3, rdf = 6, verbose = FALSE)
  expect_length(es$fwhm, 3)
  expect_true(all(is.finite(es$fwhm)))
  m2 <- makeImage(c(10, 10), 1)
  es2 <- estSmooth(matrix(rnorm(8 * 100), nrow = 8), m2, rdf = 6, verbose = FALSE)
  expect_length(es2$fwhm, 2)
  expect_true(all(is.finite(es2$fwhm)))
  # determinant is non-negative (Cauchy-Schwarz), so no RPV is clipped
  expect_true(all(as.array(es2$RPVImg) >= 0))
})

make_stat_image <- function() {
  set.seed(2)
  arr <- array(rnorm(1000, sd = 0.3), c(10, 10, 10))
  arr[7:8, 7:8, 7:8] <- 5 # second cluster in voxel order, label 2
  arr[2:3, 2:3, 2:3] <- 6
  arr[2, 2, 2] <- 8
  as.antsImage(arr)
}

test_that("statFieldThresh FDR methods run and use consistent df", {
  timg <- make_stat_image()
  res <- resels(makeImage(c(10, 10, 10), 1), c(1, 1, 1))
  for (tt in c("pRFT", "cFDR", "pFDR")) {
    u <- statFieldThresh(timg, .05, 2, 1, c(1, 1, 1), res, c(1, 20), "T", tt)
    expect_true(is.finite(u))
    expect_true(u > 0)
  }
  # verbose = TRUE draws the progress bar without error
  expect_output(
    statFieldThresh(timg, .05, 2, 1, c(1, 1, 1), res, c(1, 20), "T", "cFDR",
      verbose = TRUE
    )
  )
  expect_error(
    statFieldThresh(timg, .05, 2, 1, c(1, 1, 1), res, c(1, 20), "T", "pFDR",
      pp = 1e-300
    ),
    "survive"
  )
})

test_that("euler Gaussian rho_0 is the normal tail probability", {
  expect_equal(euler(3, c(1, 50), "Z")[1], 1 - pnorm(3))
})

test_that("rftResults rows match centroids and zero clusters is handled", {
  timg <- make_stat_image()
  res <- resels(makeImage(c(10, 10, 10), 1), c(1, 1, 1))
  r <- rftResults(timg, res, c(1, 1, 1), c(1, 20), "T", threshType = 4, k = 2)
  cs <- r$ClusterStats
  ps <- r$PeakStats
  expect_equal(nrow(cs), 2)
  # cluster with peak 8 sits at indices 2:3 -> physical 1:2 -> centroid 1.5
  peak8 <- which(ps[, "MaxStat"] == 8)
  expect_equal(as.numeric(cs[peak8, c("xc", "yc", "zc")]), c(1.5, 1.5, 1.5))
  peak5 <- which(ps[, "MaxStat"] == 5)
  expect_equal(as.numeric(cs[peak5, c("xc", "yc", "zc")]), c(6.5, 6.5, 6.5))
  expect_equal(
    as.numeric(ps[, "Z"]),
    round(qnorm(pt(as.numeric(ps[, "MaxStat"]), 20)), 4),
    tolerance = 1e-3
  )
  expect_warning(
    r0 <- rftResults(timg, res, c(1, 1, 1), c(1, 20), "T", threshType = 100),
    "No clusters"
  )
  expect_equal(r0$LabeledClusters, 0)

  # 2D
  set.seed(3)
  a2 <- matrix(rnorm(400, sd = 0.3), 20)
  a2[3:5, 3:5] <- 6
  img2 <- as.antsImage(a2)
  res2 <- resels(makeImage(c(20, 20), 1), c(1, 1))
  r2 <- rftResults(img2, res2, c(1, 1), c(1, 20), "T", threshType = 4)
  expect_equal(nrow(r2$ClusterStats), 1)
})
