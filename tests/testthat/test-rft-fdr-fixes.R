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

# --- review of #491: selection and reporting agree -------------------------
res20_fix <- resels(makeImage(c(20, 20, 20), 1), c(1, 1, 1))
peak_field_fix <- function(peaks) {
  set.seed(1)
  a <- array(rnorm(20^3, sd = 0.5), dim = c(20, 20, 20))
  for (p in peaks) a[p[1], p[2], p[3]] <- p[4]
  a
}

test_that("rftResults reports the peak FDR values the pFDR threshold used", {
  z <- as.antsImage(peak_field_fix(list(
    c(5, 5, 5, 6), c(15, 15, 15, 4.5), c(5, 15, 5, 3.2)
  )))
  u <- statFieldThresh(z, .05, 1, 1, c(1, 1, 1), res20_fix, c(1, 1), "Z", "pFDR")
  expect_equal(as.numeric(u), 4.5, tolerance = 1e-6)
  r <- rftResults(z, res20_fix, c(1, 1, 1), c(1, 1), "Z", threshType = "pFDR")
  ps <- r$PeakStats
  # every reported peak passed, so its adjusted value is at most 0.05
  expect_true(all(ps[, "Pfdr"] <= 0.05))
  # and equals BH over all peaks above the primary height (6, 4.5, 3.2)
  primary <- qnorm(0.001, lower.tail = FALSE)
  Eu <- rftPval(3, 1, 0, primary, 1, res20_fix, c(1, 1), "Z")$Ec
  q <- p.adjust(pmin(sapply(c(6, 4.5, 3.2), function(h) {
    rftPval(3, 1, 0, h, 1, res20_fix, c(1, 1), "Z")$Ec
  }) / Eu, 1), "BH")
  expect_equal(unname(ps[ps[, "MaxStat"] == 4.5, "Pfdr"]), round(q[2], 4))
})

test_that("non-finite voxels are never reported as peaks or cluster voxels", {
  a <- peak_field_fix(list(c(15, 15, 15, 4.5)))
  a[3, 3, 3] <- Inf
  a[3, 3, 4] <- 5 # finite voxel next to the Inf one
  a[10, 10, 10] <- NaN
  z <- as.antsImage(a)
  u <- statFieldThresh(z, .05, 1, 1, c(1, 1, 1), res20_fix, c(1, 1), "Z", "pFDR")
  expect_equal(as.numeric(u), 4.5, tolerance = 1e-6)
  r <- rftResults(z, res20_fix, c(1, 1, 1), c(1, 1), "Z", threshType = "pFDR")
  expect_true(all(is.finite(r$PeakStats[, "MaxStat"])))
  expect_equal(sort(unname(r$PeakStats[, "MaxStat"])), c(4.5, 5))
  expect_true(all(r$PeakStats[, "Pfdr"] <= 0.05))
  # the cluster next to the Inf voxel has one (finite) voxel
  expect_equal(unname(r$ClusterStats[, "Voxels"]), c(1, 1))
  expect_equal(as.array(r$ClusterImage)[3, 3, 3], 0)
  # cluster FDR extents skip the infinite voxel as well
  b <- array(0.1, dim = c(20, 20, 20))
  b[3:7, 3:7, 3:7] <- 5
  b[8, 5, 5] <- Inf # touches the cube
  zc <- as.antsImage(b)
  rc <- rftResults(zc, res20_fix, c(1, 1, 1), c(1, 1), "Z", threshType = "cFDR")
  expect_equal(unname(rc$ClusterStats[, "Voxels"]), 125)
})

test_that("cluster FDR selects and reports with the same extent model", {
  arr <- array(0.1, dim = c(20, 20, 20))
  arr[3:7, 3:7, 3:7] <- 5
  arr[15:16, 15, 15] <- 5
  z <- as.antsImage(arr)
  for (rpv in list(NULL, makeImage(c(20, 20, 20), 0.5), {
    r <- makeImage(c(20, 20, 20), 1)
    r[z > 4] <- 0.001
    r
  })) {
    u <- tryCatch(
      statFieldThresh(z, .05, 1, 1, c(1, 1, 1), res20_fix, c(1, 1), "Z", "cFDR",
        RPVImg = rpv
      ),
      error = function(e) NULL
    )
    if (is.null(u)) {
      # nothing passes: rftResults agrees instead of keeping clusters
      expect_error(
        rftResults(z, res20_fix, c(1, 1, 1), c(1, 1), "Z",
          threshType = "cFDR", RPVImg = rpv
        ),
        "FDR threshold"
      )
    } else {
      r <- rftResults(z, res20_fix, c(1, 1, 1), c(1, 1), "Z",
        threshType = "cFDR", RPVImg = rpv
      )
      expect_true(all(r$ClusterStats[, "Pfdr"] <= 0.05))
    }
  }
  # the cluster FDR column is adjusted over all clusters at the height,
  # before small clusters are dropped
  r1 <- rftResults(z, res20_fix, c(1, 1, 1), c(1, 1), "Z", threshType = 4, k = 1)
  r2 <- rftResults(z, res20_fix, c(1, 1, 1), c(1, 1), "Z", threshType = 4, k = 10)
  expect_equal(nrow(r2$ClusterStats), 1)
  expect_equal(unname(r2$ClusterStats[1, "Pfdr"]),
    unname(r1$ClusterStats[r1$ClusterStats[, "Voxels"] == 125, "Pfdr"]))
})

test_that("estSmooth gives a finite, scale-free FWHM for a single image", {
  set.seed(2)
  for (dims in list(c(64, 64), c(32, 32, 32))) {
    img <- smoothImage(as.antsImage(array(rnorm(prod(dims)), dims)), 2)
    m <- img * 0 + 1
    s1 <- estSmooth(img, m, verbose = FALSE)
    s2 <- estSmooth(img * 10, m, verbose = FALSE)
    expect_true(all(is.finite(s1$fwhm)))
    expect_equal(s1$fwhm, s2$fwhm)
    # Gaussian kernel sigma = 2 has FWHM sqrt(8 log 2) * 2 = 4.71
    expect_true(all(abs(s1$fwhm - sqrt(8 * log(2)) * 2) < 1))
    # a global estimate: one positive RPV value inside the mask (the first
    # row/column/slice has no backward neighbour and is excluded)
    v <- as.array(s1$RPVImg)
    expect_equal(length(unique(round(v[v > 0], 10))), 1)
  }
})

test_that("peak Pfdr is located per cluster, not matched by height", {
  res <- resels(makeImage(c(12, 12, 12), 1), c(1, 1, 1))
  a <- array(0, c(12, 12, 12))
  a[3, 3, 3] <- 6
  a[4, 4, 4] <- 4.5 # diagonal neighbour of the 6 peak: not a peak
  a[9, 9, 9] <- 4.5
  r <- rftResults(as.antsImage(a), res, c(1, 1, 1), c(1, 20), "T",
    threshType = 4
  )
  # two peaks, two clusters (diagonal contact joins, as for peaks)
  expect_equal(nrow(r$PeakStats), 2)
  expect_equal(unname(r$ClusterStats[, "Voxels"]), c(2, 1))
  expect_equal(unname(r$PeakStats[, "MaxStat"]), c(6, 4.5))
  expect_false(anyNA(r$PeakStats[, "Pfdr"]))
})

test_that("cFDR with a nonuniform RPV image: no voxel cutoff, grid check", {
  res <- resels(makeImage(c(12, 12, 12), 1), c(1, 1, 1))
  a <- array(0, c(12, 12, 12))
  a[2:6, 2:6, 2:6] <- 4 # 125 voxels, few resels
  a[10, 10, 9:10] <- 4 # 2 voxels, many resels
  x <- as.antsImage(a)
  rpv <- array(1e-4, c(12, 12, 12))
  rpv[9:11, 9:11, 8:11] <- 50
  R <- as.antsImage(rpv)
  u <- statFieldThresh(x, .05, 1, 1, c(1, 1, 1), res, c(1, 20), "T", "cFDR",
    RPVImg = R
  )
  expect_null(attr(u, "k", exact = TRUE))
  expect_true(is.finite(attr(u, "extentResels")))
  r <- rftResults(x, res, c(1, 1, 1), c(1, 20), "T",
    RPVImg = R, threshType = "cFDR"
  )
  expect_equal(unname(r$ClusterStats[, "Voxels"]), 2)
  # without an RPV image the voxel cutoff is still given
  u0 <- statFieldThresh(x, .05, 1, 1, c(1, 1, 1), res, c(1, 20), "T", "cFDR")
  expect_equal(attr(u0, "k"), 2) # both pass: 2 voxels = 2 resels
  # an RPV image off the grid of x is refused
  Rs <- antsImageClone(R)
  antsSetOrigin(Rs, c(1, 0, 0))
  expect_error(
    rftResults(x, res, c(1, 1, 1), c(1, 20), "T",
      RPVImg = Rs, threshType = "cFDR"
    ),
    "same grid"
  )
})

test_that("non-finite voxels stay out of clusters at any cutoff", {
  set.seed(3)
  res <- resels(makeImage(c(12, 12, 12), 1), c(1, 1, 1))
  a <- array(rnorm(1728), c(12, 12, 12))
  a[3, 3, 3] <- Inf
  a[5, 5, 5] <- NaN
  r <- rftResults(as.antsImage(a), res, c(1, 1, 1), c(1, 20), "T",
    threshType = -8
  )
  # one full-field cluster of the finite voxels, with a centroid
  expect_equal(unname(r$ClusterStats[, "Voxels"]), 1726)
  expect_true(all(is.finite(r$ClusterStats[, c("xc", "yc", "zc")])))
  expect_equal(unname(r$PeakStats[, "MaxStat"]), round(max(a[is.finite(a)]), 4))
})

test_that("getCentroids keeps every label when there is no background", {
  img <- as.antsImage(array(rep(1:2, each = 8), c(4, 4)))
  expect_equal(nrow(getCentroids(img)), 2)
})

test_that("estSmooth RPVImg is on the mask's grid and usable by rftResults", {
  set.seed(4)
  mask <- makeImage(c(10, 10, 10), 1, pixeltype = "unsigned int")
  antsSetOrigin(mask, c(10, -3, 4))
  antsSetSpacing(mask, c(2, 2, 3))
  es <- estSmooth(matrix(rnorm(8 * 1000), nrow = 8), mask,
    rdf = 6, verbose = FALSE
  )
  expect_equal(antsGetOrigin(es$RPVImg), c(10, -3, 4))
  expect_equal(antsGetSpacing(es$RPVImg), c(2, 2, 3))
  expect_equal(es$RPVImg@pixeltype, "float")
  a <- array(0, c(10, 10, 10))
  a[3:5, 3:5, 3:5] <- 5
  x <- as.antsImage(a, reference = antsImageClone(mask, "float"))
  res <- resels(mask, es$fwhm)
  expect_no_error(
    rftResults(x, res, es$fwhm, c(1, 20), "T",
      RPVImg = es$RPVImg, threshType = 4
    )
  )
})

test_that("RFT cutoffs do not overshoot the requested alpha", {
  timg <- make_stat_image()
  res <- resels(makeImage(c(10, 10, 10), 1), c(1, 1, 1))
  for (tt in c("pRFT", "cRFT")) {
    u <- statFieldThresh(timg, .05, 2, 1, c(1, 1, 1), res, c(1, 20), "T", tt)
    k <- if (tt == "cRFT") 2 else 0
    a <- function(h) {
      rftPval(D = 3, c = 1, k = k, u = h, n = 1, resels = res,
        df = c(1, 20), fieldType = "T")$Pcor
    }
    expect_lte(a(u), .05)
    expect_gt(a(u - 1e-6), .05 - 1e-4) # and is (nearly) the lowest such u
  }
})

test_that("RFT cutoff search ends when every height passes", {
  m <- array(0, c(20, 20))
  g <- expand.grid(1:20, 1:20)
  r <- sqrt((g[, 1] - 10.5)^2 + (g[, 2] - 10.5)^2)
  m[r > 5 & r < 8] <- 1 # a ring: Euler characteristic 0
  res <- resels(as.antsImage(m), c(500, 500))
  hs <- seq(-20, 10, by = .25)
  expect_lt(max(sapply(hs, function(h) {
    rftPval(2, 1, 0, h, 1, res, c(1, 20), "T")$Pcor
  })), .05)
  set.seed(5)
  x <- as.antsImage(array(rnorm(400), c(20, 20)) * m)
  expect_warning(
    u <- statFieldThresh(x, .05, 1, 1, c(500, 500), res, c(1, 20), "T", "pRFT"),
    "No crossing found"
  )
  expect_equal(u, min(as.array(x)))
})

test_that("RFT cutoff search finds a narrow crossing in a wide value range", {
  m <- array(0, c(20, 20))
  g <- expand.grid(1:20, 1:20)
  r <- sqrt((g[, 1] - 10.5)^2 + (g[, 2] - 10.5)^2)
  m[r > 5 & r < 8] <- 1
  res <- resels(as.antsImage(m), c(260, 260))
  pc <- function(h) rftPval(2, 1, 0, h, 1, res, c(1, 20), "T")$Pcor
  # nonmonotone: above .05 only for heights within about 0.26 of 0
  expect_gt(pc(0), .05)
  expect_lt(pc(-1), .05)
  expect_lt(pc(1), .05)
  a <- array(0, c(20, 20)) * m
  a[m == 1][1:2] <- c(-10.5, 100)
  x <- as.antsImage(a)
  u <- expect_silent(
    statFieldThresh(x, .05, 1, 1, c(260, 260), res, c(1, 20), "T", "pRFT")
  )
  expect_lte(pc(u), .05)
  expect_gt(u, 0)
  expect_lt(u, .5)
})
