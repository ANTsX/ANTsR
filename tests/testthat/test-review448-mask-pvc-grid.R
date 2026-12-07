mc_fixture <- function() {
  a <- as.antsImage(matrix(c(1, -3, 0, 4, 5, -7, 2, 0, 9), 3))
  list(a = a, mc = mergeChannels(list(a, a * 2)))
}

test_that("maskImage binarizes each channel of a multichannel image", {
  f <- mc_fixture()
  out <- maskImage(f$mc, f$a * 0 + 1, binarize = TRUE)
  expect_equal(out@components, 2L)
  ch <- lapply(splitChannels(out), as.array)
  expected <- (as.array(f$a) != 0) * 1
  expect_equal(ch[[1]], expected, ignore_attr = TRUE)
  expect_equal(ch[[2]], expected, ignore_attr = TRUE)
})

test_that("maskImage masks a multichannel image with a partial mask", {
  f <- mc_fixture()
  m <- as.antsImage(matrix(c(1, 1, 0, 0, 1, 0, 1, 0, 1), 3))
  out <- maskImage(f$mc, m)
  ch <- lapply(splitChannels(out), as.array)
  keep <- as.array(m) == 1
  expect_equal(ch[[1]], as.array(f$a) * keep, ignore_attr = TRUE)
  expect_equal(ch[[2]], as.array(f$a) * 2 * keep, ignore_attr = TRUE)
  bin <- lapply(splitChannels(maskImage(f$mc, m, binarize = TRUE)), as.array)
  expect_equal(bin[[2]], (as.array(f$a) != 0 & keep) * 1, ignore_attr = TRUE)
})

test_that("maskImage rejects a multichannel mask", {
  f <- mc_fixture()
  expect_error(maskImage(f$a, f$mc), "single-channel")
})

test_that("partialVolumeCorrection rejects tissue images off the input grid", {
  img <- as.antsImage(array(10, c(4, 4)))
  gm <- as.antsImage(array(c(0.25, rep(1, 15)), c(4, 4)))
  wm <- img * 0
  expect_equal(as.array(partialVolumeCorrection(img, gm, wm))[1], 40)
  shifted <- antsImageClone(gm)
  antsSetOrigin(shifted, c(1, 0))
  expect_error(partialVolumeCorrection(img, shifted, wm), "img.gm is not on the same grid")
  wm2 <- antsImageClone(wm)
  antsSetSpacing(wm2, c(2, 1))
  expect_error(partialVolumeCorrection(img, gm, wm2), "img.wm is not on the same grid")
  mask <- img * 0 + 1
  antsSetDirection(mask, matrix(c(0, 1, 1, 0), 2))
  expect_error(partialVolumeCorrection(img, gm, wm, mask = mask), "mask is not on the same grid")
  expect_error(partialVolumeCorrection(img, as.array(gm), wm), "must be an antsImage")
})

test_that("partialVolumeCorrection measures grid shifts per axis in voxels", {
  # spacing c(5, 0.01): a 0.04 shift is four voxels on the second axis, but
  # far below a tolerance based on the first axis's spacing
  img <- as.antsImage(array(10, c(4, 4)), spacing = c(5, 0.01))
  gm <- as.antsImage(array(c(0.25, rep(1, 15)), c(4, 4)), spacing = c(5, 0.01))
  wm <- img * 0
  expect_equal(as.array(partialVolumeCorrection(img, gm, wm))[1], 40)
  shifted <- antsImageClone(gm)
  antsSetOrigin(shifted, c(0, 0.04))
  expect_error(partialVolumeCorrection(img, shifted, wm), "img.gm is not on the same grid")
  bigger <- as.antsImage(array(1, c(4, 5)), spacing = c(5, 0.01))
  expect_error(partialVolumeCorrection(img, gm, bigger), "img.wm is not on the same grid")
})

test_that("maskImage rejects a mask off the image grid", {
  img <- as.antsImage(matrix(1:9, 3))
  m <- img * 0 + 1
  shifted <- antsImageClone(m)
  antsSetOrigin(shifted, c(1, 0))
  expect_error(maskImage(img, shifted), "not on the same grid")
  expect_error(maskImage(img, as.antsImage(matrix(1, 3, 4))), "not on the same grid")
  f <- mc_fixture()
  expect_error(maskImage(f$mc, {
    s2 <- f$a * 0 + 1; antsSetSpacing(s2, c(1, 2)); s2
  }), "not on the same grid")
})

test_that("maskImage compares levels as numbers, not in the mask's pixel type", {
  img <- as.antsImage(matrix(c(5, 6, 7, 8), 2))
  lab <- as.antsImage(matrix(c(1, 1, 2, 0), 2), pixeltype = "unsigned char")
  expect_equal(sum(as.array(maskImage(img, lab, level = 1.4))), 0)
  expect_equal(as.array(maskImage(img, lab, level = 1)),
    matrix(c(5, 6, 0, 0), 2), ignore_attr = TRUE)
  expect_equal(as.array(maskImage(img, lab, level = c(1, 2))),
    matrix(c(5, 6, 7, 0), 2), ignore_attr = TRUE)
})

test_that("partialVolumeCorrection uses one inclusion rule for the mask", {
  img <- as.antsImage(matrix(10, 2, 2))
  gm <- img * 0 + 0.5
  wm <- img * 0 + 0.5
  mask <- as.antsImage(matrix(c(NA, -1, 0, 1), 2))
  out <- as.array(partialVolumeCorrection(img, gm, wm, mask = mask))
  expect_equal(out[4], 10 / (0.5 + 0.4 * 0.5))
  expect_equal(out[1:3], c(0, 0, 0))
})
