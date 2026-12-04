test_that("masked patches are centered on the masked voxel", {
  for (ps in c(3, 4, 5, 9)) {
    img <- makeImage(c(12, 12), 0)
    img[6, 6] <- 1
    mask <- makeImage(c(12, 12), 0, pixeltype = "unsigned char")
    mask[6, 6] <- 1
    center <- (ps - 1) %/% 2 + 1
    for (n in list(1, "all")) {
      p <- extractImagePatches(img, c(ps, ps), n, maskImage = mask,
        randomize = FALSE)
      expect_length(p, 1)
      expect_equal(which(p[[1]] == 1, arr.ind = TRUE)[1, ],
        c(row = center, col = center), ignore_attr = TRUE)
      xy <- extractImagePatchCoordinates(img, c(ps, ps), n, maskImage = mask,
        randomize = FALSE, physicalCoordinates = FALSE,
        cornerCoordinates = FALSE)
      expect_equal(as.numeric(xy[1, ]), c(6, 6))
    }
    # the same centre as cropImageFromCenterPoint()
    crop <- cropImageFromCenterPoint(img,
      antsTransformIndexToPhysicalPoint(img, c(6, 6)), c(ps, ps))
    expect_equal(as.array(crop), p[[1]], ignore_attr = TRUE)
    # and reconstruction puts the patch back in place
    rec <- reconstructImageFromPatches(p, mask, domainImageIsMask = TRUE)
    expect_equal(as.array(rec)[6, 6], 1)
  }
})

test_that("masked reconstruction keeps fractional values", {
  img <- as.antsImage(matrix((1:16) / 16, 4))
  mask <- img * 0 + 1
  mask <- antsImageClone(mask, "unsigned char")
  p <- extractImagePatches(img, c(1, 1), "all", maskImage = mask)
  rec <- reconstructImageFromPatches(p, mask, domainImageIsMask = TRUE)
  expect_equal(rec@pixeltype, "float")
  expect_equal(as.array(rec), as.array(img), tolerance = 1e-6)
  dmask <- antsImageClone(mask, "double")
  expect_equal(
    reconstructImageFromPatches(p, dmask, domainImageIsMask = TRUE)@pixeltype,
    "double")
})

test_that("an empty mask reconstructs to zeros for list and array patches", {
  img <- as.antsImage(matrix((1:16) / 16, 4))
  mask <- antsImageClone(img * 0, "unsigned char")
  for (asArray in c(FALSE, TRUE)) {
    p <- extractImagePatches(img, c(2, 2), "all", maskImage = mask,
      returnAsArray = asArray)
    rec <- reconstructImageFromPatches(p, mask, domainImageIsMask = TRUE)
    expect_equal(dim(rec), c(4L, 4L))
    expect_true(all(as.array(rec) == 0))
  }
  expect_error(reconstructImageFromPatches(list(), img), "empty")
})

test_that("partialVolumeCorrection recycles scalar tissue fractions", {
  expect_equal(partialVolumeCorrection(c(10, 20), 0.1, 0.1), c(10, 20))
  expect_equal(partialVolumeCorrection(c(10, 20), 0.5, 0.5),
    c(10, 20) / 0.7)
  expect_error(partialVolumeCorrection(1:4, c(0.5, 0.5, 0.5), 0.5),
    "same length")
})

test_that("default point inversion needs a displacement field", {
  tx <- createAntsrTransform("AffineTransform", dimension = 2,
    translation = c(2, 0))
  fmat <- tempfile(fileext = ".mat")
  ftxt <- tempfile(fileext = ".txt")
  writeAntsrTransform(tx, fmat)
  writeAntsrTransform(tx, ftxt)
  pts <- data.frame(x = 1, y = 0)
  fwd <- antsApplyTransformsToPoints(2, pts, c(fmat, ftxt),
    whichtoinvert = c(FALSE, FALSE))
  expect_equal(fwd$x, 5)
  expect_equal(antsApplyTransformsToPoints(2, pts, c(fmat, ftxt))$x, 5)
  # a (.mat, field) pair still inverts the matrix by default
  field <- tempfile(fileext = ".nii.gz")
  antsImageWrite(mergeChannels(list(makeImage(c(20, 20), 0),
    makeImage(c(20, 20), 0))), field)
  expect_equal(antsApplyTransformsToPoints(2, pts, c(fmat, field))$x, -1)
  unlink(c(fmat, ftxt, field))
})

test_that("cropImageFromCenterPoint keeps double precision", {
  img <- makeImage(c(5, 5), 16777217, pixeltype = "double")
  crop <- cropImageFromCenterPoint(img, c(2, 2), c(3, 3))
  expect_equal(crop@pixeltype, "double")
  expect_true(all(as.array(crop) == 16777217))
})

test_that("matrixToImages keeps fractional values with an integer mask", {
  mask <- makeImage(c(4, 4), 1, pixeltype = "unsigned char")
  imgs <- matrixToImages(matrix(c(0.25, 0.75), 2, 16), mask)
  expect_equal(imgs[[1]]@pixeltype, "float")
  expect_true(all(as.array(imgs[[1]]) == 0.25))
  expect_true(all(as.array(imgs[[2]]) == 0.75))
})

test_that("rfSegmentation probabilities survive an unsigned char mask", {
  skip_if_not_installed("randomForest")
  set.seed(1)
  img <- resampleImage(ri(1), c(32, 32), 1, 0)
  mask <- antsImageClone(getMask(img), "unsigned char")
  seg <- kmeansSegmentation(img, 3, mask)$segmentation
  fmat <- t(antsrimpute(getNeighborhoodInMask(img, mask, c(1, 1))))
  rf <- rfSegmentation(fmat, mask, seg, ntrees = 20)
  probs <- sapply(rf$probabilityimages, function(p) p[mask == 1])
  expect_true(any(probs > 0 & probs < 1))
  expect_equal(rowSums(probs), rep(1, nrow(probs)), tolerance = 1e-6)
})

test_that("getNeighborhoodInMask uses the same voxels whatever the mask type", {
  img <- resampleImage(ri(1), c(32, 32), 1, 0)
  mask <- getMask(img)
  ref <- getNeighborhoodInMask(img, mask, c(1, 1))
  for (pt in c("unsigned char", "unsigned int", "double")) {
    expect_equal(getNeighborhoodInMask(img, antsImageClone(mask, pt), c(1, 1)),
      ref, info = pt)
  }
})

test_that("integer images are cropped and resampled correctly", {
  for (pt in c("unsigned char", "unsigned int", "float")) {
    img <- makeImage(c(8, 8), 6, pixeltype = pt)
    for (k in 1:5) {
      crop <- cropImageFromCenterPoint(img, c(3, 3), c(3, 3))
      expect_true(all(as.array(crop) == 6), info = pt)
    }
    small <- makeImage(c(3, 3), 0, pixeltype = pt)
    for (k in 1:5) {
      expect_true(all(as.array(resampleImageToTarget(img, small)) == 6),
        info = pt)
    }
  }
})

test_that("unsigned int labels above 2^24 keep their exact value", {
  big <- 16777217
  mask <- makeImage(c(4, 4), 1, pixeltype = "unsigned int")
  imgs <- matrixToImages(matrix(big, 1, 16), mask)
  expect_equal(imgs[[1]]@pixeltype, "double")
  expect_true(all(as.array(imgs[[1]]) == big))
  img <- makeImage(c(4, 4), big, pixeltype = "unsigned int")
  p <- extractImagePatches(img, c(1, 1), "all", maskImage = mask)
  rec <- reconstructImageFromPatches(p, mask, domainImageIsMask = TRUE)
  expect_equal(rec@pixeltype, "double")
  expect_true(all(as.array(rec) == big))
  crop <- cropImageFromCenterPoint(img, c(1, 1), c(3, 3))
  expect_true(all(as.array(crop) == big))
})

test_that("fractional mask voxels are kept for integer images", {
  mask <- makeImage(c(5, 5), 0)
  mask[3, 3] <- 0.75
  for (pt in c("unsigned char", "unsigned int", "float", "double")) {
    img <- makeImage(c(5, 5), 2, pixeltype = pt)
    nb <- getNeighborhoodInMask(img, mask, c(1, 1))
    expect_equal(dim(nb), c(9L, 1L), info = pt)
    # the centre voxel; neighbours outside the mask are NA by default
    expect_equal(nb[5, 1], 2, info = pt)
  }
})

test_that("an empty mask keeps the channels of multi-channel patches", {
  ch <- as.antsImage(matrix((1:16) / 16, 4))
  img <- mergeChannels(list(ch, ch))
  mask <- antsImageClone(ch * 0, "unsigned char")
  recs <- lapply(c(FALSE, TRUE), function(asArray) {
    p <- extractImagePatches(img, c(2, 2), "all", maskImage = mask,
      returnAsArray = asArray)
    reconstructImageFromPatches(p, mask, domainImageIsMask = TRUE)
  })
  for (rec in recs) {
    expect_equal(rec@components, 2L)
    expect_equal(dim(rec), c(4L, 4L))
    expect_true(all(as.array(rec) == 0))
  }
})

test_that("values above 2^24 are kept whatever the mask's pixel type", {
  big <- 16777217
  img <- as.antsImage(matrix(big, 4, 4), pixeltype = "double")
  for (pt in c("unsigned char", "unsigned int", "float", "double")) {
    mask <- makeImage(c(4, 4), 1, pixeltype = pt)
    imgs <- matrixToImages(matrix(c(big, 0.25), 2, 16), mask)
    expect_equal(imgs[[1]]@pixeltype, "double", info = pt)
    expect_true(all(as.array(imgs[[1]]) == big), info = pt)
    # a row of small values stays float (unless the mask needs double)
    expect_true(all(as.array(imgs[[2]]) == 0.25), info = pt)
    for (asArray in c(FALSE, TRUE)) {
      p <- extractImagePatches(img, c(1, 1), "all", maskImage = mask,
        returnAsArray = asArray)
      rec <- reconstructImageFromPatches(p, mask, domainImageIsMask = TRUE)
      expect_equal(rec@pixeltype, "double", info = pt)
      expect_true(all(as.array(rec) == big), info = pt)
    }
  }
  small <- matrixToImages(matrix(0.25, 1, 16),
    makeImage(c(4, 4), 1, pixeltype = "unsigned char"))
  expect_equal(small[[1]]@pixeltype, "float")
})

test_that("3-D unsigned int images can be transformed and read", {
  img <- makeImage(c(6, 6, 6), 7, pixeltype = "unsigned int")
  idfile <- tempfile(fileext = ".mat")
  writeAntsrTransform(createAntsrTransform("AffineTransform", dimension = 3),
    idfile)
  out <- antsApplyTransforms(img, img, idfile)
  expect_equal(out@components, 1L)
  expect_equal(out@pixeltype, "unsigned int")
  expect_true(all(as.array(out) == 7))
  out2 <- resampleImageToTarget(img, img)
  expect_equal(out2@components, 1L)
  expect_true(all(as.array(out2) == 7))
  # the clone itself (the ANTsRCore defect)
  cl <- antsImageClone(antsImageClone(img, "double"), "unsigned int")
  expect_equal(cl@components, 1L)
  expect_true(all(as.array(cl) == 7))
  unlink(idfile)
})

test_that("maskImage sets NA outside the mask to 0 for several levels", {
  img <- as.antsImage(matrix(c(NA, 2, 3, 4), 2))
  lab <- as.antsImage(matrix(c(0, 1, 2, 3), 2))
  for (lev in list(1, c(1, 2))) {
    for (b in c(FALSE, TRUE)) {
      out <- as.array(maskImage(img, lab, lev, binarize = b))
      expect_equal(out[1, 1], 0, info = paste(length(lev), b))
      expect_equal(out[2, 1], if (b) 1 else 2, info = paste(length(lev), b))
      expect_equal(out[2, 2], 0, info = paste(length(lev), b))
    }
  }
  out <- as.array(maskImage(img, lab, c(1, 2)))
  expect_equal(out[1, 2], 3)
})

test_that("'all' patch extraction treats NA mask voxels as unmasked", {
  img <- as.antsImage(matrix(as.numeric(1:25), 5))
  m <- matrix(0, 5, 5)
  m[3, 3] <- 1
  m[2, 2] <- NA
  mask <- as.antsImage(m)
  one <- extractImagePatches(img, c(3, 3), 1, maskImage = mask,
    randomize = FALSE)
  all <- extractImagePatches(img, c(3, 3), "all", maskImage = mask)
  expect_length(all, 1)
  expect_equal(all[[1]], one[[1]])
  xy <- extractImagePatchCoordinates(img, c(3, 3), "all", maskImage = mask,
    physicalCoordinates = FALSE)
  expect_false(anyNA(xy))
  rec <- reconstructImageFromPatches(all, mask, domainImageIsMask = TRUE)
  expect_equal(as.array(rec)[3, 3], 13)
})

test_that("reconstructImageFromPatches rejects list patches of different shapes", {
  img <- makeImage(c(4, 4, 4), 1:64)
  # one 2 x 2 x 2 patch and one 1 x 1 x 1 patch: the small one used to be
  # recycled across all eight voxels
  patches <- list(array(1, c(2, 2, 2)), array(5, c(1, 1, 1)))
  expect_error(
    reconstructImageFromPatches(patches, img, strideLength = c(2, 2, 4)),
    "patches\\[\\[2\\]\\] has dimensions 1 x 1 x 1"
  )
  # a wrong shape with the same number of values is caught too
  patches <- list(array(1, c(2, 2, 2)), array(5, c(4, 2, 1)))
  expect_error(
    reconstructImageFromPatches(patches, img, strideLength = c(2, 2, 4)),
    "All patches must have the same dimensions"
  )
})

test_that("antsApplyTransforms passes extra options for in-memory images", {
  fixed <- makeImage(c(10, 10), 1)
  moving <- makeImage(c(10, 10), 1)
  tx <- createAntsrTransform(type = "AffineTransform", dimension = 2,
    translation = c(5, 0))
  txfile <- tempfile(fileext = ".mat")
  on.exit(unlink(txfile))
  writeAntsrTransform(tx, txfile)
  out <- antsApplyTransforms(fixed, moving, txfile, `default-value` = 9)
  # voxels that map outside the moving image get the default value
  expect_true(any(as.array(out) == 9))
  expect_true(any(as.array(out) == 1))
})

test_that("fractional strides are rejected for extraction and reconstruction", {
  img <- makeImage(c(6, 6, 6), 1:216)
  # extraction truncated the fractional corners per axis, reconstruction in
  # the linear index, so the round trip put values in the wrong voxels
  expect_error(
    extractImagePatches(img, c(1, 1, 1), maxNumberOfPatches = "all",
      strideLength = 1.5),
    "positive integers"
  )
  expect_error(
    extractImagePatchCoordinates(img, c(1, 1, 1), maxNumberOfPatches = "all",
      strideLength = c(1, 1.5, 1)),
    "positive integers"
  )
  patches <- extractImagePatches(img, c(1, 1, 1), maxNumberOfPatches = "all",
    strideLength = 2)
  expect_error(
    reconstructImageFromPatches(patches, img, strideLength = 1.5),
    "positive integers"
  )
  # whole-number doubles are still integers
  expect_equal(
    as.array(reconstructImageFromPatches(patches, img, strideLength = 2.0)),
    as.array(reconstructImageFromPatches(patches, img, strideLength = 2L))
  )
})

test_that("an empty patch list with a mask that has patches is an error", {
  img <- as.antsImage(matrix((1:16) / 16, 4))
  empty <- antsImageClone(img * 0, "unsigned char")
  full <- antsImageClone(img * 0 + 1, "unsigned char")
  # as for the equivalent empty array, the list does not fit this mask
  for (asArray in c(FALSE, TRUE)) {
    p <- extractImagePatches(img, c(2, 2), "all", maskImage = empty,
      returnAsArray = asArray)
    expect_error(
      reconstructImageFromPatches(p, full, domainImageIsMask = TRUE),
      "0 patches.*9 patch positions"
    )
  }
})
