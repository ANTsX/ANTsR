context("Functions that silently returned wrong values (image/registration)")

# the sampling-default warning is tested explicitly; mark it as already shown
for (.tx in c("DenseRigid", "SyNabp", "antsRegistrationSyN*", "jointLabelFusion")) {
  assign(.tx, TRUE, envir = ANTsR:::.int_deprecationWarned)
}
rm(.tx)

.small_reg_images <- function() {
  f <- resampleImage(ri(1), c(32, 32), useVoxels = TRUE, interpType = 0)
  m <- resampleImage(ri(2), c(32, 32), useVoxels = TRUE, interpType = 0)
  list(f = f, m = m)
}

test_that("antsRegistration linear transforms honor samplingPercentage", {
  imgs <- .small_reg_images()
  for (tx in c("Rigid", "Affine", "Similarity", "Translation", "DenseRigid")) {
    out <- capture.output(suppressMessages(
      antsRegistration(imgs$f, imgs$m, tx,
        samplingPercentage = 0.9,
        affIterations = c(2, 1), printArgs = TRUE
      )
    ))
    out <- paste(out, collapse = " ")
    expect_true(grepl("regular,0.9]", out, fixed = TRUE), info = tx)
    expect_false(grepl("regular,0.2]", out, fixed = TRUE), info = tx)
  }
  # DenseRigid keeps its old 0.8 when samplingPercentage is not given, and
  # warns (once per session) that the default will become 1.0 as in ANTsPy
  rm("DenseRigid", envir = ANTsR:::.int_deprecationWarned)
  expect_warning(
    out <- capture.output(suppressMessages(
      antsRegistration(imgs$f, imgs$m, "DenseRigid",
        affIterations = c(2, 1), printArgs = TRUE
      )
    )),
    "will change to 1"
  )
  expect_true(grepl("regular,0.8]", paste(out, collapse = " "), fixed = TRUE))
  expect_no_warning(capture.output(suppressMessages(
    antsRegistration(imgs$f, imgs$m, "DenseRigid",
      affIterations = c(2, 1), printArgs = TRUE
    )
  )))
})

test_that("antsRegistrationSyN metric/transform strings are well formed", {
  imgs <- .small_reg_images()
  out <- capture.output(suppressMessages(
    antsRegistration(imgs$f, imgs$m, "antsRegistrationSyNQuickRepro[b]",
      printArgs = TRUE
    )
  ))
  out <- paste(out, collapse = " ")
  # QuickRepro uses CC with radius 2 (ANTsPy registration(), do_repro)
  expect_true(grepl("CC\\[[^],]+,[^],]+,1,2\\]", out))
  expect_false(grepl(",132]", out, fixed = TRUE))
  expect_false(grepl(",1,32]", out, fixed = TRUE))
  # linear stages keep the old 0.2 by default (ANTsPy: 0.25)
  expect_true(grepl("GC\\[[^]]+,1,1,regular,0.2\\]", out))

  out <- capture.output(suppressMessages(
    antsRegistration(imgs$f, imgs$m, "antsRegistrationSyNQuick[a]",
      printArgs = TRUE
    )
  ))
  out <- paste(out, collapse = " ")
  expect_true(grepl("--transform Affine[0.1] ", out, fixed = TRUE))
  expect_true(grepl("MI\\[[^]]+,1,32,regular,0.2\\]", out))
  # an explicit samplingPercentage is still honored
  out <- capture.output(suppressMessages(
    antsRegistration(imgs$f, imgs$m, "antsRegistrationSyNQuick[a]",
      samplingPercentage = 0.6, printArgs = TRUE
    )
  ))
  expect_true(grepl("MI\\[[^]]+,1,32,regular,0.6\\]", paste(out, collapse = " ")))
  # without samplingPercentage: one warning per session about the future 0.25
  rm("antsRegistrationSyN*", envir = ANTsR:::.int_deprecationWarned)
  expect_warning(
    capture.output(suppressMessages(
      antsRegistration(imgs$f, imgs$m, "antsRegistrationSyNQuick[a]", printArgs = TRUE)
    )),
    "will change to 0.25"
  )
  expect_no_warning(capture.output(suppressMessages(
    antsRegistration(imgs$f, imgs$m, "antsRegistrationSyNQuick[a]", printArgs = TRUE)
  )))
  expect_no_warning(capture.output(suppressMessages(
    antsRegistration(imgs$f, imgs$m, "antsRegistrationSyNQuick[a]",
      samplingPercentage = 0.2, printArgs = TRUE
    )
  )))
})

test_that("maskImage binarizes with a scalar level", {
  img <- as.antsImage(matrix(c(5, 7, 9, 11), 2, 2))
  seg <- as.antsImage(matrix(c(1, 1, 2, 0), 2, 2))
  out <- as.array(maskImage(img, seg, 1, binarize = TRUE))
  expect_equal(out, matrix(c(1, 1, 0, 0), 2, 2))
  out <- as.array(maskImage(img, seg, 1, binarize = FALSE))
  expect_equal(out, matrix(c(5, 7, 0, 0), 2, 2))
  # as ANTsPy mask_image: binarize = (image != 0) & (mask == level)
  img0 <- as.antsImage(matrix(c(0, 7, 9, -2), 2, 2))
  seg2 <- as.antsImage(matrix(c(1, 1, 2, 3), 2, 2))
  expect_equal(as.array(maskImage(img0, seg2, 1, binarize = TRUE)), matrix(c(0, 1, 0, 0), 2, 2))
  expect_equal(
    as.array(maskImage(img0, seg2, c(1, 3), binarize = TRUE)),
    matrix(c(0, 1, 0, 1), 2, 2)
  )
  expect_equal(
    as.array(maskImage(img0, seg2, c(1, 3), binarize = FALSE)),
    matrix(c(0, 7, 0, -2), 2, 2)
  )
})

test_that("maskImage keeps voxels when a level is repeated 256 times", {
  # the per-level comparisons are unsigned-char images; adding 256 matches
  # wrapped to 0 and erased every matching voxel
  img <- as.antsImage(matrix(c(5, 7, 9, 11), 2, 2))
  seg <- as.antsImage(matrix(c(1, 1, 2, 0), 2, 2))
  expect_equal(
    as.array(maskImage(img, seg, rep(1, 256))),
    matrix(c(5, 7, 0, 0), 2, 2)
  )
  expect_equal(
    as.array(maskImage(img, seg, c(rep(1, 255), 2, 1), binarize = TRUE)),
    matrix(c(1, 1, 1, 0), 2, 2)
  )
})

test_that("round(img, digits) honors digits; cumulative Math functions work", {
  vals <- c(1.234, 2.345, 3.456, 4.567)
  img <- as.antsImage(matrix(vals, 2, 2))
  expect_equal(c(as.array(round(img, 2))), round(vals, 2), tolerance = 1e-6)
  expect_equal(c(as.array(round(img))), round(vals))
  # vector and NA digits go through base round() instead of erroring
  expect_equal(c(as.array(round(img, c(0, 1)))), round(vals, c(0, 1)),
    tolerance = 1e-6)
  expect_true(all(is.na(as.array(round(img, NA)))))
  expect_equal(cumsum(img), cumsum(vals), tolerance = 1e-6)
  expect_equal(cumprod(img), cumprod(vals), tolerance = 1e-5)
  expect_equal(cummax(img), cummax(vals), tolerance = 1e-6)
})

test_that("image-array operations keep array values for integer images", {
  mask <- as.antsImage(matrix(c(1, 0, 1, 1), 2, 2), pixeltype = "unsigned char")
  half <- array(0.5, c(2, 2))
  expect_equal(as.array(mask * half), matrix(c(0.5, 0, 0.5, 0.5), 2, 2))
  expect_equal(as.array(half * mask), matrix(c(0.5, 0, 0.5, 0.5), 2, 2))
  expect_equal(as.array(mask + half), matrix(c(1.5, 0.5, 1.5, 1.5), 2, 2))
  # consistent with the image-image case
  expect_equal(
    as.array(mask * half),
    as.array(mask * as.antsImage(half))
  )
  expect_true(all(as.array(mask == array(1.4, c(2, 2))) == 0))
  expect_true(all(as.array(array(1.4, c(2, 2)) == mask) == 0))
  expect_equal(
    as.array(mask < array(1.4, c(2, 2))),
    matrix(1, 2, 2)
  )
  expect_equal(
    as.array(mask > array(0.5, c(2, 2))),
    matrix(c(1, 0, 1, 1), 2, 2)
  )
  expect_equal(
    as.array(mask & array(0.5, c(2, 2))),
    matrix(c(1, 0, 1, 1), 2, 2)
  )
  # double images stay double
  dimg <- as.antsImage(matrix(1, 2, 2), pixeltype = "double")
  expect_equal(pixeltype(dimg + half), "double")
})

test_that("unary minus does not wrap unsigned images", {
  mask <- as.antsImage(matrix(c(1, 0, 1, 1), 2, 2), pixeltype = "unsigned char")
  expect_equal(as.array(-mask), matrix(c(-1, 0, -1, -1), 2, 2))
  img <- as.antsImage(matrix(c(1.5, -2, 3, 4), 2, 2))
  expect_equal(as.array(-img), -matrix(c(1.5, -2, 3, 4), 2, 2))
})

test_that("rigid landmark fit handles reflections (Kabsch)", {
  set.seed(1)
  x <- matrix(rnorm(60), 20, 3)
  # best orthogonal fit is a reflection; a proper rotation must be returned
  y <- x %*% diag(c(1, 1, -1)) + matrix(rnorm(60, sd = 0.05), 20, 3)
  xfrm <- fitTransformToPairedPoints(y, x, transformType = "rigid")
  A <- matrix(getAntsrTransformParameters(xfrm)[1:9], 3, 3, byrow = TRUE)
  expect_equal(det(A), 1, tolerance = 1e-4)

  xc <- sweep(x, 2, colMeans(x))
  yc <- sweep(y, 2, colMeans(y))
  s <- svd(t(yc) %*% xc)
  D <- diag(c(1, 1, sign(det(s$u %*% t(s$v)))))
  kabsch <- s$u %*% D %*% t(s$v)
  residual <- function(M) sum((yc - xc %*% t(M))^2)
  expect_lte(residual(A), residual(kabsch) + 1e-4)
})

test_that("affine landmark fit flips the smallest singular direction (ANTsPy)", {
  set.seed(1)
  x <- matrix(rnorm(60), 20, 3)
  y <- x %*% diag(c(1, 1, -1)) + matrix(rnorm(60, sd = 0.05), 20, 3)
  xfrm <- fitTransformToPairedPoints(y, x, transformType = "affine")
  A <- matrix(getAntsrTransformParameters(xfrm)[1:9], 3, 3, byrow = TRUE)
  # ants.polar_decomposition: Xtilde = U diag(d) diag(1, 1, -1) V^T
  xc <- sweep(x, 2, colMeans(x))
  yc <- sweep(y, 2, colMeans(y))
  X <- t(qr.solve(cbind(xc, 1), yc)[1:3, ])
  s <- svd(X)
  expect_equal(A, s$u %*% diag(s$d * c(1, 1, -1)) %*% t(s$v), tolerance = 1e-4)
  # values from ANTsPy 0.6.3 fit_transform_to_paired_points on the same points
  expect_equal(A[1, ], c(0.133950, -0.511184, 0.835491), tolerance = 1e-4)
})

test_that("applyAntsrTransformToPoint treats matrix rows as points", {
  tx <- createAntsrTransform(type = "AffineTransform", dimension = 2, translation = c(1, 2))
  pts <- matrix(c(1, 2, 3, 4, 5, 6), ncol = 2)
  expected <- sweep(pts, 2, c(1, 2), "+")
  expect_equal(applyAntsrTransformToPoint(tx, pts), expected)
  expect_equal(applyAntsrTransformToPoint(tx, c(1, 4)), c(2, 6))
  expect_equal(applyAntsrTransform(tx, pts), expected)
  expect_equal(applyAntsrTransform(tx, c(1, 4)), c(2, 6))
  expect_equal(applyAntsrTransformToVector(tx, pts), pts)
  expect_equal(applyAntsrTransform(tx, c(1, 4), dataType = "vector"), c(1, 4))
})

test_that("composeDisplacementFields gives w(x) + d(x + w(x)) as ANTsPy", {
  set.seed(6)
  makeField <- function() {
    a <- array(rnorm(2 * 24 * 24), c(2, 24, 24))
    smoothImage(as.antsImage(a, components = TRUE), 2) * 10
  }
  d <- makeField()
  w <- makeField()
  comp <- composeDisplacementFields(d, w)
  txD <- createAntsrTransform(type = "DisplacementFieldTransform", displacement.field = d)
  txW <- createAntsrTransform(type = "DisplacementFieldTransform", displacement.field = w)
  p <- c(11, 13)
  expected <- applyAntsrTransformToPoint(txD, applyAntsrTransformToPoint(txW, p)) - p
  expect_equal(as.array(comp)[, 12, 14], expected, tolerance = 1e-4)
})

test_that("dense landmark fits run and match their targets", {
  dom <- makeImage(c(32, 32), 0)
  fixed <- unname(as.matrix(expand.grid(c(10, 16, 22), c(10, 16, 22))))
  moving <- fixed + 2
  # ANTsPy 0.6.3 on the same points (fit_transform_to_paired_points):
  #   tv: forward error 0.0657, inverse error 0.0764
  #   diffeo: forward error 0.0020; syn: forward 0.00016, inverse 0.00014
  xf <- fitTransformToPairedPoints(moving, fixed,
    transformType = "tv",
    domainImage = dom, numberOfCompositions = 10, numberOfTimeSteps = 3,
    numberOfIntegrationSteps = 10, meshSize = 4, numberOfFittingLevels = 3
  )
  fw <- applyAntsrTransformToPoint(xf$forwardTransform, fixed)
  iv <- applyAntsrTransformToPoint(xf$inverseTransform, moving)
  expect_equal(mean(abs(fw - moving)), 0.0657, tolerance = 0.01)
  expect_equal(mean(abs(iv - fixed)), 0.0764, tolerance = 0.01)

  xd <- fitTransformToPairedPoints(moving, fixed,
    transformType = "diffeo",
    domainImage = dom, meshSize = 4, numberOfFittingLevels = 3
  )
  expect_lt(mean(abs(applyAntsrTransformToPoint(xd, fixed) - moving)), 0.01)

  xs <- fitTransformToPairedPoints(moving, fixed,
    transformType = "syn",
    domainImage = dom, meshSize = 4, numberOfFittingLevels = 3
  )
  expect_lt(mean(abs(applyAntsrTransformToPoint(xs$forwardTransform, fixed) - moving)), 0.01)
  expect_lt(mean(abs(applyAntsrTransformToPoint(xs$inverseTransform, moving) - fixed)), 0.01)
})

test_that("antsApplyTransformsToPoints honors whichtoinvert", {
  tx1 <- createAntsrTransform(type = "AffineTransform", dimension = 2, translation = c(1, 0))
  tx2 <- createAntsrTransform(type = "AffineTransform", dimension = 2, translation = c(0, 2))
  f1 <- tempfile(fileext = ".mat")
  f2 <- tempfile(fileext = ".mat")
  writeAntsrTransform(tx1, f1)
  writeAntsrTransform(tx2, f2)
  pts <- data.frame(x = c(1, 5), y = c(2, 7))
  d1 <- as.matrix(antsApplyTransformsToPoints(2, pts, f1)) - as.matrix(pts)
  d2 <- as.matrix(antsApplyTransformsToPoints(2, pts, f2)) - as.matrix(pts)
  expect_equal(abs(d1[, 1]), c(1, 1), tolerance = 1e-5)

  out <- antsApplyTransformsToPoints(2, pts, c(f1, f2), whichtoinvert = c(FALSE, FALSE))
  expect_equal(as.matrix(out), as.matrix(pts) + d1 + d2, ignore_attr = TRUE)
  out <- antsApplyTransformsToPoints(2, pts, c(f1, f2), whichtoinvert = c(TRUE, FALSE))
  expect_equal(as.matrix(out), as.matrix(pts) - d1 + d2, ignore_attr = TRUE)
  out <- antsApplyTransformsToPoints(2, pts, c(f1, f2), whichtoinvert = c(FALSE, TRUE))
  expect_equal(as.matrix(out), as.matrix(pts) + d1 - d2, ignore_attr = TRUE)
  # default: two matrices are not inverted
  out <- antsApplyTransformsToPoints(2, pts, c(f1, f2))
  expect_equal(as.matrix(out), as.matrix(pts) + d1 + d2, ignore_attr = TRUE)
})

test_that("cropImageFromCenterPoint centers the patch on the point", {
  # voxel value = x index (1-based); spacing 1, origin 0
  ramp <- as.antsImage(matrix(rep(1:20, 20), 20, 20))
  center <- c(9, 9) # physical point of index (10, 10)
  p <- as.array(cropImageFromCenterPoint(ramp, center, c(5, 5)))
  expect_equal(p[, 3], 8:12)
  p <- as.array(cropImageFromCenterPoint(ramp, center, c(3, 3)))
  expect_equal(p[, 2], 9:11)
  p <- as.array(cropImageFromCenterPoint(ramp, center, c(7, 7)))
  expect_equal(p[, 4], 7:13)
  # even sizes: the point is the lower of the two central voxels (ANTsPy)
  p <- as.array(cropImageFromCenterPoint(ramp, center, c(4, 4)))
  expect_equal(p[, 2], 9:12)
  p <- as.array(cropImageFromCenterPoint(ramp, center, c(2, 2)))
  expect_equal(p[, 1], 10:11)
  # a centre outside the image is honoured (not clamped to the edge): the
  # patch sits at the requested place and is entirely zero
  far <- cropImageFromCenterPoint(ramp + 1, c(-20, 9), c(5, 5))
  expect_equal(antsGetOrigin(far), c(-22, 7))
  expect_true(all(as.array(far) == 0))
  # partly outside: the outside part is zero, the inside part is image data
  edge <- as.array(cropImageFromCenterPoint(ramp, c(0, 9), c(5, 5)))
  expect_equal(edge[, 3], c(0, 0, 1, 2, 3))
})

test_that("segmentationRefinement.predict uses a 0.5 background row", {
  skip_if_not_installed("xgboost")
  seg <- matrix(0, 10, 10)
  seg[4:7, 4:7] <- 1
  segImg <- as.antsImage(seg)
  feat <- as.antsImage(matrix(rnorm(100), 10, 10))
  # fake model: same probability for every (FP, FN, TN, TP) class
  registerS3method("predict", "fakeRefinementModel", function(object, newdata, ...) {
    rep(object$p, 4 * nrow(newdata))
  })
  run <- function(p) {
    model <- structure(list(p = p), class = "fakeRefinementModel")
    suppressMessages(segmentationRefinement.predict(segImg, 1, list(model),
      list(feat), "T1",
      dilationRadius = 1
    ))$RefinedSegmentationImage
  }
  # foreground probability below 0.5 -> background
  expect_true(all(as.array(run(0.3)) == 0))
  expect_true(all(as.array(run(0.9))[seg == 1] == 1))
})

test_that("rfSegmentation returns label values, not factor codes", {
  skip_if_not_installed("randomForest")
  set.seed(2)
  lab <- matrix(2, 10, 10)
  lab[, 6:10] <- 5
  img <- as.antsImage(lab + matrix(rnorm(100, sd = 0.1), 10, 10))
  mask <- as.antsImage(matrix(1, 10, 10))
  labImg <- as.antsImage(lab)
  fmat <- matrix(img[mask == 1], ncol = 1)
  colnames(fmat) <- "intensity"
  rf <- rfSegmentation(fmat, mask, labImg, ntrees = 20)
  expect_setequal(unique(c(as.array(rf$segmentation))), c(2, 5))
  pred <- rfSegmentationPredict(rf$rfModel, fmat, mask)
  expect_equal(as.array(pred), lab)
})

test_that("sparseDecom verbose does not overwrite varex", {
  set.seed(1)
  mat <- replicate(30, rnorm(20))
  quiet <- sparseDecom(mat, nvecs = 2)
  capture.output(loud <- sparseDecom(mat, nvecs = 2, verbose = TRUE))
  expect_equal(length(loud$varex), length(quiet$varex))
  expect_true("meanReconstructionCorrelation" %in% names(loud))
  expect_true("Reconstruction" %in% names(loud))
})

test_that("abpN4 bias corrects the truncated image", {
  img <- resampleImage(ri(1), c(64, 64), useVoxels = TRUE, interpType = 0)
  truncated <- iMath(img, "TruncateIntensity", 0.025, 0.975, 256)
  expect_equal(
    as.array(abpN4(img)),
    as.array(n4BiasFieldCorrection(truncated)),
    tolerance = 1e-4
  )
})

test_that("partialVolumeCorrection honors proportion", {
  obs <- c(5, 6, 7, 8)
  gm <- c(0.5, 0.6, 0.7, 0.8)
  wm <- 1 - gm
  expect_equal(partialVolumeCorrection(obs, gm, wm, proportion = 0.25), obs / (gm + 0.25 * wm))
  expect_equal(partialVolumeCorrection(obs, gm, wm), obs / (gm + 0.4 * wm))
})

test_that("extractImagePatches -> reconstructImageFromPatches round-trips", {
  set.seed(3)
  cases <- list(
    list(c(6, 6), c(5, 5), 1), list(c(10, 8), c(3, 4), 1),
    list(c(9, 9), c(5, 5), 1), list(c(10, 10), c(4, 4), 2),
    list(c(9, 7), c(3, 3), c(2, 1)),
    list(c(6, 6, 6), c(5, 5, 5), 1), list(c(7, 6, 5), c(3, 2, 4), 1),
    list(c(8, 8, 8), c(4, 4, 4), 2)
  )
  for (cs in cases) {
    img <- as.antsImage(array(rnorm(prod(cs[[1]])), cs[[1]]))
    for (asArray in c(FALSE, TRUE)) {
      patches <- extractImagePatches(image = img, patchSize = cs[[2]], maxNumberOfPatches = "all", strideLength = cs[[3]],
        returnAsArray = asArray
      )
      recon <- reconstructImageFromPatches(patches = patches, domainImage = img, strideLength = cs[[3]])
      expect_equal(as.array(recon), as.array(img),
        tolerance = 1e-5,
        info = paste(c(cs[[1]], "|", cs[[2]], "|", cs[[3]], asArray), collapse = " ")
      )
    }
  }
})

test_that("reconstructImageFromPatches averages overlaps with a mask domain", {
  set.seed(5)
  for (sz in list(c(8, 9), c(7, 6, 5))) {
    ps <- rep(3, length(sz))
    img <- as.antsImage(array(rnorm(prod(sz)), sz))
    patches <- extractImagePatches(image = img, patchSize = ps, maxNumberOfPatches = "all", strideLength = 1)
    # stride-1 overlaps are averaged (as ANTsPy's count_array), not summed
    full <- as.antsImage(array(1, sz))
    recon <- reconstructImageFromPatches(patches = patches, domainImage = full, strideLength = 1, domainImageIsMask = TRUE)
    expect_equal(as.array(recon), as.array(img), tolerance = 1e-5)

    # only patches whose middle voxel is in the mask are supplied
    maskArray <- array(0, sz)
    if (length(sz) == 2) maskArray[3:6, 2:5] <- 1 else maskArray[3:5, 2:4, 2:3] <- 1
    # patch start indices in extraction order (last index fastest)
    starts <- as.matrix(rev(expand.grid(lapply(rev(sz - ps + 1), seq_len))))
    mid <- starts + matrix(round(ps / 2) - 1, nrow(starts), length(sz), byrow = TRUE)
    keep <- maskArray[mid] == 1
    recon <- reconstructImageFromPatches(patches = patches[keep], domainImage = as.antsImage(maskArray), strideLength = 1,
      domainImageIsMask = TRUE
    )
    covered <- as.array(recon) != 0
    expect_equal(as.array(recon)[covered], as.array(img)[covered], tolerance = 1e-5)
    expect_true(all(covered[maskArray == 1]))
  }
})

test_that("labelImageRegistration uses every label of every pair", {
  makeLabels <- function(shift) {
    a <- matrix(0, 16, 16)
    a[(3:6) + shift, 3:6] <- 1
    a[(9:13) + shift, 9:13] <- 2
    as.antsImage(a)
  }
  fixed <- list(makeLabels(0), makeLabels(0))
  moving <- list(makeLabels(1), makeLabels(1))
  quickSyN <- list("SyN", 0.2, "CC", 2, c(2, 0), c(1, 0), c(2, 1))
  # default scalar labelImageWeighting with two label image pairs
  out <- capture.output(suppressMessages(
    labelImageRegistration(fixed, moving,
      initialTransforms = "identity",
      typeOfDeformableTransform = quickSyN, verbose = TRUE
    )
  ))
  out <- paste(out, collapse = " ")
  # 2 pairs x 2 labels
  expect_equal(lengths(regmatches(out, gregexpr("MSQ[", out, fixed = TRUE))), 4)
  # convergence string as in ANTsPy label_image_registration
  expect_true(grepl("--convergence [2x0,1e-6,10]", out, fixed = TRUE))

  # randomSeed is appended instead of replacing all arguments
  out <- capture.output(suppressMessages(
    labelImageRegistration(fixed[1], moving[1],
      initialTransforms = "identity",
      typeOfDeformableTransform = quickSyN, randomSeed = 1, verbose = TRUE
    )
  ))
  out <- paste(out, collapse = " ")
  expect_true(grepl("--random-seed 1", out, fixed = TRUE))
  expect_true(grepl("MSQ[", out, fixed = TRUE))
})

test_that("jointLabelFusion honors usecor and needs >= 2 atlases", {
  set.seed(4)
  base <- matrix(0, 16, 16)
  base[4:12, 4:12] <- 1
  tgt <- as.antsImage(base * 10 + matrix(rnorm(256), 16, 16))
  mask <- as.antsImage(matrix(1, 16, 16))
  atl <- lapply(c(1, 3, 0.5), function(s) {
    as.antsImage(s * base * 10 + matrix(rnorm(256), 16, 16))
  })
  labs <- lapply(1:3, function(i) as.antsImage(base + 1))
  # capture the metric passed to antsJointFusion without running it
  metricUsed <- function(...) {
    testthat::local_mocked_bindings(
      antsJointFusion = function(args) {
        stop("METRIC:", args[which(args == "-m") + 1])
      },
      .package = "ANTsRCore"
    )
    msg <- tryCatch(
      jointLabelFusion(tgt, mask, atl, labelList = labs, rad = 1, rSearch = 1, ...),
      error = function(e) conditionMessage(e)
    )
    sub(".*METRIC:", "", msg)
  }
  # default keeps the correlation metric ANTsR has always used
  expect_equal(metricUsed(), "PC")
  expect_equal(metricUsed(usecor = TRUE), "PC")
  expect_equal(metricUsed(usecor = FALSE), "MSQ")
  # without usecor: one warning per session that the default will change
  rm("jointLabelFusion", envir = ANTsR:::.int_deprecationWarned)
  expect_warning(metricUsed(), "will change to FALSE")
  expect_no_warning(metricUsed())
  expect_no_warning(metricUsed(usecor = TRUE))
  expect_error(
    jointLabelFusion(tgt, mask, atl[1], labelList = labs[1], usecor = TRUE),
    "at least 2 atlases"
  )
})

test_that("resampleImageToTarget passes ... to antsApplyTransforms", {
  img <- as.antsImage(matrix(1, 4, 4))
  tgt <- as.antsImage(matrix(0, 8, 8))
  expected <- matrix(7, 8, 8)
  expected[1:4, 1:4] <- 1
  expect_equal(as.array(resampleImageToTarget(img, tgt, f = 7)), expected)
  expected[expected == 7] <- 0
  expect_equal(as.array(resampleImageToTarget(img, tgt)), expected)
})

test_that("iMath errors clearly for listed but unsupported operations", {
  img <- as.antsImage(matrix(1:16, 4, 4))
  roi <- as.antsImage(matrix(rep(1:2, each = 8), 4, 4))
  expect_error(iMath(img, "LabelStats", roi), "not currently supported")
})

test_that("antsImageRead keeps components when dimension is given", {
  vec <- as.antsImage(array(rnorm(2 * 4 * 5), c(2, 4, 5)), components = TRUE)
  f <- tempfile(fileext = ".nii.gz")
  antsImageWrite(vec, f)
  img <- antsImageRead(f, dimension = 2)
  expect_equal(img@components, 2)
  expect_equal(as.array(img), as.array(vec), tolerance = 1e-6)
  expect_equal(antsImageRead(f)@components, 2)
})

test_that("rfSegmentation labels survive an unsigned char mask", {
  skip_if_not_installed("randomForest")
  set.seed(7)
  mask <- antsImageClone(as.antsImage(matrix(1, 10, 10)), "unsigned char")
  labs <- matrix(rep(c(300, 500), each = 50), 10, 10)
  labImg <- as.antsImage(labs)
  fmat <- cbind(as.numeric(labs) + rnorm(100, sd = 1), rnorm(100))
  rf <- rfSegmentation(fmat, mask, labImg, ntrees = 20)
  expect_setequal(unique(as.numeric(rf$segmentation[mask == 1])), c(300, 500))
  pred <- rfSegmentationPredict(rf$rfModel, fmat, mask)
  expect_setequal(unique(as.numeric(pred[mask == 1])), c(300, 500))
})

test_that("partialVolumeCorrection keeps NA and large values on integer images", {
  img <- antsImageClone(as.antsImage(matrix(c(200, 100, 50, 80), 2, 2)), "unsigned char")
  gm <- as.antsImage(matrix(c(0.4, 0, 0.5, 1), 2, 2))
  wm <- as.antsImage(matrix(c(0.6, 1, 0.5, 0), 2, 2))
  expect_warning(out <- partialVolumeCorrection(img, gm, wm, proportion = 0),
    "returning NA")
  vals <- as.array(out)
  expect_true(is.na(vals[2, 1])) # pure WM: GM flow cannot be recovered
  expect_equal(vals[1, 1], 500) # 200 / 0.4, above the unsigned char range
  expect_equal(vals[1, 2], 100)
})

test_that("rfSegmentation keeps the full label range and regression predictions", {
  skip_if_not_installed("randomForest")
  set.seed(9)
  mask <- antsImageClone(as.antsImage(matrix(1, 10, 10)), "unsigned char")
  vals <- c(2^31 + 5, 2^32 - 1) # valid unsigned 32-bit labels above 2^31 - 1
  out <- ANTsR:::.rfLabelImage(mask, rep(vals, each = 50))
  expect_equal(out@pixeltype, "unsigned int")
  expect_setequal(unique(as.numeric(out[mask == 1])), vals)
  # regression forest: numeric predictions are returned, not NA
  y <- rep(c(1.5, 7.25), each = 50) + rnorm(100, sd = 0.01)
  fmat <- cbind(y + rnorm(100, sd = 0.01), rnorm(100))
  rfr <- randomForest::randomForest(x = fmat, y = y, ntree = 20)
  pred <- rfSegmentationPredict(rfr, fmat, mask)
  expect_false(anyNA(as.array(pred)))
  expect_equal(as.numeric(pred[mask == 1]),
    as.numeric(predict(rfr, newdata = fmat)), tolerance = 1e-6)
})

test_that("masked reconstruction handles length-one patch axes", {
  set.seed(8)
  img <- as.antsImage(matrix(rnorm(48), 6, 8))
  full <- as.antsImage(matrix(1, 6, 8))
  patches <- extractImagePatches(image = img, patchSize = c(1, 3), maxNumberOfPatches = "all", strideLength = 1)
  recon <- reconstructImageFromPatches(patches = patches, domainImage = full, strideLength = 1, domainImageIsMask = TRUE)
  expect_equal(as.array(recon), as.array(img), tolerance = 1e-5)
  img3 <- as.antsImage(array(rnorm(5 * 6 * 4), c(5, 6, 4)))
  full3 <- as.antsImage(array(1, c(5, 6, 4)))
  patches3 <- extractImagePatches(image = img3, patchSize = c(1, 3, 2), maxNumberOfPatches = "all", strideLength = 1)
  recon3 <- reconstructImageFromPatches(patches = patches3, domainImage = full3, strideLength = 1, domainImageIsMask = TRUE)
  expect_equal(as.array(recon3), as.array(img3), tolerance = 1e-5)
})

test_that("antsApplyTransformsToPoints rejects unreadable or mismatched transforms", {
  pts <- data.frame(x = 1, y = 2)
  bad <- tempfile(fileext = ".mat")
  writeLines("not a transform", bad)
  expect_error(antsApplyTransformsToPoints(2, pts, bad), "cannot read transform")
  # a 3D transform must not be applied to 2D points
  t3 <- tempfile(fileext = ".mat")
  writeAntsrTransform(createAntsrTransform(dimension = 3, translation = c(1, 2, 3)), t3)
  expect_error(antsApplyTransformsToPoints(2, pts, t3), "is 3D but dim = 2")
  # a corrupt displacement field is rejected before ITK reads it
  badwarp <- tempfile(fileext = ".nii.gz")
  writeLines("not an image", badwarp)
  expect_error(antsApplyTransformsToPoints(2, pts, badwarp), "not a NIfTI file")
  # a 2D translation still works
  t2 <- tempfile(fileext = ".mat")
  writeAntsrTransform(createAntsrTransform(dimension = 2, translation = c(1, 2)), t2)
  expect_equal(unlist(antsApplyTransformsToPoints(2, pts, t2)), c(x = 2, y = 4))
  unlink(c(bad, t3, badwarp, t2))
})

# Run `code` (which must assign `r`) in a separate R process, so a crash in
# native code fails the test instead of the test run; returns its output
.int_runIsolated <- function(code) {
  script <- tempfile(fileext = ".R")
  on.exit(unlink(script))
  # the library paths are set in the script because system2(env = ) is
  # ignored on Windows
  writeLines(c(
    sprintf(".libPaths(%s)", paste(deparse(.libPaths()), collapse = "")),
    "suppressMessages(library(ANTsR))",
    code,
    "cat(if (inherits(r, 'try-error') || identical(r, NA)) 'RECOVERABLE' else 'NO-ERROR', '\\n')"
  ), script)
  suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(script)),
    stdout = TRUE, stderr = TRUE
  ))
}

test_that("unreadable images and transforms give an R error, not a crash", {
  skip_on_cran()
  # deparse() quotes paths safely (Windows paths contain backslashes)
  q <- function(f) deparse(normalizePath(f, winslash = "/"))
  badmat <- tempfile(fileext = ".mat")
  badnrrd <- tempfile(fileext = ".nrrd")
  badmha <- tempfile(fileext = ".mha")
  for (f in c(badmat, badnrrd, badmha)) writeLines("not an image", f)
  # a 3D displacement field used with dim = 2
  w3 <- tempfile(fileext = ".nrrd")
  antsImageWrite(mergeChannels(list(makeImage(c(4, 4, 4), 1),
    makeImage(c(4, 4, 4), 2), makeImage(c(4, 4, 4), 3))), w3)
  pts <- "data.frame(x = 1, y = 2)"
  cases <- c(
    mat = sprintf("r <- try(antsApplyTransformsToPoints(2, %s, %s), silent = TRUE)", pts, q(badmat)),
    nrrd = sprintf("r <- try(antsApplyTransformsToPoints(2, %s, %s), silent = TRUE)", pts, q(badnrrd)),
    mha = sprintf("r <- try(antsApplyTransformsToPoints(2, %s, %s), silent = TRUE)", pts, q(badmha)),
    field3d = sprintf("r <- try(antsApplyTransformsToPoints(2, %s, %s), silent = TRUE)", pts, q(w3)),
    read = sprintf("r <- try(antsImageRead(%s, dimension = 2), silent = TRUE)", q(badnrrd))
  )
  for (case in names(cases)) {
    out <- .int_runIsolated(cases[[case]])
    info <- paste(c(case, out), collapse = "\n")
    expect_null(attr(out, "status"), info = info)
    expect_true(any(grepl("RECOVERABLE", out)), info = info)
  }
  unlink(c(badmat, badnrrd, badmha, w3))
})

test_that("antsImageRead() of an unreadable file errors or returns NA, not a crash", {
  skip_on_cran()
  q <- function(f) deparse(normalizePath(f, winslash = "/"))
  # a file whose format ITK cannot identify (no ImageIO accepts it) ...
  junk <- tempfile(fileext = ".nrrd")
  writeLines("not an image", junk)
  # ... and an NRRD file with a corrupt header
  badhdr <- tempfile(fileext = ".nrrd")
  writeLines(c("NRRD0004", "type: garbage", "dimension: zz", "sizes: x y"),
    badhdr)
  bad <- c(junk = junk, badhdr = badhdr)
  read <- function(f, dim = NULL) {
    sprintf("r <- try(antsImageRead(%s%s), silent = TRUE)", q(f),
      if (is.null(dim)) "" else paste0(", dimension = ", dim))
  }
  cases <- c(
    setNames(sprintf("r <- try(antsImageHeaderInfo(%s), silent = TRUE)",
      vapply(bad, q, "")), paste0("header_", names(bad))),
    setNames(vapply(bad, read, ""), paste0("default_", names(bad))),
    setNames(vapply(bad, read, "", dim = 2), paste0("dim2_", names(bad))),
    setNames(vapply(bad, read, "", dim = 3), paste0("dim3_", names(bad))),
    setNames(vapply(bad, read, "", dim = 4), paste0("dim4_", names(bad)))
  )
  for (case in names(cases)) {
    out <- .int_runIsolated(cases[[case]])
    info <- paste(c(case, out), collapse = "\n")
    expect_null(attr(out, "status"), info = info)
    expect_true(any(grepl("RECOVERABLE", out)), info = info)
  }
  # the default read is an error (with dimension = it returns NA)
  out <- .int_runIsolated(c(read(junk),
    "cat(if (inherits(r, 'try-error')) 'ERROR', '\\n')"))
  expect_true(any(grepl("^ERROR", out)), info = paste(out, collapse = "\n"))
  unlink(bad)
})

test_that("antsImageRead() with a mismatched dimension does not crash", {
  skip_on_cran()
  q <- function(f) deparse(normalizePath(f, winslash = "/"))
  imgs <- list(
    d2 = makeImage(c(5, 6), 1), d3 = makeImage(c(5, 6, 7), 1),
    d4 = makeImage(c(3, 4, 5, 6), 1),
    v3 = mergeChannels(list(makeImage(c(4, 4, 4), 1), makeImage(c(4, 4, 4), 2)))
  )
  files <- character(0)
  for (ext in c(".nii.gz", ".nrrd", ".mha")) {
    for (nm in names(imgs)) {
      f <- tempfile(fileext = ext)
      antsImageWrite(imgs[[nm]], f)
      files[paste0(nm, ext)] <- f
    }
  }
  for (nm in names(files)) {
    filedim <- as.integer(substr(nm, 2, 2))
    for (dim in setdiff(2:4, filedim)) {
      case <- paste0(nm, " read with dimension = ", dim)
      out <- .int_runIsolated(c(
        sprintf("r <- try(antsImageRead(%s, dimension = %d), silent = TRUE)",
          q(files[[nm]]), dim),
        "if (is.antsImage(r)) cat('DIM', length(dim(r)), '\\n')",
        # memory corrupted by the read may only crash a later native call
        sprintf("h <- antsImageHeaderInfo(%s)", q(files[[nm]]))
      ))
      info <- paste(c(case, out), collapse = "\n")
      expect_null(attr(out, "status"), info = info)
      if (startsWith(nm, "v") && dim < filedim) {
        # a multi-component image can't be read into fewer dimensions
        expect_true(any(grepl("RECOVERABLE", out)), info = info)
      } else {
        expect_true(any(grepl(paste0("^DIM ", dim), out)), info = info)
      }
    }
  }
  unlink(files)
})

test_that("ANTsRCore's header reader errors on a file ITK cannot identify", {
  skip_on_cran()
  # ANTsRCore < 0.8.6 crashed here
  junk <- tempfile(fileext = ".nrrd")
  writeLines("not an image", junk)
  out <- .int_runIsolated(sprintf(
    "r <- try(ANTsRCore::AntsImageHeaderInfo(%s), silent = TRUE)",
    deparse(normalizePath(junk, winslash = "/"))
  ))
  info <- paste(out, collapse = "\n")
  expect_null(attr(out, "status"), info = info)
  expect_true(any(grepl("RECOVERABLE", out)), info = info)
  unlink(junk)
})

test_that("a truncated NIfTI displacement field is an error, not the identity", {
  pts <- data.frame(x = 1, y = 2)
  fld <- mergeChannels(list(makeImage(c(10, 10), 1), makeImage(c(10, 10), 2)))
  w <- tempfile(fileext = ".nii")
  antsImageWrite(fld, w)
  expect_equal(unlist(antsApplyTransformsToPoints(2, pts, w)), c(x = 2, y = 4))
  # keep the 352-byte header, drop the voxel data
  hdr <- readBin(w, "raw", 352)
  tr <- tempfile(fileext = ".nii")
  writeBin(hdr, tr)
  expect_error(antsApplyTransformsToPoints(2, pts, tr), "truncated")
  trgz <- tempfile(fileext = ".nii.gz")
  con <- gzfile(trgz, "wb")
  writeBin(c(hdr, raw(100)), con)
  close(con)
  expect_error(antsApplyTransformsToPoints(2, pts, trgz), "truncated")
  unlink(c(w, tr, trgz))
})

test_that("round() keeps NA and Math uses double for unsigned int images", {
  img <- antsImageClone(as.antsImage(matrix(c(1.4, 2.6, 0, 255), 2, 2)), "unsigned char")
  r <- round(img, NA_integer_)
  expect_true(all(is.na(as.array(r))))
  r2 <- as.array(round(img, c(NA, -1)))
  expect_true(all(is.na(r2[c(1, 3)])))
  expect_equal(r2[c(2, 4)], round(c(2.6, 255), -1))
  u <- antsImageClone(as.antsImage(matrix(100, 2, 2)), "unsigned int")
  e <- expm1(u)
  expect_equal(e@pixeltype, "double")
  expect_equal(as.array(e)[1], expm1(100))
})

test_that("cropping and resampling a double image keeps its values", {
  d <- antsImageClone(as.antsImage(matrix(13, 20, 20)), "double")
  expect_true(all(as.array(cropImageFromCenterPoint(d, c(9, 9), c(5, 5))) == 13))
  expect_true(all(as.array(resampleImageToTarget(d, makeImage(c(5, 5), 0))) == 13))
})

test_that("segmentationRefinement.predict keeps probabilities for integer labels", {
  skip_if_not_installed("xgboost")
  seg <- matrix(0, 10, 10)
  seg[4:7, 4:7] <- 1
  # integer labels: the probabilities used to take this unsigned-char type,
  # so 0.9 came back as 0
  segImg <- as.antsImage(seg, pixeltype = "unsigned char")
  feat <- as.antsImage(matrix(rnorm(100), 10, 10))
  registerS3method("predict", "fakeRefinementModel", function(object, newdata, ...) {
    rep(object$p, 4 * nrow(newdata))
  })
  model <- structure(list(p = 0.9), class = "fakeRefinementModel")
  out <- suppressMessages(segmentationRefinement.predict(segImg, 1,
    list(model), list(feat), "T1", dilationRadius = 1))
  prob <- out$ForegroundProbabilityImages[[1]]
  expect_equal(pixeltype(prob), "float")
  expect_equal(as.array(prob)[seg == 1], rep(0.9, 16), tolerance = 1e-6)
  expect_true(all(as.array(out$RefinedSegmentationImage)[seg == 1] == 1))
})

test_that("segmentationRefinement.predict tells large adjacent labels apart", {
  skip_if_not_installed("xgboost")
  seg <- matrix(0, 10, 10)
  seg[2:4, 2:4] <- 16777217
  seg[7:9, 7:9] <- 16777216 # the same value in float
  segImg <- as.antsImage(seg, pixeltype = "unsigned int")
  feat <- as.antsImage(matrix(rnorm(100), 10, 10))
  registerS3method("predict", "fakeRefinementModel", function(object, newdata, ...) {
    rep(object$p, 4 * nrow(newdata))
  })
  model <- structure(list(p = 0.9), class = "fakeRefinementModel")
  out <- suppressMessages(segmentationRefinement.predict(segImg, 16777217,
    list(model), list(feat), "T1", dilationRadius = 0))
  refined <- as.array(out$RefinedSegmentationImage)
  expect_true(all(refined[seg == 16777217] == 16777217))
  expect_false(any(refined[seg == 16777216] == 16777217))
  expect_true(all(as.array(out$ForegroundProbabilityImages[[1]])[seg == 16777216] == 0))
})

test_that("matrix2timeseries keeps values above 2^24 with a double reference", {
  ref <- makeImage(c(3, 3, 3, 2), 0, pixeltype = "double")
  mask <- makeImage(c(3, 3, 3), 1)
  mat <- matrix(c(16777217, rep(1, 26), 16777219, rep(2, 26)), nrow = 2,
    byrow = TRUE)
  out <- matrix2timeseries(ref, mask, mat)
  expect_equal(pixeltype(out), "double")
  expect_equal(as.array(out)[1, 1, 1, ], c(16777217, 16777219))
})

test_that("round(img, digits) keeps the geometry of a multichannel image", {
  arr <- array(c(1.26, 2.34, 3.45, 4.56, 5.67, 6.78, 7.89, 8.91), c(2, 2, 2))
  img <- mergeChannels(list(as.antsImage(arr[, , 1]), as.antsImage(arr[, , 2])))
  antsSetSpacing(img, c(2, 3))
  antsSetOrigin(img, c(11, -4))
  for (digits in c(1, -1)) {
    out <- round(img, digits)
    expect_equal(antsGetSpacing(out), c(2, 3))
    expect_equal(antsGetOrigin(out), c(11, -4))
    expect_equal(out@components, 2L)
    expect_equal(as.array(out), round(as.array(img), digits), tolerance = 1e-6)
  }
  # a value that no longer fits the pixel type takes the widening path
  u8 <- mergeChannels(list(makeImage(c(2, 2), 255, pixeltype = "unsigned char"),
    makeImage(c(2, 2), 1, pixeltype = "unsigned char")))
  antsSetSpacing(u8, c(2, 3))
  out <- round(u8, -1)
  expect_equal(antsGetSpacing(out), c(2, 3))
  expect_equal(as.array(out)[1, , ], matrix(260, 2, 2))
})

test_that("matrixToImages gives every row the same pixel type", {
  mask <- makeImage(c(2, 2), 1)
  for (mat in list(rbind(rep(3, 4), rep(16777217, 4)),
    rbind(rep(16777217, 4), rep(3, 4)))) {
    imgs <- matrixToImages(mat, mask)
    expect_equal(vapply(imgs, pixeltype, ""), c("double", "double"))
    merged <- as.array(mergeChannels(imgs))
    expect_equal(sort(unique(c(merged))), c(3, 16777217))
  }
})

test_that("jointLabelFusion keeps a label of 128 shared by unsigned char atlases", {
  set.seed(1)
  seg <- matrix(0, 12, 12)
  seg[4:9, 4:9] <- 128
  int <- as.antsImage(seg / 128 + matrix(rnorm(144, sd = 0.05), 12, 12))
  atlases <- list(antsImageClone(int), antsImageClone(int))
  labels <- list(as.antsImage(seg, pixeltype = "unsigned char"),
    as.antsImage(seg, pixeltype = "unsigned char"))
  mask <- as.antsImage(matrix(1, 12, 12))
  # 128 + 128 wrapped to 0 in the label sum, so the voxels left the mask
  out <- suppressMessages(jointLabelFusion(int, mask, atlases, rad = 1,
    labelList = labels, rSearch = 1, usecor = TRUE))
  expect_true(all(as.array(out$segmentation)[seg == 128] == 128))
  # maxLabelPlusOne works on copies, not the caller's label images
  seg2 <- seg
  seg2[4:9, 7:9] <- 2
  seg2[seg2 == 128] <- 1
  labels <- list(as.antsImage(seg2, pixeltype = "unsigned char"),
    as.antsImage(seg2, pixeltype = "unsigned char"))
  suppressMessages(jointLabelFusion(int, mask, atlases, rad = 1,
    labelList = labels, rSearch = 1, usecor = TRUE, maxLabelPlusOne = TRUE))
  expect_equal(as.array(labels[[1]]), seg2)
  expect_equal(as.array(labels[[2]]), seg2)
})

test_that("labelImageRegistration keeps large adjacent landmark labels apart", {
  lab <- matrix(0, 20, 20)
  lab[4:5, 4:5] <- 3
  lab[15:16, 5:6] <- 16777216
  lab[6:7, 15:16] <- 16777217 # the same as 16777216 in float
  img <- as.antsImage(lab, pixeltype = "unsigned int")
  prefix <- file.path(tempdir(), "lirLarge")
  on.exit(unlink(Sys.glob(paste0(prefix, "*"))))
  res <- labelImageRegistration(img, img, typeOfDeformableTransform = NULL,
    outputPrefix = prefix)
  tx <- readAntsrTransform(res$fwdtransforms[1])
  expect_equal(getAntsrTransformParameters(tx), c(1, 0, 0, 1, 0, 0),
    tolerance = 1e-4)
})

test_that("extractSlice and splitNDImageToList keep values above 2^24", {
  vals <- 16777216 + c(1, 3, 5, 7, 9, 11, 13, 15) + rep(c(0, 16), each = 8)
  for (type in c("double", "unsigned int")) {
    img <- makeImage(c(2, 2, 2, 2), vals, pixeltype = type)
    arr <- as.array(img)
    # a float copy rounded 16777217 to 16777216
    split <- splitNDImageToList(img)
    expect_equal(as.array(split[[2]]), arr[, , , 2])
    expect_equal(pixeltype(split[[2]]), type)
    for (direction in 1:4) {
      index <- rep(list(TRUE), 4)
      index[[direction]] <- 2
      expected <- do.call(`[`, c(list(arr), index))
      expect_equal(as.array(extractSlice(img, 2, direction)), expected)
    }
  }
  # the geometry is the native slice's
  img <- makeImage(c(3, 4, 5), 16777217, pixeltype = "double")
  antsSetSpacing(img, c(2, 3, 4))
  antsSetOrigin(img, c(1, -2, 7))
  s <- extractSlice(img, 2, 2)
  ref <- extractSlice(antsImageClone(img, "float"), 2, 2)
  expect_equal(dim(s), c(3, 5))
  expect_equal(antsGetSpacing(s), antsGetSpacing(ref))
  expect_equal(antsGetOrigin(s), antsGetOrigin(ref))
  expect_equal(antsGetDirection(s), antsGetDirection(ref))
  expect_true(all(as.array(s) == 16777217))
})

test_that("unary minus and Math functions keep multichannel geometry", {
  img <- mergeChannels(list(makeImage(c(2, 2), 1:4), makeImage(c(2, 2), 5:8)))
  antsSetSpacing(img, c(2, 3))
  antsSetOrigin(img, c(11, -4))
  for (out in list(-img, log1p(img), img * 2, img + img)) {
    expect_equal(antsGetSpacing(out), c(2, 3))
    expect_equal(antsGetOrigin(out), c(11, -4))
    expect_equal(out@components, 2L)
  }
  expect_equal(as.array(-img), -as.array(img))
  expect_equal(as.array(log1p(img)), log1p(as.array(img)), tolerance = 1e-6)
})

test_that("jointLabelFusion(maxLabelPlusOne = TRUE) keeps the highest label", {
  set.seed(1)
  seg <- matrix(0, 12, 12)
  seg[3:6, 3:9] <- 2
  seg[8:10, 3:9] <- 10
  int <- as.antsImage(seg / 10 + matrix(rnorm(144, sd = 0.05), 12, 12))
  labels <- list(as.antsImage(seg), as.antsImage(seg))
  mask <- as.antsImage(matrix(1, 12, 12))
  # the background voxels are outside the fusion mask, so there is no
  # synthetic background class; dropping the highest class erased label 10
  out <- suppressMessages(jointLabelFusion(int, mask, list(int, int),
    rad = 1, labelList = labels, rSearch = 1, usecor = TRUE,
    maxLabelPlusOne = TRUE))
  expect_equal(sort(unique(c(as.array(out$segmentation)))), c(0, 2, 10))
  expect_true(all(as.array(out$segmentation)[seg == 10] == 10))
  # a single foreground label used to leave no labels at all
  seg1 <- (seg > 0) * 1
  out <- suppressMessages(jointLabelFusion(int, mask, list(int, int),
    rad = 1, labelList = list(as.antsImage(seg1), as.antsImage(seg1)),
    rSearch = 1, usecor = TRUE, maxLabelPlusOne = TRUE))
  expect_equal(as.array(out$segmentation), seg1)
})

test_that("extractSlice slices multichannel images channel by channel", {
  a <- makeImage(c(3, 4, 5), as.numeric(1:60))
  b <- makeImage(c(3, 4, 5), as.numeric(101:160))
  img <- mergeChannels(list(a, b))
  # this crashed R
  s <- extractSlice(img, 2, 3)
  expect_equal(s@components, 2L)
  expect_equal(dim(s), c(3L, 4L))
  ch <- splitChannels(s)
  expect_equal(as.array(ch[[1]]), as.array(extractSlice(a, 2, 3)))
  expect_equal(as.array(ch[[2]]), as.array(extractSlice(b, 2, 3)))
  split <- splitNDImageToList(img)
  expect_length(split, 5)
  expect_equal(as.array(splitChannels(split[[2]])[[2]]), as.array(ch[[2]]))
})

test_that("multichannel images split and merge back", {
  for (size in list(c(3, 4, 5), c(3, 4, 2, 5))) {
    n <- prod(size)
    a <- makeImage(size, 16777216 + as.numeric(1:n), pixeltype = "double")
    b <- makeImage(size, as.numeric(1:n) / 7)
    img <- mergeChannels(list(a, b))
    antsSetSpacing(img, seq_along(size) + 1)
    split <- splitNDImageToList(img)
    expect_length(split, size[length(size)])
    expect_equal(split[[2]]@components, 2L)
    expect_equal(antsGetSpacing(split[[2]]), (seq_along(size) + 1)[-length(size)])
    # this gave a replacement-length error
    merged <- mergeListToNDImage(img, split)
    expect_equal(merged@components, 2L)
    expect_equal(dim(merged), size)
    expect_equal(antsGetSpacing(merged), seq_along(size) + 1)
    expect_equal(as.array(merged), as.array(img), tolerance = 1e-6)
    expect_equal(as.array(splitChannels(merged)[[1]]), as.array(a))
  }
})

test_that("jointLabelFusion handles unsigned labels above 2^31 - 1", {
  set.seed(1)
  seg <- matrix(0, 12, 12)
  seg[3:6, 3:9] <- 2
  seg[8:10, 3:9] <- 2147483648
  int <- as.antsImage((seg > 0) + (seg > 2) + matrix(rnorm(144, sd = 0.05), 12, 12))
  mask <- as.antsImage(matrix(1, 12, 12))
  run <- function(s, ...) {
    labs <- list(as.antsImage(s, pixeltype = "unsigned int"),
      as.antsImage(s, pixeltype = "unsigned int"))
    suppressMessages(jointLabelFusion(int, mask, list(int, int), rad = 1,
      labelList = labs, rSearch = 1, usecor = TRUE, ...))
  }
  # ANTs names the probability file prob-2147483648
  out <- run(seg)
  expect_setequal(out$segmentationNumbers, c(2, 2147483648))
  expect_equal(as.array(out$segmentation), seg)
  # a synthetic background class of 2147483648 is recognized
  seg2 <- seg
  seg2[seg2 == 2147483648] <- 2147483647
  out <- run(seg2, maxLabelPlusOne = TRUE)
  expect_equal(sort(unique(c(as.array(out$segmentation)))), c(0, 2, 2147483647))
  # no background label fits above the largest unsigned int
  seg3 <- seg
  seg3[seg3 == 2147483648] <- 2^32 - 1
  expect_error(run(seg3, maxLabelPlusOne = TRUE), "largest unsigned int")
})

test_that("mergeListToNDImage rejects slices that do not match", {
  img <- makeImage(c(3, 4, 2), 0)
  two <- mergeChannels(list(makeImage(c(3, 4), 1), makeImage(c(3, 4), 2)))
  three <- mergeChannels(list(makeImage(c(3, 4), 1), makeImage(c(3, 4), 2),
    makeImage(c(3, 4), 3)))
  # the third channel used to be dropped
  expect_error(mergeListToNDImage(img, list(two, three)),
    "imgList\\[\\[2\\]\\] has dimensions 3 x 4 and 3 channel")
  expect_error(mergeListToNDImage(img, list(makeImage(c(3, 4), 1),
    makeImage(c(4, 3), 1))), "All slices must match")
})

test_that("slices of an oblique image have their own origins", {
  img <- makeImage(c(3, 3, 4), as.numeric(1:36))
  th <- pi / 6
  antsSetDirection(img, matrix(c(cos(th), 0, -sin(th), 0, 1, 0,
    sin(th), 0, cos(th)), 3))
  antsSetOrigin(img, c(10, -4, 0))
  antsSetSpacing(img, c(1, 1, 4))
  # every slice reported (10, -4)
  for (k in 1:4) {
    first <- antsTransformIndexToPhysicalPoint(img, c(1, 1, k))
    expect_equal(antsGetOrigin(extractSlice(img, k, 3)), first[1:2])
    expect_equal(antsGetOrigin(splitNDImageToList(img)[[k]]), first[1:2])
  }
  # axis-aligned images keep the input's origin, as before
  aligned <- makeImage(c(3, 3, 4), 0)
  antsSetOrigin(aligned, c(10, -4, 3))
  expect_equal(antsGetOrigin(extractSlice(aligned, 3, 3)), c(10, -4))
  expect_equal(antsGetOrigin(extractSlice(aligned, 2, 1)), c(-4, 3))
  # and split followed by merge gives back the volume's header
  merged <- mergeListToNDImage(img, splitNDImageToList(img))
  expect_equal(antsGetOrigin(merged), antsGetOrigin(img))
  expect_equal(as.array(merged), as.array(img))
})

test_that("extractSlice rejects fractional or out-of-range indices", {
  img <- makeImage(c(3, 3, 4), as.numeric(1:36))
  # slice = 2.5 gave slice 2's voxels with an origin between the slices
  expect_error(extractSlice(img, 2.5, 3), "slice must be a whole number")
  expect_error(extractSlice(img, 0, 3), "slice must be a whole number from 1 to 4")
  expect_error(extractSlice(img, 5, 3), "from 1 to 4")
  expect_error(extractSlice(img, c(1, 2), 3), "slice must be")
  expect_error(extractSlice(img, 1, 2.5), "direction must be")
  expect_error(extractSlice(img, 1, 4), "direction must be")
  expect_equal(as.array(extractSlice(img, 2, 3)), as.array(img)[, , 2])
})

test_that("getNeighborhoodInMask rejects a mask of another size", {
  img <- makeImage(c(6, 4), as.numeric(1:24))
  mask <- makeImage(c(4, 4), 0)
  mask[1, 2] <- 1
  # this read the voxel at the mask's linear index, 5 instead of 7
  expect_error(getNeighborhoodInMask(img, mask, c(0, 0)),
    "mask has dimensions 4 x 4 but image has 6 x 4")
  mask6 <- makeImage(c(6, 4), 0)
  mask6[1, 2] <- 1
  expect_equal(c(getNeighborhoodInMask(img, mask6, c(0, 0))), 7)
})

test_that("mergeListToNDImage rejects slices on another grid", {
  img <- makeImage(c(3, 4, 2), 0)
  a <- makeImage(c(3, 4), 1)
  b <- makeImage(c(3, 4), 2)
  antsSetSpacing(b, c(2, 3))
  expect_error(mergeListToNDImage(img, list(a, b)), "not on the grid")
  b <- makeImage(c(3, 4), 2)
  antsSetOrigin(b, c(10, 20))
  expect_error(mergeListToNDImage(img, list(a, b)), "must be \\(0, 0\\)")
  # slices on the grid still merge, including those of an oblique stack
  b <- makeImage(c(3, 4), 2)
  expect_equal(dim(mergeListToNDImage(img, list(a, b))), c(3L, 4L, 2L))
  ob <- makeImage(c(3, 3, 4), as.numeric(1:36))
  th <- pi / 6
  antsSetDirection(ob, matrix(c(cos(th), 0, -sin(th), 0, 1, 0,
    sin(th), 0, cos(th)), 3))
  antsSetSpacing(ob, c(1, 1, 4))
  merged <- mergeListToNDImage(ob, splitNDImageToList(ob))
  expect_equal(as.array(merged), as.array(ob))
})

test_that("mergeListToNDImage measures slice offsets in voxels", {
  # a 1e-8 shift on a unit grid near 0 is no shift
  img <- makeImage(c(3, 4, 2), 0)
  a <- makeImage(c(3, 4), 1)
  b <- makeImage(c(3, 4), 2)
  antsSetOrigin(b, c(1e-8, 0))
  expect_equal(dim(mergeListToNDImage(img, list(a, b))), c(3L, 4L, 2L))
  # a 0.08 shift on a 0.01 grid at 10000 is eight voxels
  fine <- makeImage(c(3, 4, 2), 0)
  antsSetSpacing(fine, c(0.01, 0.01, 1))
  antsSetOrigin(fine, c(10000, 10000, 0))
  a <- makeImage(c(3, 4), 1)
  b <- makeImage(c(3, 4), 2)
  for (s in list(a, b)) {
    antsSetSpacing(s, c(0.01, 0.01))
    antsSetOrigin(s, c(10000, 10000))
  }
  expect_equal(dim(mergeListToNDImage(fine, list(a, b))), c(3L, 4L, 2L))
  antsSetOrigin(b, c(10000.08, 10000))
  expect_error(mergeListToNDImage(fine, list(a, b)), "not on the grid")
})

test_that("mergeListToNDImage keeps the slices' orientation", {
  rot <- matrix(c(0, 1, -1, 0), 2) # 90 degrees
  slices <- lapply(1:2, function(k) {
    s <- makeImage(c(3, 3), 0)
    s[1, 2] <- k
    antsSetDirection(s, rot)
    s
  })
  merged <- mergeListToNDImage(makeImage(c(3, 3, 2), 0), slices)
  expect_equal(antsGetDirection(merged)[1:2, 1:2], rot)
  # the voxel keeps its physical position
  p <- antsTransformIndexToPhysicalPoint(slices[[1]], c(1, 2))
  q <- antsTransformIndexToPhysicalPoint(merged, c(1, 2, 1))
  expect_equal(q[1:2], c(p))
  expect_equal(as.array(merged)[1, 2, ], c(1, 2))
})

test_that("getNeighborhoodInMask rejects a mask on another grid", {
  img <- makeImage(c(6, 4), as.numeric(1:24))
  mask <- makeImage(c(6, 4), 0)
  antsSetOrigin(mask, c(-1, 0))
  mask[3, 2] <- 1 # physical point (1, 1), where img holds 8
  # this returned 7, the image value at the mask's array index
  expect_error(getNeighborhoodInMask(img, mask, c(0, 0)), "not on the image's grid")
  onGrid <- makeImage(c(6, 4), 0)
  onGrid[2, 2] <- 1
  expect_equal(c(getNeighborhoodInMask(img, onGrid, c(0, 0))), 8)
})

test_that("getNeighborhoodInMask reads an array mask in the image's voxel space", {
  img <- makeImage(c(6, 4), as.numeric(1:24))
  antsSetSpacing(img, c(2, 3))
  antsSetOrigin(img, c(5, -5))
  m <- array(0, c(6, 4))
  m[2, 2] <- 0.5
  m[5, 3] <- NA
  expect_equal(c(getNeighborhoodInMask(img, m, c(0, 0))), 8)
  expect_equal(c(getNeighborhoodInMask(img, m > 0, c(0, 0))), 8)
  # the same as the equivalent mask image
  maskImg <- antsImageClone(img * 0)
  maskImg[2, 2] <- 1
  expect_equal(getNeighborhoodInMask(img, m > 0, c(1, 1), spatial.info = TRUE),
    getNeighborhoodInMask(img, maskImg, c(1, 1), spatial.info = TRUE))
  expect_error(getNeighborhoodInMask(img, array(1, c(4, 4)), c(0, 0)),
    "mask has dimensions 4 x 4 but image has 6 x 4")
})

test_that("matrix2timeseries reconstructs frames when time has a spatial component", {
  ref <- makeImage(c(3, 3, 2, 2), as.numeric(1:36))
  dir4 <- diag(4)
  dir4[1, 4] <- -0.5 # the fourth axis leans into x
  antsSetDirection(ref, dir4)
  mask <- makeImage(c(3, 3, 2), 1)
  mat <- timeseries2matrix(ref, mask)
  # every frame from matrixToImages() has the mask's origin; the merge check
  # expected frame 2 to be shifted by -0.5 and rejected it
  out <- matrix2timeseries(ref, mask, mat)
  expect_equal(as.array(out), as.array(ref))
  expect_equal(antsGetDirection(out), dir4)
})

test_that("getNeighborhoodInMask needs a whole radius per dimension", {
  img <- makeImage(c(5, 5), as.numeric(1:25))
  m <- img * 0
  m[2, 3] <- 1
  # a fractional radius gave one sample and rows of zeros
  expect_error(getNeighborhoodInMask(img, m, c(0.5, 0)), "whole numbers")
  expect_error(getNeighborhoodInMask(img, m, c(-1, 0)), "whole numbers")
  expect_error(getNeighborhoodInMask(img, m, 1), "2 whole numbers")
  expect_equal(dim(getNeighborhoodInMask(img, m, c(1, 0))), c(3L, 1L))
})

test_that("physical neighborhood offsets follow the image direction", {
  img <- makeImage(c(5, 5), as.numeric(1:25))
  antsSetSpacing(img, c(2, 3))
  antsSetOrigin(img, c(10, -4))
  antsSetDirection(img, matrix(c(0, 1, -1, 0), 2))
  m <- img * 0
  m[2, 3] <- 1
  n <- getNeighborhoodInMask(img, m, c(1, 1), physical.coordinates = TRUE,
    spatial.info = TRUE)
  center <- antsTransformIndexToPhysicalPoint(img, c(2, 3))
  expect_equal(c(n$indices), c(center))
  # every offset leads to the physical point of its neighbor
  vox <- getNeighborhoodInMask(img, m, c(1, 1), spatial.info = TRUE)$offsets
  for (k in seq_len(nrow(vox))) {
    expect_equal(c(center) + n$offsets[k, ],
      c(antsTransformIndexToPhysicalPoint(img, c(2, 3) + vox[k, ])))
  }
})

test_that("imageDomainToSpatialMatrix gives each voxel's physical point once", {
  img <- makeImage(c(4, 3), 0)
  antsSetSpacing(img, c(2, 3))
  antsSetOrigin(img, c(5, -2))
  antsSetDirection(img, matrix(c(0, 1, -1, 0), 2))
  m <- img * 0
  m[2, 1] <- 1 # the voxel at (5, 0)
  m[3, 2] <- 1
  sp <- imageDomainToSpatialMatrix(img, m)
  expected <- rbind(antsTransformIndexToPhysicalPoint(img, c(2, 1)),
    antsTransformIndexToPhysicalPoint(img, c(3, 2)))
  expect_equal(unname(sp), unname(expected))
  expect_equal(nrow(imageDomainToSpatialMatrix(img)), 12L)
})

test_that("grid checks measure the displacement at the far edge", {
  img <- makeImage(c(4, 256), as.numeric(1:1024))
  antsSetSpacing(img, c(0.01, 10))
  # a small rotation: within 1e-5 per direction entry, but it moves the far
  # end of the 256-voxel axis by about two voxels of the 0.01 axis
  th <- 8e-6
  rot <- matrix(c(cos(th), sin(th), -sin(th), cos(th)), 2)
  mask <- makeImage(c(4, 256), 0)
  antsSetSpacing(mask, c(0.01, 10))
  antsSetDirection(mask, rot)
  mask[1, 256] <- 1
  expect_error(getNeighborhoodInMask(img, mask, c(0, 0)), "not on the image's grid")
  a <- antsImageClone(img)
  b <- antsImageClone(img)
  antsSetDirection(b, rot)
  expect_error(mergeListToNDImage(makeImage(c(4, 256, 2), 0), list(a, b)),
    "not on the grid")
  # a rotation far below a voxel at the edge still passes
  antsSetDirection(b, matrix(c(1, 1e-9, -1e-9, 1), 2))
  expect_equal(dim(mergeListToNDImage(makeImage(c(4, 256, 2), 0), list(a, b))),
    c(4L, 256L, 2L))
})

test_that("NA in a mask image is outside the mask", {
  img <- makeImage(c(4, 1), c(10, 20, 30, 40))
  for (type in c("float", "double")) {
    mask <- makeImage(c(4, 1), c(1, NA, 0, 0), pixeltype = type)
    # the NA voxel was selected too
    expect_equal(c(getNeighborhoodInMask(img, mask, c(0, 0))), 10)
    expect_equal(c(getNeighborhoodInMask(img, as.array(mask), c(0, 0))), 10)
  }
})

test_that("crop functions keep values and labels above 2^24", {
  for (type in c("double", "unsigned int")) {
    img <- makeImage(c(6, 5), 16777216 + as.numeric(1:30), pixeltype = type)
    antsSetSpacing(img, c(2, 3))
    antsSetOrigin(img, c(10, -4))
    antsSetDirection(img, matrix(c(0, 1, -1, 0), 2))
    arr <- as.array(img)
    # a float copy rounded 16777217 to 16777216
    ci <- cropIndices(img, c(1, 1), c(3, 2))
    expect_equal(as.array(ci), arr[1:3, 1:2])
    expect_equal(pixeltype(ci), type)
    mask <- antsImageClone(img * 0)
    mask[2:4, 3:4] <- 1
    cr <- cropImage(img, mask)
    expect_equal(as.array(cr), arr[2:4, 3:4])
    expect_equal(as.array(decropImage(cr, img)), arr)
    expect_equal(as.array(cropImageCenter(img, c(2, 2))), arr[3:4, 2:3])
  }
  # the geometry is the native code's (checked on values a float holds)
  small <- makeImage(c(6, 5), as.numeric(1:30), pixeltype = "double")
  antsSetOrigin(small, c(10, -4))
  antsSetDirection(small, matrix(c(0, 1, -1, 0), 2))
  ref <- cropIndices(antsImageClone(small, "float"), c(2, 3), c(4, 4))
  out <- cropIndices(small, c(2, 3), c(4, 4))
  expect_equal(antsGetOrigin(out), antsGetOrigin(ref))
  expect_equal(antsGetDirection(out), antsGetDirection(ref))
  # a label above 2^24 is found exactly; a missing label is a clear error
  lab <- makeImage(c(6, 5), 0, pixeltype = "unsigned int")
  lab[2:3, 2:3] <- 16777217
  lab[5, 5] <- 16777216
  f <- makeImage(c(6, 5), as.numeric(1:30))
  expect_equal(dim(cropImage(f, lab, 16777217)), c(2L, 2L))
  expect_error(cropImage(f, lab, 7), "label 7 is not in labelImage")
})

test_that("grid checks see a spacing difference with a large origin", {
  ref <- makeImage(c(4, 4), 0)
  antsSetSpacing(ref, c(2^-32, 2^-32))
  antsSetOrigin(ref, c(2^20, 2^20))
  other <- antsImageClone(ref)
  antsSetSpacing(other, c(1.1 * 2^-32, 2^-32))
  # 10% of the spacing over three voxels moves the far edge 0.3 voxel
  expect_false(ANTsR:::.int_onGrid(ref, other))
  expect_true(ANTsR:::.int_onGrid(ref, antsImageClone(ref)))
})

test_that("patch masks are checked for every number of patches", {
  img <- makeImage(c(5, 5), as.numeric(1:25))
  small <- makeImage(c(3, 3), 1)
  # one patch accepted a 3 x 3 mask, "all" rejected it
  for (n in list(1, "all")) {
    expect_error(extractImagePatches(img, c(1, 1), n, maskImage = small,
      randomSeed = 1), "dimensions 3 x 3.*same dimensions")
    expect_error(extractImagePatchCoordinates(img, c(1, 1), n,
      maskImage = small, randomSeed = 1), "dimensions 3 x 3.*same dimensions")
  }
  # a mask translated by a voxel sampled the neighbouring voxel
  shifted <- makeImage(c(5, 5), 0)
  antsSetOrigin(shifted, c(-1, 0))
  shifted[3, 2] <- 1
  for (n in list(1, "all")) {
    expect_error(extractImagePatches(img, c(1, 1), n, maskImage = shifted,
      randomSeed = 1), "not on the image's grid")
    expect_error(extractImagePatchCoordinates(img, c(1, 1), n,
      maskImage = shifted, randomSeed = 1), "not on the image's grid")
  }
  onGrid <- makeImage(c(5, 5), 0)
  onGrid[2, 2] <- 1
  expect_equal(c(extractImagePatches(img, c(1, 1), "all",
    maskImage = onGrid)[[1]]), 7)
})

test_that("patch reconstruction keeps double values a float cannot hold", {
  img <- makeImage(c(4, 4), 1 + 2^-30 * (1:16), pixeltype = "double")
  mask <- makeImage(c(4, 4), 1) # float
  p <- extractImagePatches(img, c(2, 2), "all", maskImage = mask)
  expect_equal(p[[1]][1, 1], 1 + 2^-30)
  # a float mask rounded 1 + 2^-30 to 1
  rec <- reconstructImageFromPatches(p, mask, domainImageIsMask = TRUE)
  expect_equal(pixeltype(rec), "double")
  expect_identical(as.array(rec), as.array(img))
  # values a float holds keep a float output
  pf <- extractImagePatches(makeImage(c(4, 4), as.numeric(1:16)), c(2, 2), "all")
  expect_equal(pixeltype(reconstructImageFromPatches(pf, mask)), "float")
})

test_that("crop and decrop place double values where the float path does", {
  # decrop at a half-voxel offset: ITK rounds half up (row 3), round() gave
  # row 2 for double images
  full <- makeImage(c(6, 6), 0)
  for (type in c("float", "double")) {
    small <- as.antsImage(matrix(16777217, 2, 2), pixeltype = type,
      origin = c(1.5, 0))
    out <- decropImage(small, antsImageClone(full, type))
    rowsSet <- which(rowSums(as.array(out) != 0) > 0)
    expect_equal(rowsSet, 3:4, info = type)
  }
  # a cropped image reaching past the edge pastes the overlapping voxels
  small <- as.antsImage(matrix(16777217, 2, 2), pixeltype = "double",
    origin = c(5, 0))
  out <- decropImage(small, antsImageClone(full, "double"))
  expect_equal(as.array(out)[6, 1:2], c(16777217, 16777217))
  expect_equal(sum(as.array(out) != 0), 2)
  # fractional bounds: the native crop truncates them (rows 2 and 3)
  img <- makeImage(c(5, 5), 1:25)
  for (type in c("float", "double", "unsigned int")) {
    cropped <- cropIndices(antsImageClone(img, type), c(2.75, 1), c(3.25, 5))
    expect_equal(dim(cropped), c(2, 5), info = type)
    expect_equal(as.array(cropped), as.array(img)[2:3, ], info = type)
  }
})

test_that("multichannel crop and decrop work channel by channel", {
  a <- makeImage(c(6, 6), 1:36)
  b <- makeImage(c(6, 6), 101:136)
  img <- mergeChannels(list(a, b))
  lab <- makeImage(c(6, 6), 0)
  lab[2:3, 3:5] <- 1
  cropped <- cropImage(img, lab, 1)
  expect_equal(cropped@components, 2)
  channels <- splitChannels(cropped)
  expect_equal(as.array(channels[[1]]), as.array(a)[2:3, 3:5])
  expect_equal(as.array(channels[[2]]), as.array(b)[2:3, 3:5])
  full <- mergeChannels(list(a * 0, b * 0))
  back <- splitChannels(decropImage(cropped, full))
  expect_equal(as.array(back[[1]])[2:3, 3:5], as.array(a)[2:3, 3:5])
  expect_equal(as.array(back[[2]])[2:3, 3:5], as.array(b)[2:3, 3:5])
  expect_equal(sum(as.array(back[[1]])[-(2:3), ]), 0)
  expect_error(decropImage(cropped, mergeChannels(list(a, a, a))), "channel")
})

test_that("cropIndices reads the right voxels on a fine grid far from 0", {
  img <- makeImage(c(4, 4), 1:16)
  for (type in c("float", "double", "unsigned int")) {
    x <- antsImageClone(img, type)
    antsSetOrigin(x, c(2^20, 0))
    antsSetSpacing(x, c(2^-33, 1))
    cropped <- cropIndices(x, c(2, 1), c(3, 4))
    expect_equal(as.array(cropped), as.array(img)[2:3, ], info = type)
  }
})

test_that("maskImage(binarize = TRUE) leaves missing values out", {
  img <- as.antsImage(matrix(c(NA, 1, 0, -1), 2, 2))
  mask <- as.antsImage(matrix(1, 2, 2))
  out <- maskImage(img, mask, binarize = TRUE)
  expect_equal(c(as.array(out)), c(0, 1, 0, 1))
})

test_that("composeDisplacementFields keeps the grid and double values", {
  mk <- function(v) {
    as.antsImage(array(v, c(2, 6, 6)), components = TRUE,
      pixeltype = "double", origin = c(1000.12345, 0), spacing = c(0.01, 0.01))
  }
  d <- mk(1 + 2^-35)
  u <- composeDisplacementFields(d, mk(0))
  expect_identical(antsGetOrigin(u), antsGetOrigin(d))
  expect_identical(antsGetSpacing(u), antsGetSpacing(d))
  expect_true(ANTsR:::.int_onGrid(d, u))
  expect_identical(u@pixeltype, "double")
  expect_identical(as.array(u)[, 3, 3], c(1 + 2^-35, 1 + 2^-35))
})

test_that("antsApplyTransforms warps an in-memory tensor image", {
  skip_on_cran()
  # run in a subprocess: before the fix the native call crashed R
  script <- tempfile(fileext = ".R")
  on.exit(unlink(script))
  writeLines(c(
    "suppressMessages(library(ANTsR))",
    "tens <- as.antsImage(array(c(2, 0, 0, 2, 0, 2), c(6, 5, 5, 5)), components = TRUE)",
    "ref <- splitChannels(tens)[[1]]",
    "tx <- createAntsrTransform('AffineTransform', dimension = 3)",
    "out <- suppressMessages(antsApplyTransforms(ref, tens, list(tx), imagetype = 2))",
    "cat('RESULT', out@components, as.array(out)[, 3, 3, 3], '\\n')"
  ), script)
  res <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
    script, stdout = TRUE, stderr = TRUE))
  line <- grep("^RESULT", res, value = TRUE)
  expect_length(line, 1)
  expect_equal(scan(text = sub("RESULT", "", line), quiet = TRUE),
    c(6, 2, 0, 0, 2, 0, 2))
})

test_that("jointLabelFusion gives the labels for a mask with 255 foreground", {
  set.seed(1)
  seg <- matrix(0, 12, 12)
  seg[4:9, 4:9] <- 3
  int <- as.antsImage(seg / 3 + matrix(rnorm(144, sd = 0.05), 12, 12))
  atlases <- list(antsImageClone(int), antsImageClone(int))
  labels <- list(as.antsImage(seg), as.antsImage(seg))
  for (fg in c(1, 255)) {
    for (plusOne in c(FALSE, TRUE)) {
      mask <- as.antsImage(matrix(fg, 12, 12), pixeltype = "unsigned char")
      # the labels were read where the mask is 1: none for a 255 mask
      # (max() of nothing warned)
      expect_no_warning(out <- suppressMessages(jointLabelFusion(int, mask,
        atlases, rad = 1, labelList = labels, rSearch = 1, usecor = TRUE,
        maxLabelPlusOne = plusOne)))
      expect_equal(sort(unique(c(as.array(out$segmentation)))), c(0, 3),
        info = paste(fg, plusOne))
    }
  }
})

test_that("cropImage: default mask for multichannel, label grid, exact padding", {
  a <- makeImage(c(6, 6), 0)
  a[2:4, 3:5] <- 5
  img <- mergeChannels(list(a, a * 2))
  cropped <- cropImage(img)
  expect_equal(cropped@components, 2)
  expect_equal(dim(cropped), c(3, 3))
  # a label image on another grid selected the neighboring voxels
  lab <- antsImageClone(a)
  lab[lab != 0] <- 1
  antsSetOrigin(lab, c(1, 0))
  expect_error(cropImage(a, lab, 1), "grid")
  expect_error(cropImage(a, makeImage(c(5, 6), 1), 1), "dimensions")
  # padding keeps unsigned int values above 2^24
  x <- as.antsImage(matrix(16777217, 3, 3), pixeltype = "unsigned int")
  padded <- padOrCropImageToSize(x, c(5, 5))
  expect_identical(padded@pixeltype, "unsigned int")
  expect_equal(as.array(padded)[2:4, 2:4], matrix(16777217, 3, 3))
  expect_equal(sum(as.array(padded) != 0), 9)
  expect_equal(antsGetOrigin(padded),
    antsGetOrigin(iMath(antsImageClone(x, "float"), "PadImage", 1)))
})
