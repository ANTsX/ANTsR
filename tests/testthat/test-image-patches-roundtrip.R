# Patch extraction and reconstruction: offsets, ordering, masks and round
# trips through the public functions, using nonconstant data so that a
# misplaced voxel changes the result.

test_that("extractImagePatchCoordinates 'all' matches extractImagePatches", {
  img <- as.antsImage(array(as.numeric(1:36), c(6, 6)))
  arr <- as.array(img)
  co <- extractImagePatchCoordinates(image = img, patchSize = c(2, 2), maxNumberOfPatches = "all",
    physicalCoordinates = FALSE
  )
  expect_equal(dim(co), c(25, 2))
  expect_equal(co[1, ], c(1, 1))
  pa <- extractImagePatches(image = img, patchSize = c(2, 2), maxNumberOfPatches = "all")
  expect_length(pa, nrow(co))
  for (k in seq_len(nrow(co))) {
    expect_equal(arr[co[k, 1] + 0:1, co[k, 2] + 0:1], pa[[k]])
  }

  img3 <- as.antsImage(array(as.numeric(1:125), c(5, 5, 5)))
  arr3 <- as.array(img3)
  co3 <- extractImagePatchCoordinates(image = img3, patchSize = c(2, 2, 2), maxNumberOfPatches = "all",
    strideLength = 2, physicalCoordinates = FALSE
  )
  expect_equal(dim(co3), c(8, 3))
  expect_equal(co3[1, ], c(1, 1, 1))
  pa3 <- extractImagePatches(image = img3, patchSize = c(2, 2, 2), maxNumberOfPatches = "all", strideLength = 2)
  expect_length(pa3, nrow(co3))
  for (k in seq_len(nrow(co3))) {
    expect_equal(
      arr3[co3[k, 1] + 0:1, co3[k, 2] + 0:1, co3[k, 3] + 0:1],
      pa3[[k]]
    )
  }

  # random patches with a mask use the same index convention
  mask <- as.antsImage(array(1, c(6, 6)))
  cr <- extractImagePatchCoordinates(image = img, patchSize = c(2, 2), maxNumberOfPatches = 5,
    maskImage = mask,
    randomSeed = 1, physicalCoordinates = FALSE
  )
  pr <- extractImagePatches(image = img, patchSize = c(2, 2), maxNumberOfPatches = 5, maskImage = mask, randomSeed = 1)
  expect_equal(nrow(cr), 5)
  for (k in seq_len(nrow(cr))) {
    expect_equal(unname(arr[cr[k, 1] + 0:1, cr[k, 2] + 0:1]), pr[[k]])
  }
})

test_that("masked patches are centered on a masked voxel", {
  img <- as.antsImage(array(as.numeric(1:144), c(12, 12)))
  arr <- as.array(img)
  for (p in 2:7) {
    # patch center offset from the corner, as in cropImageFromCenterPoint()
    # (round(p / 2) - 1 rounds half to even: off-center for p = 5)
    off <- (p - 1) %/% 2
    for (v in list(c(6, 6), c(1 + off, 1 + off), c(12 - p + 1 + off, 12 - p + 1 + off))) {
      m <- array(0, c(12, 12))
      m[v[1], v[2]] <- 1
      mask <- as.antsImage(m)
      pa <- extractImagePatches(image = img, patchSize = c(p, p), maxNumberOfPatches = 1, maskImage = mask)
      expect_length(pa, 1)
      expect_equal(dim(pa[[1]]), c(p, p))
      expect_equal(pa[[1]][off + 1, off + 1], arr[v[1], v[2]], info = paste("patch size", p))
      co <- extractImagePatchCoordinates(image = img, patchSize = c(p, p), maxNumberOfPatches = 1,
        maskImage = mask, physicalCoordinates = FALSE
      )
      expect_equal(as.vector(co), v - off, info = paste("patch size", p))
      cc <- extractImagePatchCoordinates(image = img, patchSize = c(p, p), maxNumberOfPatches = 1,
        maskImage = mask, physicalCoordinates = FALSE,
        cornerCoordinates = FALSE
      )
      expect_equal(as.vector(cc), v, info = paste("patch size", p))
    }
    # a masked voxel too close to the edge for a full patch is skipped
    m <- array(0, c(12, 12))
    m[12 - p + 2 + off, 6] <- 1
    expect_length(
      extractImagePatches(image = img, patchSize = c(p, p), maxNumberOfPatches = 1, maskImage = as.antsImage(m)), 0
    )
  }
})


test_that("masked patch extraction uses the same order as unmasked 'all'", {
  # with an all-ones mask, masked extraction must give the patches in the
  # order reconstructImageFromPatches() consumes them (last index fastest,
  # as ANTsPy's np.where), so nonconstant data round-trips
  img <- as.antsImage(matrix(as.numeric(1:36), 6, 6))
  full <- as.antsImage(matrix(1, 6, 6))
  for (ps in list(c(1, 3), c(3, 3), c(2, 3))) {
    allp <- extractImagePatches(image = img, patchSize = ps, maxNumberOfPatches = "all", strideLength = 1)
    masked <- extractImagePatches(image = img, patchSize = ps, maxNumberOfPatches = 1000, maskImage = full,
      randomize = FALSE)
    expect_equal(length(masked), length(allp), info = toString(ps))
    expect_equal(masked, allp, info = toString(ps))
  }
  img3 <- as.antsImage(array(as.numeric(1:(4 * 5 * 3)), c(4, 5, 3)))
  full3 <- as.antsImage(array(1, c(4, 5, 3)))
  allp <- extractImagePatches(image = img3, patchSize = c(1, 3, 2), maxNumberOfPatches = "all", strideLength = 1)
  masked <- extractImagePatches(image = img3, patchSize = c(1, 3, 2), maxNumberOfPatches = 1000, maskImage = full3,
    randomize = FALSE)
  expect_equal(masked, allp)
})

test_that("patches and coordinates are capped identically and correspond", {
  # each returned coordinate (patch corner, 1-based index) must be the
  # corner of the patch returned at the same position
  patchAt <- function(arr, corner, ps) {
    idx <- lapply(seq_along(ps), function(d) corner[d]:(corner[d] + ps[d] - 1))
    do.call(`[`, c(list(arr), idx, list(drop = FALSE)))
  }
  check <- function(img, ps, n, mask, ...) {
    pa <- extractImagePatches(image = img, patchSize = ps, maxNumberOfPatches = n, maskImage = mask, strideLength = ...)
    co <- extractImagePatchCoordinates(image = img, patchSize = ps, maxNumberOfPatches = n, maskImage = mask,
      physicalCoordinates = FALSE, strideLength = ...)
    co <- matrix(co, ncol = length(ps))
    expect_equal(nrow(co), length(pa))
    arr <- as.array(img)
    for (i in seq_along(pa)) {
      expect_equal(array(pa[[i]], ps), array(patchAt(arr, co[i, ], ps), ps),
        info = paste("patch", i))
    }
    invisible(co)
  }

  img <- as.antsImage(matrix(as.numeric(1:100), 10, 10))
  m <- matrix(0, 10, 10)
  m[3:8, 2:7] <- 1
  mask <- as.antsImage(m)

  # reviewer case: masked, randomize = FALSE, cap = 2 (was 36 coordinates)
  co <- check(img, c(3, 3), 2, mask, randomize = FALSE)
  expect_equal(nrow(co), 2)
  check(img, c(3, 3), 5, mask, randomize = TRUE, randomSeed = 42)
  # cap larger than the number of candidate centers
  check(img, c(3, 3), 1000, mask, randomize = FALSE)
  check(img, c(3, 3), 1000, mask, randomize = TRUE, randomSeed = 1)
  # unmasked random sampling
  check(img, c(3, 3), 4, NULL, randomSeed = 3)

  img3 <- as.antsImage(array(as.numeric(1:(6 * 7 * 5)), c(6, 7, 5)))
  m3 <- array(0, c(6, 7, 5))
  m3[2:5, 3:6, 2:4] <- 1
  mask3 <- as.antsImage(m3)
  co3 <- check(img3, c(2, 3, 2), 2, mask3, randomize = FALSE)
  expect_equal(nrow(co3), 2)
  check(img3, c(2, 3, 2), 4, mask3, randomize = TRUE, randomSeed = 7)
})

test_that("masked patches round-trip through reconstructImageFromPatches()", {
  # reviewer case: an 8 x 8 image of 1:64 and nine eligible 3 x 3 patches
  img <- as.antsImage(matrix(as.numeric(1:64), 8, 8))
  arr <- as.array(img)
  m <- matrix(0, 8, 8)
  m[3:5, 3:5] <- 1
  mask <- as.antsImage(m)
  for (asArray in c(FALSE, TRUE)) {
    p <- extractImagePatches(image = img, patchSize = c(3, 3),
      maxNumberOfPatches = 9, maskImage = mask, randomize = FALSE,
      returnAsArray = asArray)
    expect_equal(if (asArray) dim(p)[1] else length(p), 9)
    r <- as.array(reconstructImageFromPatches(patches = p, domainImage = mask,
      domainImageIsMask = TRUE))
    expect_equal(r[4, 4], 28)
    covered <- 2:6
    expect_equal(r[covered, covered], arr[covered, covered])
    expect_true(all(r[-covered, ] == 0))
    expect_true(all(r[, -covered] == 0))
  }
})

test_that("'all' extraction with a mask round-trips, in 2D and 3D, any stride", {
  img <- as.antsImage(matrix(as.numeric(1:100), 10, 10))
  arr <- as.array(img)
  m <- matrix(0, 10, 10)
  m[3:8, 2:6] <- 1
  mask <- as.antsImage(m)
  for (stride in list(1, 2, c(1, 3))) {
    info <- paste("stride", toString(stride))
    p <- extractImagePatches(image = img, patchSize = c(3, 3),
      maxNumberOfPatches = "all", strideLength = stride, maskImage = mask)
    co <- extractImagePatchCoordinates(image = img, patchSize = c(3, 3),
      maxNumberOfPatches = "all", strideLength = stride, maskImage = mask,
      physicalCoordinates = FALSE, cornerCoordinates = FALSE)
    # the mask is used: every patch is centred on a masked voxel
    expect_equal(nrow(co), length(p), info = info)
    expect_true(all(m[co] == 1), info = info)
    expect_lt(length(p), length(extractImagePatches(image = img,
      patchSize = c(3, 3), maxNumberOfPatches = "all",
      strideLength = stride)))
    r <- as.array(reconstructImageFromPatches(patches = p, domainImage = mask,
      strideLength = stride, domainImageIsMask = TRUE))
    covered <- r != 0
    expect_true(any(covered), info = info)
    expect_equal(r[covered], arr[covered], info = info)
  }
  # with stride 1, the masked numeric path gives the same patches in order
  expect_equal(
    extractImagePatches(image = img, patchSize = c(3, 3),
      maxNumberOfPatches = "all", maskImage = mask),
    extractImagePatches(image = img, patchSize = c(3, 3),
      maxNumberOfPatches = 1000, maskImage = mask, randomize = FALSE)
  )

  img3 <- as.antsImage(array(as.numeric(1:(6 * 7 * 5)), c(6, 7, 5)))
  arr3 <- as.array(img3)
  m3 <- array(0, c(6, 7, 5))
  m3[2:5, 3:6, 2:4] <- 1
  mask3 <- as.antsImage(m3)
  for (stride in list(1, 2)) {
    p3 <- extractImagePatches(image = img3, patchSize = c(2, 3, 2),
      maxNumberOfPatches = "all", strideLength = stride, maskImage = mask3,
      returnAsArray = TRUE)
    r3 <- as.array(reconstructImageFromPatches(patches = p3,
      domainImage = mask3, strideLength = stride, domainImageIsMask = TRUE))
    covered <- r3 != 0
    expect_true(any(covered))
    expect_equal(r3[covered], arr3[covered])
  }
})

test_that("multi-component patches round-trip, with and without a mask", {
  a <- as.antsImage(matrix(as.numeric(1:42), 6, 7))
  b <- as.antsImage(matrix(as.numeric(101:142), 6, 7))
  img <- mergeChannels(list(a, b))
  m <- matrix(0, 6, 7)
  m[2:5, 2:6] <- 1
  mask <- as.antsImage(m)
  full <- extractImagePatches(image = img, patchSize = c(3, 2),
    maxNumberOfPatches = "all", strideLength = 1)
  r <- reconstructImageFromPatches(patches = full, domainImage = a,
    strideLength = 1)
  expect_equal(as.array(r), as.array(img))
  masked <- extractImagePatches(image = img, patchSize = c(3, 2),
    maxNumberOfPatches = "all", maskImage = mask, returnAsArray = TRUE)
  rm <- as.array(reconstructImageFromPatches(patches = masked,
    domainImage = mask, domainImageIsMask = TRUE))
  covered <- rm != 0
  expect_true(any(covered))
  expect_equal(rm[covered], as.array(img)[covered])
})

test_that("an image with a length-one axis round-trips", {
  for (sz in list(c(1, 8), c(8, 1))) {
    img <- as.antsImage(array(as.numeric(1:8), sz))
    ps <- pmin(sz, 3)
    p <- extractImagePatches(image = img, patchSize = ps,
      maxNumberOfPatches = "all", strideLength = 1)
    expect_length(p, 6)
    r <- reconstructImageFromPatches(patches = p, domainImage = img,
      strideLength = 1)
    expect_equal(dim(r), sz)
    expect_equal(as.array(r), as.array(img))
  }
  img3 <- as.antsImage(array(as.numeric(1:20), c(4, 1, 5)))
  p3 <- extractImagePatches(image = img3, patchSize = c(2, 1, 3),
    maxNumberOfPatches = "all", returnAsArray = TRUE)
  r3 <- reconstructImageFromPatches(patches = p3, domainImage = img3)
  expect_equal(as.array(r3), as.array(img3))
})

test_that("reconstruction errors when the patches don't match strideLength", {
  img <- as.antsImage(matrix(as.numeric(1:64), 8, 8))
  p <- extractImagePatches(image = img, patchSize = c(3, 3),
    maxNumberOfPatches = "all", strideLength = 1)
  # e.g. a patch size passed (positionally) where strideLength goes
  expect_error(reconstructImageFromPatches(patches = p, domainImage = img,
    strideLength = c(3, 3)),
    "36 patches.*4 patch positions")
  m <- matrix(0, 8, 8)
  m[3:5, 3:5] <- 1
  expect_error(reconstructImageFromPatches(patches = p,
    domainImage = as.antsImage(m), domainImageIsMask = TRUE),
    "36 patches.*and the mask.*9 patch positions")
  expect_error(extractImagePatches(image = img, patchSize = c(3, 3),
    maxNumberOfPatches = "all", maskImage = as.antsImage(matrix(1, 4, 4))),
    "same dimensions")
})
