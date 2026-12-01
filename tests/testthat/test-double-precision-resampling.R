# antsApplyTransforms() and resampleImageToTarget() compute in double
# precision when either image is double; a double image used to be read as
# float by the native code, giving garbage values, and values were rounded to
# single precision.

identity_tx <- function() {
  tx <- tempfile(fileext = ".mat")
  writeAntsrTransform(createAntsrTransform(dimension = 2, translation = c(0, 0)), tx)
  tx
}

test_that("resampleImageToTarget keeps double precision for double images", {
  x <- 1 + 2^-30
  d <- as.antsImage(matrix(x, 20, 20), pixeltype = "double")
  tgt <- antsImageClone(makeImage(c(10, 10), 0), "double")
  r <- resampleImageToTarget(d, tgt)
  expect_equal(r@pixeltype, "double")
  expect_true(all(as.array(r) == x))
  # a float target gives a float result with the right values
  r2 <- resampleImageToTarget(antsImageClone(as.antsImage(matrix(13, 20, 20)), "double"),
    makeImage(c(10, 10), 0))
  expect_equal(r2@pixeltype, "float")
  expect_true(all(as.array(r2) == 13))
})

test_that("antsApplyTransforms keeps double precision for double images", {
  tx <- identity_tx()
  x <- 1 + 2^-30
  d <- as.antsImage(matrix(x, 10, 10), pixeltype = "double")
  fd <- antsImageClone(makeImage(c(10, 10), 0), "double")
  a <- antsApplyTransforms(fd, d, tx)
  expect_equal(a@pixeltype, "double")
  expect_true(all(as.array(a) == x))
  # double moving, float fixed: float output, not garbage
  a2 <- antsApplyTransforms(makeImage(c(10, 10), 0), d, tx)
  expect_equal(a2@pixeltype, "float")
  expect_equal(as.array(a2), array(as.numeric(as.single(x)), c(10, 10)))
  # float moving, double fixed
  a3 <- antsApplyTransforms(fd, as.antsImage(matrix(5, 10, 10)), tx)
  expect_equal(a3@pixeltype, "double")
  expect_true(all(as.array(a3) == 5))
  unlink(tx)
})

test_that("non-double images still use single precision", {
  tx <- identity_tx()
  u <- antsImageClone(as.antsImage(matrix(200, 10, 10)), "unsigned char")
  a <- antsApplyTransforms(makeImage(c(10, 10), 0), u, tx)
  expect_equal(a@pixeltype, "float")
  expect_true(all(as.array(a) == 200))
  r <- resampleImageToTarget(u, makeImage(c(5, 5), 0))
  expect_true(all(as.array(r) == 200))
  unlink(tx)
})
