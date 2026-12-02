mk_img <- function(seed = 1, dims = c(4, 5), lo = 0.1, hi = 0.9) {
  set.seed(seed)
  makeImage(dims, runif(prod(dims), lo, hi), spacing = rep(2, length(dims)), origin = rep(1, length(dims)))
}
arr <- function(x) as.array(x)

test_that("Math group methods match base R on arrays", {
  img <- mk_img()
  a <- arr(img)
  fns <- list(
    abs = abs, sign = sign, sqrt = sqrt, ceiling = ceiling, round = round,
    floor = floor, trunc = trunc, log10 = log10, log2 = log2, acos = acos,
    asin = asin, atan = atan, asinh = asinh, atanh = atanh, cos = cos,
    sin = sin, tan = tan, cosh = cosh, sinh = sinh, tanh = tanh,
    cospi = cospi, sinpi = sinpi, exp = exp, lgamma = lgamma, gamma = gamma,
    digamma = digamma, expm1 = expm1, log1p = log1p
  )
  for (nm in names(fns)) {
    res <- fns[[nm]](img)
    expect_s4_class(res, "antsImage")
    expect_equal(dim(res), dim(img))
    expect_equal(c(arr(res)), c(fns[[nm]](a)), tolerance = 1e-4, info = nm)
  }
  expect_equal(antsGetSpacing(sqrt(img)), c(2, 2))
  expect_equal(c(arr(acosh(img + 1))), c(acosh(a + 1)), tolerance = 1e-4)
  expect_equal(c(arr(log(img))), c(log(a)), tolerance = 1e-4)
  expect_equal(c(arr(log(img, 2))), c(log2(a)), tolerance = 1e-4)
  expect_equal(c(arr(log(img, 10))), c(log10(a)), tolerance = 1e-4)
  expect_equal(c(arr(log(img, 3))), c(log(a, 3)), tolerance = 1e-4)
  expect_equal(c(arr(tanpi(img * 0.4))), c(tanpi(a * 0.4)), tolerance = 1e-3)
  half <- makeImage(c(2, 2), c(0.5, 0.1, 0.2, 0.3))
  expect_warning(tp <- tanpi(half), "tanpi")
  expect_true(is.nan(arr(tp)[1, 1]))
  g <- gamma(makeImage(c(2, 2), c(0, 1, 2, 3)))
  expect_true(is.nan(arr(g)[1, 1]))
  expect_equal(arr(g)[2, 2], 2)
  nimg <- !makeImage(c(2, 2), c(0, 1, 2, 0))
  expect_equal(c(arr(nimg)), c(1, 0, 0, 1))
})

test_that("comparison operators across signatures", {
  img <- mk_img(2)
  img2 <- mk_img(3)
  a <- arr(img)
  a2 <- arr(img2)
  ops <- c("==", ">", "<", "!=", "<=", ">=")
  for (op in ops) {
    f <- get(op)
    expect_equal(c(arr(f(img, img2))), as.numeric(c(f(a, a2))), info = op)
    expect_equal(c(arr(f(img, 0.5))), as.numeric(c(f(a, 0.5))), info = op)
    expect_equal(c(arr(f(img, a2))), as.numeric(c(f(a, a2))), info = op)
    expect_equal(c(arr(f(a2, img))), as.numeric(c(f(a2, a))), info = op)
    expect_equal(c(arr(f(0.5, img))), as.numeric(c(f(0.5, a))), info = op)
    # vector comparison falls back to array arithmetic
    v <- rep(0.5, length(a))
    expect_equal(c(arr(f(img, v))), as.numeric(c(f(a, v))), info = op)
    expect_error(f(img, list(1)), "antsRegions")
    other <- makeImage(c(4, 5), 1)
    expect_error(f(img, other), "physical space")
  }
})

test_that("arithmetic operators across signatures", {
  img <- mk_img(4, lo = 1, hi = 3)
  img2 <- mk_img(5, lo = 1, hi = 3)
  a <- arr(img)
  a2 <- arr(img2)
  ops <- c("+", "-", "*", "/", "^", "%%", "%/%")
  for (op in ops) {
    f <- get(op)
    expect_equal(c(arr(f(img, img2))), c(f(a, a2)), tolerance = 1e-4, info = op)
    expect_equal(c(arr(f(img, 2))), c(f(a, 2)), tolerance = 1e-4, info = op)
    expect_equal(c(arr(f(2, img))), c(f(2, a)), tolerance = 1e-4, info = op)
    expect_equal(c(arr(f(img, a2))), c(f(a, a2)), tolerance = 1e-4, info = op)
    expect_equal(c(arr(f(a2, img))), c(f(a2, a)), tolerance = 1e-4, info = op)
    expect_equal(c(arr(f(img, TRUE))), c(f(a, 1)), tolerance = 1e-4, info = op)
    expect_equal(c(arr(f(TRUE, img))), c(f(1, a)), tolerance = 1e-4, info = op)
    expect_error(f(img, list(1)), "antsRegions")
    expect_error(f(list(1), img), "antsRegions")
    expect_error(f(img, makeImage(c(4, 5), 1)), "physical space")
  }
  expect_equal(c(arr(-img)), c(-a), tolerance = 1e-5)
  expect_equal(antsGetOrigin(img + img2), c(1, 1))
})

test_that("logic operators", {
  b1 <- makeImage(c(2, 3), c(0, 1, 0, 1, 1, 0))
  b2 <- makeImage(c(2, 3), c(1, 1, 0, 0, 1, 0))
  x1 <- c(arr(b1)) != 0
  x2 <- c(arr(b2)) != 0
  expect_equal(c(arr(b1 & b2)), as.numeric(x1 & x2))
  expect_equal(c(arr(b1 | b2)), as.numeric(x1 | x2))
  u1 <- antsImageClone(b1, "unsigned char")
  u2 <- antsImageClone(b2, "unsigned char")
  expect_equal(c(arr(u1 & u2)), as.numeric(x1 & x2))
  expect_equal(c(arr(u1 | u2)), as.numeric(x1 | x2))
  expect_equal(c(arr(b1 & TRUE)), as.numeric(x1))
  expect_equal(c(arr(b1 | FALSE)), as.numeric(x1))
  expect_equal(c(arr(u1 & TRUE)), as.numeric(x1))
  expect_equal(c(arr(u1 | TRUE)), rep(1, 6))
  expect_equal(c(arr(TRUE & b1)), as.numeric(x1))
  expect_equal(c(arr(b1 & 1)), as.numeric(x1))
  expect_equal(c(arr(0 | b1)), as.numeric(x1))
  m2 <- arr(b2)
  expect_equal(c(arr(b1 & m2)), as.numeric(x1 & x2))
  expect_equal(c(arr(m2 | b1)), as.numeric(x1 | x2))
  expect_error(b1 & list(1), "antsRegions")
  expect_error(list(1) | b1, "antsRegions")
  expect_error(b1 & makeImage(c(2, 3), 1, spacing = c(3, 3)), "physical space")
  expect_error(b1 | makeImage(c(2, 3), 1, spacing = c(3, 3)), "physical space")
  expect_error(b1 & "TRUE", "operations are possible")
  # Math group fallback: cumsum drops dims, so re-wrapping as an image fails
  expect_error(cumsum(b1), "as.antsImage")
})

test_that("finite checks, which and summaries", {
  img <- makeImage(c(2, 3), c(1, NA, 3, Inf, NaN, -2))
  expect_equal(c(arr(is.na(img))), c(0, 1, 0, 0, 1, 0))
  expect_true(anyNA(img))
  expect_false(anyNA(makeImage(c(2, 2), 1)))
  # NA is stored as NaN in a float image
  expect_equal(c(arr(is.nan(img))), c(0, 1, 0, 0, 1, 0))
  expect_equal(c(arr(is.infinite(img))), c(0, 0, 0, 1, 0, 0))
  expect_equal(c(arr(is.finite(img))), c(1, 0, 1, 0, 0, 1))
  b <- makeImage(c(2, 3), c(0, 1, 0, 1, 1, 0))
  expect_equal(which(b), c(2, 4, 5))
  expect_equal(nrow(which(b, arr.ind = TRUE)), 3)

  v <- makeImage(c(2, 3), c(1, 2, 3, 4, 5, 6))
  m <- makeImage(c(2, 3), c(1, 1, 1, 0, 0, 0))
  expect_equal(max(v), 6)
  expect_equal(min(v), 1)
  expect_equal(max(v, mask = m), 3)
  expect_equal(min(v, mask = m), 1)
  expect_equal(range(v), c(1, 6))
  expect_equal(sum(v), 21)
  expect_equal(prod(v), 720)
  expect_equal(sum(v, mask = m), 6)
  expect_true(suppressWarnings(any(v > 5)))
  expect_false(suppressWarnings(all(v > 5)))
  expect_equal(mean(v), 3.5)
  expect_equal(mean(v, mask = m), 2)
  expect_equal(median(v), 3.5)
  expect_equal(median(v, mask = m), 2)
  expect_equal(sort(unique(v, mask = m)), c(1, 2, 3))
  expect_equal(sd(v), sd(1:6), tolerance = 1e-6)
  expect_equal(var(v), var(1:6), tolerance = 1e-6)
  expect_equal(var(v, mask = m), 1, tolerance = 1e-6)
  expect_equal(ANTsR:::sd.default(c(1, 2, 3)), 1)
  expect_equal(ANTsR:::var.default(c(1, 2, 3)), 1)
})

test_that("S4 accessors get and set header information", {
  img <- makeImage(c(3, 4), 0)
  expect_equal(pixeltype(img), "float")
  pixeltype(img) <- "float"
  expect_equal(pixeltype(img), "float")
  expect_equal(ANTsR::components(img), 1)
  img2 <- img
  components(img2) <- 1
  expect_identical(ANTsR::components(img2), 1L)
  spacing(img) <- c(2, 3)
  expect_equal(spacing(img), c(2, 3))
  origin(img) <- c(5, 6)
  expect_equal(origin(img), c(5, 6))
  direction(img) <- diag(2)
  expect_equal(direction(img), diag(2))
  expect_error(antsSetSpacing(img, c(1, 2, 3)), "same dimensions")
  expect_error(antsSetOrigin(img, c(1, 2, 3)), "same dimensions")
  expect_error(antsSetOrigin(img, "a"), "class")
  expect_error(antsSetDirection(img, diag(3)), "imagedim")
  expect_error(antsGetSpacing(1), "antsImage")
  expect_error(antsGetOrigin(1), "antsImage")
  expect_error(antsGetDirection(1), "antsImage")
  expect_error(antsSetSpacing(1, 1), "antsImage")
  expect_error(antsSetOrigin(1, 1), "antsImage")
  expect_error(antsSetDirection(1, diag(2)), "antsImage")
})

test_that("bracket subsetting and getPixels", {
  a <- array(1:20, c(4, 5))
  img <- as.antsImage(a)
  expect_equal(img[2, 3], matrix(a[2, 3]))
  expect_equal(img[1:2, 2:3], a[1:2, 2:3])
  expect_equal(img[2, ], matrix(a[2, ], nrow = 1))
  expect_equal(img[, 3], matrix(a[, 3]))
  expect_equal(img[], a)
  expect_equal(c(img[NULL]), c(a))
  expect_equal(img[img > 15], 16:20)
  expect_equal(img[c(a) > 15], 16:20)
  expect_equal(img[a > 15], 16:20)
  expect_error(img["a"], "logical")
  expect_equal(getPixels(img, 1:2, 1), matrix(a[1:2, 1]))
  # an empty index is deprecated; it still selects no voxels
  expect_warning(getPixels(img, NULL, 1), "dimension 1 .*deprecated", class = "deprecatedWarning")
  expect_length(suppressWarnings(getPixels(img, NULL, 1)), 0)
  expect_length(suppressWarnings(getPixels(img, 1, NULL)), 0)
  expect_warning(img[NULL, 1], "deprecated")
  expect_warning(img[1, NULL], "dimension 2 .*deprecated")
  expect_error(getPixels(img, "a", 1), "indices")
  expect_error(getPixels(img, 1, "b"), "indices")

  a3 <- array(1:60, c(3, 4, 5))
  img3 <- as.antsImage(a3)
  expect_equal(c(img3[2, 3, 4]), a3[2, 3, 4])
  expect_equal(c(img3[1:2, 1:2, 1]), c(a3[1:2, 1:2, 1]))
  expect_equal(c(img3[2, 3]), c(a3[2, 3, ]))
  expect_length(suppressWarnings(getPixels(img3, 1, 1, NULL)), 0)
  expect_warning(getPixels(img3, 1, 1, NULL), "dimension 3 .*deprecated")
  expect_equal(c(getPixels(img3, 1, 1)), c(a3[1, 1, ]))
  expect_error(getPixels(img3, 1, 1, "a"), "indices")
  expect_equal(dim(img3[, , 2]), c(3, 4, 1))

  a4 <- array(1:120, c(2, 3, 4, 5))
  img4 <- as.antsImage(a4)
  expect_equal(c(img4[1, 2, 3, 4]), a4[1, 2, 3, 4])
  expect_equal(c(getPixels(img4, 1, 1, 1)), c(a4[1, 1, 1, ]))
  expect_length(suppressWarnings(getPixels(img4, 1, 1, 1, NULL)), 0)
  expect_warning(getPixels(img4, 1, 1, 1, NULL), "dimension 4 .*deprecated")
  expect_error(getPixels(img4, 1, 1, 1, "z"), "indices")
  expect_equal(c(img4[1, 1]), c(a4[1, 1, , ]))
})

test_that("assigning a number to a missing index fills the whole dimension", {
  a <- array(0, c(4, 5))
  img <- as.antsImage(a)
  img[2, ] <- 5
  a[2, ] <- 5
  expect_equal(as.array(img), a)
  img[, 3] <- 7
  a[, 3] <- 7
  expect_equal(as.array(img), a)
  expect_equal(img[, 3], matrix(a[, 3]))
  expect_equal(img[2, ], matrix(a[2, ], nrow = 1))

  a3 <- array(0, c(3, 4, 5))
  img3 <- as.antsImage(a3)
  img3[, 2, ] <- 1
  a3[, 2, ] <- 1
  expect_equal(as.array(img3), a3)
  img3[2, , 4] <- 3
  a3[2, , 4] <- 3
  expect_equal(as.array(img3), a3)
  # antsSetPixels() fills in a missing k, as getPixels() does
  antsSetPixels(img3, 1, 1, value = 9)
  a3[1, 1, ] <- 9
  expect_equal(as.array(img3), a3)
})

test_that("bracket assignment needs one subscript per image dimension", {
  a3 <- array(0, c(3, 4, 5))
  img3 <- as.antsImage(a3)
  # as for an R array; img3[, 2] <- 1 would silently overwrite a whole plane
  expect_error(img3[, 2] <- 1, "incorrect number of subscripts: a 3D image needs 3")
  expect_error(img3[1, 2] <- 1, "incorrect number of subscripts")
  expect_error(img3[1, ] <- 1, "incorrect number of subscripts")
  expect_error(img3[, 2] <- array(1, c(3, 1)), "incorrect number of subscripts")
  expect_error(img3[1, 2, 3, 4] <- 1, "incorrect number of subscripts")
  expect_equal(as.array(img3), a3)

  img <- makeImage(c(4, 5), 0)
  expect_error(img[5] <- 1, "incorrect number of subscripts: a 2D image needs 2")
  expect_error(img[1, 2, 1] <- 1, "incorrect number of subscripts")
  expect_true(all(as.array(img) == 0))

  # reading with fewer subscripts still returns the trailing dimensions
  img3 <- as.antsImage(array(1:60, c(3, 4, 5)))
  expect_equal(c(img3[2, 3]), c(array(1:60, c(3, 4, 5))[2, 3, ]))
})

test_that("assigning through an empty index is deprecated and sets nothing", {
  img <- makeImage(c(4, 5), 0)
  expect_warning(img[NULL, 1] <- 5, "dimension 1 .*deprecated", class = "deprecatedWarning")
  expect_warning(img[1, NULL] <- 5, "dimension 2 .*deprecated")
  expect_warning(
    res <- antsSetPixels(img, integer(0), 1, value = 5),
    "deprecated"
  )
  expect_true(is.antsImage(res))
  expect_true(all(as.array(img) == 0))
})

# Every combination of missing, NULL, integer(0), vector and scalar
# subscripts, one per dimension, read and assigned on a 2D and a 3D image,
# against the same subscripts on as.array(). An empty subscript gives one
# deprecation warning per empty dimension and selects no voxels.
bracket_subscript_cases <- list(
  missing = quote(expr = ),
  null = NULL,
  integer0 = integer(0),
  vector = c(3, 1),
  scalar = 2L
)

bracket_subscript_call <- function(obj, subs) {
  as.call(c(as.name("["), obj, unname(subs)))
}

capture_bracket_warnings <- function(expr) {
  warnings <- list()
  value <- withCallingHandlers(expr, warning = function(w) {
    warnings[[length(warnings) + 1L]] <<- w
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = warnings)
}

for (dims in list(c(4, 5), c(3, 4, 5))) {
  ndim <- length(dims)
  combos <- expand.grid(
    rep(list(names(bracket_subscript_cases)), ndim),
    stringsAsFactors = FALSE
  )
  test_that(paste0("bracket read and assignment with every subscript type, ",
                   ndim, "D"), {
    a <- array(as.numeric(seq_len(prod(dims))), dims)
    for (r in seq_len(nrow(combos))) {
      kinds <- unlist(combos[r, ])
      label <- paste(kinds, collapse = ", ")
      subs <- bracket_subscript_cases[kinds]
      n_empty <- sum(kinds %in% c("null", "integer0"))
      expected <- eval(as.call(c(as.list(bracket_subscript_call(quote(a), subs)),
                                 drop = FALSE)))

      # read
      img <- as.antsImage(a)
      got <- capture_bracket_warnings(eval(bracket_subscript_call(quote(img), subs)))
      expect_equal(got$value, expected, ignore_attr = "dimnames", info = label)
      expect_length(got$warnings, n_empty)
      for (w in got$warnings) {
        expect_s3_class(w, "deprecatedWarning")
      }

      # assignment, of a number and of an array the shape of the selection
      values <- list(7, array(100 + seq_along(expected), dim(expected)))
      for (value in values) {
        img <- as.antsImage(a)
        b <- a
        lhs_img <- bracket_subscript_call(quote(img), subs)
        lhs_b <- bracket_subscript_call(quote(b), subs)
        got <- capture_bracket_warnings(eval(call("<-", lhs_img, value)))
        eval(call("<-", lhs_b, value))
        expect_equal(as.array(img), b, info = paste(label, "<-", class(value)[1]))
        expect_length(got$warnings, n_empty)
      }
    }
  })
}

test_that("bracket assignment and antsSetPixels", {
  img <- makeImage(c(4, 5), 0)
  img[2, 3] <- 7
  expect_equal(as.array(img)[2, 3], 7)
  img[1, ] <- array(1, c(1, 5))
  expect_equal(as.array(img)[1, ], rep(1, 5))
  img[, 5] <- array(2, c(4, 1))
  expect_equal(as.array(img)[, 5], rep(2, 4))
  img[NULL] <- 3
  expect_true(all(as.array(img) == 3))
  img[as.array(img) == 3 & row(as.array(img)) == 1] <- 4
  expect_equal(as.array(img)[1, ], rep(4, 5))
  m <- img * 0
  m[1, 1] <- 1
  img[m] <- 9
  expect_equal(as.array(img)[1, 1], 9)
  img[c(as.array(img)) == 9] <- 10
  expect_equal(as.array(img)[1, 1], 10)
  lm <- matrix(FALSE, 4, 5)
  lm[4, 4] <- TRUE
  img[lm] <- 11
  expect_equal(as.array(img)[4, 4], 11)
  expect_error(img[matrix(1, 4, 5)] <- 1, "logical")
  la <- array(FALSE, c(4, 5))
  la[3, 3] <- TRUE
  img[la] <- 12
  expect_equal(as.array(img)[3, 3], 12)
  expect_error(img[list(mask = 1)] <- 1, "logical")
  expect_error(img[list(mask = TRUE, region = 1)] <- 1, "antsRegion")

  img2 <- antsSetPixels(makeImage(c(3, 3), 0), 1:2, 2, value = 5)
  expect_equal(as.array(img2)[1:2, 2], c(5, 5))
  img3 <- antsSetPixels(makeImage(c(3, 3, 3), 0), 1, 1, 1:3, value = 2)
  expect_equal(as.array(img3)[1, 1, ], c(2, 2, 2))
  img4 <- antsSetPixels(makeImage(c(2, 2, 2, 2), 0), 1, 1, 1, 2, value = 6)
  expect_equal(as.array(img4)[1, 1, 1, 2], 6)
  expect_error(antsSetPixels(img2, "a", 1, value = 1), "indices")
  expect_error(antsSetPixels(img2, 1, "a", value = 1), "indices")
  expect_error(antsSetPixels(img3, 1, 1, "a", value = 1), "indices")
  expect_error(antsSetPixels(img4, 1, 1, 1, "a", value = 1), "indices")
})

test_that("antsImage class methods: show, coercions, constructors", {
  img <- makeImage(c(2, 3), c(1, 2, 3, 1, 2, 3), spacing = c(2, 2))
  out <- capture.output(show(img))
  expect_true(any(grepl("Pixel Type", out)))
  expect_true(any(grepl("2x3", out)))
  tf <- tempfile(fileext = ".nii.gz")
  on.exit(unlink(tf), add = TRUE)
  antsImageWrite(img, tf)
  rd <- antsImageRead(tf)
  expect_true(any(grepl("Filename", capture.output(show(rd)))))
  m <- img > 1
  expect_equal(as.numeric(img), c(1, 2, 3, 1, 2, 3))
  expect_equal(as.numeric(img, mask = m), c(2, 3, 2, 3))
  expect_equal(as.matrix(img), matrix(c(1, 2, 3, 1, 2, 3), 2))
  expect_equal(c(as.matrix(img, mask = m)), c(2, 3, 2, 3))
  expect_error(as.matrix(makeImage(c(2, 2, 2), 1)), "dimension must be 2")
  expect_error(as.numeric(img, mask = "a"), "binary")
  expect_error(as.array(img, mask = "a"), "binary")
  expect_error(as.matrix(img, mask = "a"), "binary")
  expect_equal(as.character(img), as.character(c(1, 2, 3, 1, 2, 3)))
  expect_equal(levels(as.factor(img)), c("1", "2", "3"))
  expect_equal(levels(factor(img, levels = c("3", "2", "1"))), c("3", "2", "1"))
  expect_equal(ANTsR:::as.matrix.antsImage(img), matrix(c(1, 2, 3, 1, 2, 3), 2))
  expect_error(ANTsR:::as.matrix.antsImage(makeImage(c(2, 2, 2), 1)), "dimension must be 2")
  expect_equal(c(ANTsR:::as.array.antsImage(img, mask = m)), c(2, 3, 2, 3))
  expect_error(ANTsR:::as.matrix.antsImage(img, mask = "a"), "binary")
  expect_error(ANTsR:::as.array.antsImage(img, mask = "a"), "binary")
  ni <- new("antsImage", "float", 2)
  expect_s4_class(ni, "antsImage")
  expect_equal(ni@dimension, 2L)
  ref <- makeImage(c(2, 3), 0, spacing = c(3, 4), origin = c(1, 1))
  am <- as.antsImage(matrix(1:6, 2), reference = ref)
  expect_equal(antsGetSpacing(am), c(3, 4))
  expect_equal(antsGetOrigin(am), c(1, 1))
  aa <- as.antsImage(array(1:24, c(2, 3, 4)), spacing = c(1, 2, 3))
  expect_equal(antsGetSpacing(aa), c(1, 2, 3))
  aa2 <- as.antsImage(array(1:24, c(2, 3, 4)), reference = makeImage(c(2, 3, 4), 0, spacing = c(5, 5, 5)))
  expect_equal(antsGetSpacing(aa2), c(5, 5, 5))
  expect_true(is.antsImage(img))
  expect_false(is.antsImage(1))
})
