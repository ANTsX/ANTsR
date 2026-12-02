# An empty index (img[NULL, 1], getPixels(img, NULL, 1)) selects no voxels.
# It is deprecated: it gave a zero-length result (or set nothing) silently,
# which is almost always a mistake for img[, 1].
.warn_empty_index <- function(dimension) {
  warning(warningCondition(
    paste0(
      "an empty index for dimension ", dimension, " (e.g. img[NULL, 1]) ",
      "selects no voxels; this is deprecated and will be an error in a ",
      "future version of ANTsR. Leave the index missing (img[, 1]) to ",
      "select the whole dimension."
    ),
    class = "deprecatedWarning"
  ))
}

#' Get Pixels
#'
#' Get pixel values from an 'antsImage'.
#'
#'
#' @param x Image object of S4 class 'antsImage' to get values from.
#' @param i indices in first dimension
#' @param j indices in second dimension
#' @param k indices in third dimension
#' @param l indices in forth dimension
#' @return array of pixel values
#' @examples
#' img <- makeImage(c(10, 10), rnorm(100))
#' pixel <- getPixels(img, i = c(1, 2), j = 1)
#' @export
getPixels <- function(x, i = NA, j = NA, k = NA, l = NA) {
  subs <- list(i, j, k, l)
  # a scalar NA (the default) means the index was not given
  miss <- c(missing(i), missing(j), missing(k), missing(l)) |
    vapply(subs, .is_na_scalar, logical(1))
  .get_pixels(x, subs, miss)
}

.is_na_scalar <- function(s) {
  is.atomic(s) && length(s) == 1L && is.na(s)
}

# Subscripts passed through `...`, with a flag for each one left empty, as in
# img[, , 2]. Passing `...` on keeps the empty ones missing.
.collect_subscripts <- function(...) {
  n <- ...length()
  miss <- logical(n)
  subs <- vector("list", n)
  for (d in seq_len(n)) {
    miss[d] <- eval(call("missing", as.name(paste0("..", d))))
    if (!miss[d]) {
      v <- ...elt(d)
      if (!is.null(v)) {
        subs[[d]] <- v
      }
    }
  }
  list(subs = subs, miss = miss)
}

# Turn bracket / getPixels() subscripts into one index vector per image
# dimension. `subs` is a list of subscripts (NULL allowed) and `miss` flags
# the ones not given. A missing subscript, or a dimension past the last
# subscript, selects the whole dimension; an empty one (NULL, integer(0))
# selects no voxels (deprecated). Vectors are allowed in every dimension.
.normalize_subscripts <- function(x, subs, miss) {
  dx <- dim(x)
  ndim <- length(dx)
  n <- length(subs)
  if (n > ndim) {
    extra <- seq(ndim + 1L, n)
    if (!all(miss[extra])) {
      stop("incorrect number of subscripts: a ", ndim, "D image has ", ndim,
           " dimensions, got ", max(which(!miss)), call. = FALSE)
    }
  }
  idx <- vector("list", ndim)
  empty <- FALSE
  for (d in seq_len(ndim)) {
    if (d > n || miss[d]) {
      idx[[d]] <- seq_len(dx[d])
      next
    }
    s <- subs[[d]]
    if (length(s) == 0) {
      .warn_empty_index(d)
      empty <- TRUE
      idx[[d]] <- integer(0)
      next
    }
    if (!is.numeric(s)) {
      stop("indices must be of class 'integer' or 'numeric'")
    }
    if (anyNA(s)) {
      stop("indices must not be NA")
    }
    idx[[d]] <- s
  }
  list(idx = idx, empty = empty)
}

.get_pixels <- function(x, subs, miss) {
  norm <- .normalize_subscripts(x, subs, miss)
  if (norm$empty) {
    # the zero-length array ANTsRCore gives, without asking it for no voxels
    return(array(numeric(0), dim = lengths(norm$idx)))
  }
  ANTsRCore::antsImage_GetPixels(x, norm$idx)
}

.set_pixels <- function(x, subs, miss, value) {
  norm <- .normalize_subscripts(x, subs, miss)
  if (norm$empty) {
    # an empty index selects no voxels: nothing to set
    return(x)
  }
  returnList <- ANTsRCore::antsImage_SetPixels(x, norm$idx, value)
  if (returnList$flag > 0) {
    warning(returnList$error)
  }
  returnList$image
}

#' @title antsImageGetSet
#' @description Get and set methods for image header information
#' @name antsImageGetSet
#' @rdname antsImageGetSet
#' @usage antsGetSpacing(x)
#' @param x antsImage to access, of dimensionality \code{d}.
#' @return For \code{get} methods, vector of length \code{d} (origin, spacing) or matrix of size \code{d * d} (direction).
#' For \code{set} methods, 0 to indicate success.
#' @export
#' @examples
#' img <- makeImage(c(5, 5), rnorm(25))
#' antsGetSpacing(img)
#' antsSetSpacing(img, c(2.0, 2.0))
#' antsGetOrigin(img)
#' antsSetOrigin(img, c(0.5, 0.5))
antsGetSpacing <- function(x) {
  x <- check_ants(x)
  if (!is.antsImage(x)) {
    stop("Input must be of class 'antsImage'")
  }

  return(ANTsRCore::antsImage_GetSpacing(x))
}

#' @rdname antsImageGetSet
#' @param spacing numeric vector of length \code{d}.
#' @export
antsSetSpacing <- function(x, spacing) {
  x <- check_ants(x)
  if (!is.antsImage(x)) {
    stop("Input must be of class 'antsImage'")
  }

  if (!is.numeric(spacing)) {
    stop("spacing must be of class 'numeric'")
  }

  if (length(spacing) != length(dim(x))) {
    stop("spacing must be of same dimensions as image")
  }
  # NA/NaN were accepted and gave an image with NaN spacing; ITK refuses 0
  # and only warns about negative spacing
  if (any(!is.finite(spacing)) || any(spacing <= 0)) {
    stop("spacing must be finite and positive")
  }

  return(ANTsRCore::antsImage_SetSpacing(x, spacing))
}

#' @rdname antsImageGetSet
#' @usage antsGetOrigin(x)
#' @export
antsGetOrigin <- function(x) {
  x <- check_ants(x)
  if (!is.antsImage(x)) {
    stop("Input must be of class 'antsImage'")
  }
  return(ANTsRCore::antsImage_GetOrigin(x))
}

#' @rdname antsImageGetSet
#' @usage antsSetOrigin(x, origin)
#' @param origin numeric vector of length \code{d}.
#' @export
antsSetOrigin <- function(x, origin) {
  x <- check_ants(x)
  if (!is.antsImage(x)) {
    stop("Input must be of class 'antsImage'")
  }
  if (!is.numeric(origin)) {
    stop("origin must be of class 'numeric'")
  }

  if (length(origin) != length(dim(x))) {
    stop("origin must be of same dimensions as image")
  }
  if (any(!is.finite(origin))) {
    stop("origin must be finite")
  }

  # if (res != 0) {
  #   warning("Setting origin did not have result 0, results may be wrong")
  # }
  return(ANTsRCore::antsImage_SetOrigin(x, origin))
}

#' @rdname antsImageGetSet
#' @usage antsGetDirection(x)
#' @export
#' @examples
#' img <- makeImage(c(5, 5), rnorm(25))
#' antsGetDirection(img)
#' testthat::expect_error(antsGetDirection(as.array(img)))
antsGetDirection <- function(x) {
  x <- check_ants(x)
  if (!is.antsImage(x)) {
    stop("Input must be of class 'antsImage'")
  }
  return(ANTsRCore::antsImage_GetDirection(x))
}

#' @rdname antsImageGetSet
#' @usage antsSetDirection(x, direction)
#' @param direction matrix of size \code{d * d}.
#' @export
#' @examples
#' outimg <- makeImage(c(5, 5), rnorm(25))
#' antsGetDirection(outimg)
#' direct <- antsGetDirection(outimg)
#' antsSetDirection(outimg, direct)
#' testthat::expect_error(antsSetDirection(as.array(outimg), direct))
#' testthat::expect_error(antsSetDirection(outimg, as.numeric(direct)))
#' testthat::expect_error(antsSetDirection(outimg, diag(length(dim(outimg)) + 1)))
antsSetDirection <- function(x, direction) {
  x <- check_ants(x)
  if (!is.antsImage(x)) {
    stop("Input must be of class 'antsImage'")
  }
  # (this used to test is.array(array), i.e. the base function)
  if (!is.matrix(direction) || !is.numeric(direction)) {
    stop("direction must be a numeric matrix")
  }
  if ((dim(direction)[1] != length(dim(x))) || (dim(direction)[2] != length(dim(x)))) {
    stop("direction matrix must be of size imagedim * imagedim")
  }
  if (any(!is.finite(direction))) {
    stop("direction must be finite")
  }
  return(ANTsRCore::antsImage_SetDirection(x, direction))
}


#' Set a pixel value at an index
#'
#' Set a pixel value at an index in an 'antsImage'.
#'
#'
#' @param x Image object of S4 class 'antsImage'.
#' @param i the slowest moving index to the image
#' @param j the next slowest moving index to the image, similar for k ( 2d )
#' @param k the next slowest moving index to the image ( 3d )
#' @param l the next slowest moving index to the image ( 4d )
#' @param value the value to place at this location
#' @return array of pixel values
#' @examples
#' img <- makeImage(c(10, 10), rnorm(100))
#' antsSetPixels(img, 2, 3, value = Inf)
#'
#' @export
antsSetPixels <- function(x, i = NA, j = NA, k = NA, l = NA, value) {
  subs <- list(i, j, k, l)
  # as in getPixels(): a missing (or scalar NA) index selects the whole
  # dimension
  miss <- c(missing(i), missing(j), missing(k), missing(l)) |
    vapply(subs, .is_na_scalar, logical(1))
  .set_pixels(x, subs, miss, value)
}
