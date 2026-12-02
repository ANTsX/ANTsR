# see https://github.com/klutometis/roxygen/issues/272

#' @title Extract or Replace Parts of antsImage Object
#' @description Operators acting on antsImage objects
#' to extract or replace parts.
#' @rdname brackets
#'
#' @param x antsImage
#' @param i logical or i-th dimension
#' @param j not used or j-th dimension
#' @param drop method for missing data
#' @param k not used or k-th dimension
#' @param l not used or l-th dimension
#' @param ... not used
#' @param value value to assign to the subset in assignment operator
#'
#' @aliases [,antsImage,NULL,ANY,ANY-method
#' @examples
#' fi <- antsImageRead(getANTsRData("r16"))
#' fi[, 1]
#' fi[, 2:5]
setMethod(
  "[",
  c("antsImage", "NULL", "ANY", "ANY"),
  definition = function(x, i, j, ..., drop) {
    mask <- logical(0)
    region <-
      new("antsRegion", index = integer(), size = integer())
    return(ANTsRCore::antsImage_asVector(x, mask, region))
  }
)


#' @rdname brackets
#' @aliases [,antsImage,antsImage,ANY,ANY-method
#' @examples
#' fi <- antsImageRead(getANTsRData("r16"))
#' fi[fi > 45]
setMethod(
  f = "[",
  signature(x = "antsImage", i = "antsImage", j = "ANY", "ANY"),
  definition = function(x, i, j, ..., drop) {
    i <- coerce_mask(i)
    if (typeof(i) != "logical") {
      stop("'mask' provided is not of type 'logical'")
    }
    region <- new("antsRegion", index = integer(), size = integer())
    return(ANTsRCore::antsImage_asVector(x, i, region))
  }
)

#' @rdname brackets
#' @aliases [,ANY,antsImage,ANY,ANY-method
setMethod(
  f = "[",
  signature(x = "ANY", i = "antsImage", j = "ANY", "ANY"),
  definition = function(x, i, j, ..., drop) {
    i <- coerce_mask(i)
    if (typeof(i) != "logical") {
      stop("'mask' provided is not of type 'logical'")
    }
    args <- list(x = x, i = i, ... = ..., drop = drop)
    if (!missing(j)) {
      args$j <- j
    }
    do.call("[", args)
  }
)


#' @rdname brackets
#' @aliases [,antsImage,logical,ANY,ANY-method
#' @examples
#' fi <- antsImageRead(getANTsRData("r16"))
#' arr <- c(as.array(fi) > 45)
#' fi[arr]
#' fi[1:10, 2:14]
#' fi[1:10 * 1.0, 2:14 * 1.0]
setMethod(
  f = "[",
  signature(x = "antsImage", i = "logical", j = "ANY", "ANY"),
  definition = function(x, i, j, ..., drop) {
    region <- new("antsRegion", index = integer(), size = integer())
    return(ANTsRCore::antsImage_asVector(x, i, region))
  }
)

#' @rdname brackets
#' @aliases [,antsImage,logical,ANY-method
setMethod(
  f = "[",
  signature(x = "antsImage", i = "logical", j = "ANY"),
  definition = function(x, i, j, ..., drop) {
    region <- new("antsRegion", index = integer(), size = integer())
    return(ANTsRCore::antsImage_asVector(x, i, region))
  }
)


#' @rdname brackets
#' @aliases [,antsImage,ANY,ANY,ANY-method
setMethod(
  f = "[",
  signature(x = "antsImage", i = "ANY", j = "ANY", "ANY"),
  definition = function(x, i, j, ..., drop) {
    if (typeof(i) != "logical") {
      stop("'mask' provided is not of type 'logical'")
    }
    region <-
      new("antsRegion", index = integer(), size = integer())
    return(ANTsRCore::antsImage_asVector(x, i, region))
  }
)

#' @rdname brackets
#' @aliases [,antsImage,ANY,ANY-method
setMethod(
  f = "[",
  signature(x = "antsImage", i = "ANY", j = "ANY"),
  definition = function(x, i, j, ..., drop) {
    if (typeof(i) != "logical") {
      stop("'mask' provided is not of type 'logical'")
    }
    region <-
      new("antsRegion", index = integer(), size = integer())
    return(ANTsRCore::antsImage_asVector(x, i, region))
  }
)



# Numeric, NULL and missing subscripts in any dimension (img[1, , 2:3],
# img3[, , 2], img[1, 1, NULL]) go through .get_pixels(), which fills a
# missing subscript with the whole dimension and returns an empty index's
# zero-length result in R.
.bracket_get_method <- function(x, i, j, k = NA, l = NA, ..., drop) {
  subs <- list(
    if (!missing(i)) i, if (!missing(j)) j,
    if (!missing(k)) k, if (!missing(l)) l
  )
  miss <- c(missing(i), missing(j), missing(k), missing(l))
  if (...length() > 0) {
    dots <- .collect_subscripts(...)
    subs <- c(subs, dots$subs)
    miss <- c(miss, dots$miss)
  }
  .get_pixels(x, subs, miss)
}

# As .bracket_get_method, with the generic's formals so nargs() can tell
# img[NULL] (the whole image, as before) from img[NULL, ] (an empty index).
.bracket_get_method_null <- function(x, i, j, ..., drop) {
  nsubscripts <- nargs() - 1L - (!missing(drop))
  if (!missing(i) && is.null(i) && nsubscripts == 1L) {
    region <- new("antsRegion", index = integer(), size = integer())
    return(ANTsRCore::antsImage_asVector(x, logical(0), region))
  }
  s <- .collect_subscripts(i, j, ...)
  .get_pixels(x, s$subs, s$miss)
}

#' @rdname brackets
#' @aliases [,antsImage,NULL,NULL,ANY-method
setMethod(
  f = "[",
  signature(x = "antsImage", i = "NULL", j = "NULL", "ANY"),
  definition = .bracket_get_method
)

#' @rdname brackets
#' @aliases [,antsImage,NULL,NULL-method
setMethod(
  f = "[",
  signature(x = "antsImage", i = "NULL", j = "NULL"),
  definition = .bracket_get_method
)

#' @rdname brackets
#' @aliases [,antsImage,numeric,numeric,ANY-method
setMethod(
  "[",
  signature(x = "antsImage", i = "numeric", j = "numeric", "ANY"),
  definition = .bracket_get_method
)

#' @rdname brackets
#' @aliases [,antsImage,numeric,numeric-method
setMethod(
  "[",
  signature(x = "antsImage", i = "numeric", j = "numeric"),
  definition = .bracket_get_method
)

#' @rdname brackets
#' @aliases [,antsImage,numeric,NULL,ANY-method
setMethod(
  f = "[",
  signature(x = "antsImage", i = "numeric", j = "NULL", "ANY"),
  definition = .bracket_get_method
)

#' @rdname brackets
#' @aliases [,antsImage,numeric,NULL-method
setMethod(
  f = "[",
  signature(x = "antsImage", i = "numeric", j = "NULL"),
  definition = .bracket_get_method
)

#' @rdname brackets
#' @aliases [,antsImage,NULL,numeric,ANY-method
setMethod(
  f = "[",
  signature(x = "antsImage", i = "NULL", j = "numeric", "ANY"),
  definition = .bracket_get_method
)

#' @rdname brackets
#' @aliases [,antsImage,NULL,numeric-method
setMethod(
  f = "[",
  signature(x = "antsImage", i = "NULL", j = "numeric"),
  definition = .bracket_get_method
)

#' @rdname brackets
#' @aliases [,antsImage,missing,numeric-method
setMethod(
  f = "[",
  signature(x = "antsImage", i = "missing", j = "numeric"),
  definition = .bracket_get_method
)

#' @rdname brackets
#' @aliases [,antsImage,numeric,missing-method
setMethod(
  f = "[",
  signature(x = "antsImage", i = "numeric", j = "missing"),
  definition = .bracket_get_method
)

#' @rdname brackets
#' @aliases [,antsImage,missing,missing-method
#' @examples
#' fi <- antsImageRead(getANTsRData("ch2", backup = TRUE))
#' fi[, , 2]
setMethod(
  f = "[",
  signature(x = "antsImage", i = "missing", j = "missing"),
  definition = .bracket_get_method
)


#' @rdname brackets
#' @aliases [,antsImage,NULL,missing-method
setMethod(
  f = "[",
  signature(x = "antsImage", i = "NULL", j = "missing"),
  definition = .bracket_get_method_null
)

#' @rdname brackets
#' @aliases [,antsImage,missing,NULL-method
setMethod(
  f = "[",
  signature(x = "antsImage", i = "missing", j = "NULL"),
  definition = .bracket_get_method_null
)

#' @rdname subset
#' @title Subsetting antsImage Objects
#' @description Returns subsets of antsImage objects as vectors
#'
#' @param x antsImage object
#' @param subset logical expression of subset
#' @param ... further arguments to be passed to or from other methods.
#'
#' @export
#' @method subset antsImage
subset.antsImage <- function(x, subset, ...) {
  if (is.antsImage(subset)) {
    subset <- c(coerce_mask(subset))
  }
  x <- as.array(x)
  base::subset(x = x, subset = subset, ...)
}
