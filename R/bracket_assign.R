# > getGeneric("[<-")
# standardGeneric for "[<-" defined from package "base"
# function (x, i, j, ..., value)

# Bracket assignment with numeric indices must give one subscript per image
# dimension, as for an R array: img3[, 2, ] <- v, not img3[, 2] <- v (which
# would silently overwrite a whole plane). Reading (img3[, 2]) is unchanged.
# nargs() in a `[<-` method counts x, value and every subscript, empty or not.
.check_assign_subscripts <- function(x, nsubscripts) {
  ndim <- length(dim(x))
  if (nsubscripts != ndim) {
    stop("incorrect number of subscripts: a ", ndim, "D image needs ", ndim,
         " (e.g. img[", paste(rep("", ndim), collapse = ", "), "] <- value), got ",
         nsubscripts, call. = FALSE)
  }
}

# Numeric, NULL and missing subscripts in any dimension (img[1, ] <- v,
# img3[, , 2] <- v, img[1:2, c(1, 3)] <- v) go through .set_pixels(), which
# fills a missing subscript with the whole dimension and sets nothing for an
# empty one. The subscripts can be empty in `...` too, as in img3[, , 2].
.bracket_set_method <- function(x, i, j, ..., value) {
  .check_assign_subscripts(x, nargs() - 2L)
  s <- .collect_subscripts(i, j, ...)
  .set_pixels(x, s$subs, s$miss, value)
}

# As .bracket_set_method, but img[NULL] <- value (one subscript) keeps the
# `[<-,antsImage,NULL-method` behaviour.
.bracket_set_method_null <- function(x, i, j, ..., value) {
  if (!missing(i) && is.null(i) && nargs() == 3L) {
    region <- new("antsRegion", index = integer(), size = integer())
    return(ANTsRCore::antsImage_SetRegion(x, logical(0), region, value))
  }
  .bracket_set_method(x, i, j, ..., value = value)
}

#' @rdname brackets
#' @aliases [<-,antsImage,NULL-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "NULL"),
  definition = function(x, i, j, ..., value) {
    mask <- logical(0)
    region <-
      new("antsRegion", index = integer(), size = integer())
    return(ANTsRCore::antsImage_SetRegion(x, mask, region, value))
  }
)

#' @rdname brackets
#' @aliases [<-,antsImage,logical-method
#' @examples
#' fi <- antsImageRead(getANTsRData("r16"))
#' l <- prod(dim(fi))
#' sub <- sample(c(TRUE, FALSE), size = l, replace = TRUE)
#' fi[sub] <- rnorm(sum(sub))
#' fi[, 1] <- array(10, dim = dim(fi[, 1]))
#'
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "logical"),
  definition = function(x, i, j, ..., value) {
    region <- new("antsRegion", index = integer(), size = integer())
    return(ANTsRCore::antsImage_SetRegion(x, i, region, value))
  }
)

#' @rdname brackets
#' @aliases [<-,antsImage,array-method
#' @examples
#' fi <- antsImageRead(getANTsRData("ch2", backup = TRUE))
#' fi[2, 1, 2]
#' fi[2, 1, 2] <- 4
#' fi[, 1, 2]
#' fi[, 1, 2] <- array(10, dim = dim(fi[, 1, 2]))
#' fi[2, , 2]
#' fi[2, , 2] <- array(10, dim = dim(fi[2, , 2]))
#' fi[2, 1, ]
#' # fi[2, 1, ] = array(10, dim = dim(fi[2, 1, ]))
#' fi[2, , ]
#' fi[, 1, ]
#' fi[, , 2]
#' # fi[, , 2] = array(10, dim = dim(fi[, , 2]))
#'
#' l <- prod(dim(fi))
#' sub <- sample(c(TRUE, FALSE), size = l, replace = TRUE)
#' sub <- array(sub, dim = dim(fi))
#' fi[sub] <- rnorm(sum(sub))
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "array"),
  definition = function(x, i, j, ..., value) {
    if (typeof(i) != "logical") {
      stop("'mask' provided is not of type 'logical'")
    }
    region <-
      new("antsRegion", index = integer(), size = integer())
    return(ANTsRCore::antsImage_SetRegion(x, i, region, value))
  }
)


#' @rdname brackets
#' @aliases [<-,antsImage,matrix-method
#' @examples
#' fi <- antsImageRead(getANTsRData("r16"))
#' l <- prod(dim(fi))
#' sub <- sample(c(TRUE, FALSE), size = l, replace = TRUE)
#' sub <- array(sub, dim = dim(fi))
#' fi[sub] <- rnorm(sum(sub))
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "matrix"),
  definition = function(x, i, j, ..., value) {
    if (typeof(i) != "logical") {
      stop("'mask' provided is not of type 'logical'")
    }
    region <-
      new("antsRegion", index = integer(), size = integer())
    return(ANTsRCore::antsImage_SetRegion(x, i, region, value))
  }
)

#' @rdname brackets
#' @aliases [<-,antsImage,list-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "list"),
  definition = function(x, i, j, ..., value) {
    if (is.null(i$mask)) {
      i$mask <- logical(0)
    } else if (typeof(i$mask) != "logical") {
      stop("'mask' provided is not of type 'logical'")
    }
    if (!inherits(i$region, "antsRegion")) {
      stop("'region' provided is not of class 'antsRegion'")
    }
    return(ANTsRCore::antsImage_SetRegion(x, i$mask, i$region, value))
  }
)

#' @rdname brackets
#' @aliases [<-,antsImage,antsImage-method
#' @examples
#' fi <- antsImageRead(getANTsRData("r16"))
#' fi[fi > 200] <- 200
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "antsImage"),
  definition = function(x, i, j, ..., value) {
    if (i@pixeltype != "unsigned char") {
      i <- antsImageClone(i, out_pixeltype = "unsigned char")
    }
    return(ANTsRCore::antsImage_SetByImage(x, i, value))
  }
)


#' @rdname brackets
#' @aliases [<-,antsImage,NULL,antsRegion-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "NULL", j = "antsRegion"),
  definition = function(x, i, j, ..., value) {
    mask <- logical(0)
    return(ANTsRCore::antsImage_SetRegion(x, mask, j, value))
  }
)

#' @rdname brackets
#' @aliases [<-,antsImage,logical,antsRegion-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "logical", j = "antsRegion"),
  definition = function(x, i, j, ..., value) {
    return(ANTsRCore::antsImage_SetRegion(x, i, j, value))
  }
)


#' @rdname brackets
#' @aliases [<-,antsImage,array,antsRegion-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "array", j = "antsRegion"),
  definition = function(x, i, j, ..., value) {
    if (typeof(i) != "logical") {
      stop("'mask' provided is not of type 'logical'")
    }
    return(ANTsRCore::antsImage_SetRegion(x, i, j, value))
  }
)

#' @rdname brackets
#' @aliases [<-,antsImage,matrix,antsRegion-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "matrix", j = "antsRegion"),
  definition = function(x, i, j, ..., value) {
    if (typeof(i) != "logical") {
      stop("'mask' provided is not of type 'logical'")
    }
    return(ANTsRCore::antsImage_SetRegion(x, i, j, value))
  }
)


#' @rdname brackets
#' @aliases [<-,antsImage,NULL,NULL,numeric-method
setMethod(
  f = "[<-",
  signature(
    x = "antsImage",
    i = "NULL",
    j = "NULL",
    value = "numeric"
  ),
  definition = .bracket_set_method
)

#' @rdname brackets
#' @aliases [<-,antsImage,numeric,numeric,numeric-method
#' @examples
#' fi <- antsImageRead(getANTsRData("r16"))
#' i <- sample(seq(nrow(fi)), 5)
#' i <- as.numeric(i)
#' j <- i
#' fi[i, j] <- 26.2
setMethod(
  f = "[<-",
  signature(
    x = "antsImage",
    i = "numeric",
    j = "numeric",
    value = "numeric"
  ),
  definition = .bracket_set_method
)

#' @rdname brackets
#' @aliases [<-,antsImage,numeric,NULL,numeric-method
setMethod(
  f = "[<-",
  signature(
    x = "antsImage",
    i = "numeric",
    j = "NULL",
    value = "numeric"
  ),
  definition = .bracket_set_method
)


#' @rdname brackets
#' @aliases [<-,antsImage,NULL,numeric,numeric-method
setMethod(
  f = "[<-",
  signature(
    x = "antsImage",
    i = "NULL",
    j = "numeric",
    value = "numeric"
  ),
  definition = .bracket_set_method
)


#' @rdname brackets
#' @aliases [<-,antsImage,numeric,missing,array-method
#' @examples
#' fi <- antsImageRead(getANTsRData("r16"))
#' fi[1, ] <- array(10, dim = dim(fi[1, ]))
setMethod(
  f = "[<-",
  signature(
    x = "antsImage",
    i = "numeric",
    j = "missing",
    value = "array"
  ),
  definition = .bracket_set_method
)


#' @rdname brackets
#' @aliases [<-,antsImage,missing,numeric,array-method
#' @examples
#' fi <- antsImageRead(getANTsRData("r16"))
#' fi[, 1] <- array(10, dim = dim(fi[, 1]))
setMethod(
  f = "[<-",
  signature(
    x = "antsImage",
    i = "missing",
    j = "numeric",
    value = "array"
  ),
  definition = .bracket_set_method
)


#' @rdname brackets
#' @aliases [<-,antsImage,numeric,missing,numeric-method
#' @examples
#' fi <- antsImageRead(getANTsRData("r16"))
#' fi[1, ] <- 10
setMethod(
  f = "[<-",
  signature(
    x = "antsImage",
    i = "numeric",
    j = "missing",
    value = "numeric"
  ),
  definition = .bracket_set_method
)


#' @rdname brackets
#' @aliases [<-,antsImage,missing,numeric,numeric-method
#' @examples
#' fi <- antsImageRead(getANTsRData("r16"))
#' fi[, 1] <- 10
setMethod(
  f = "[<-",
  signature(
    x = "antsImage",
    i = "missing",
    j = "numeric",
    value = "numeric"
  ),
  definition = .bracket_set_method
)

#' @rdname brackets
#' @aliases [<-,antsImage,NULL,missing,numeric-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "NULL", j = "missing", value = "numeric"),
  definition = .bracket_set_method_null
)

#' @rdname brackets
#' @aliases [<-,antsImage,missing,NULL,numeric-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "missing", j = "NULL", value = "numeric"),
  definition = .bracket_set_method
)

#' @rdname brackets
#' @aliases [<-,antsImage,missing,missing,numeric-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "missing", j = "missing", value = "numeric"),
  definition = .bracket_set_method
)

#' @rdname brackets
#' @aliases [<-,antsImage,numeric,numeric,array-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "numeric", j = "numeric", value = "array"),
  definition = .bracket_set_method
)

#' @rdname brackets
#' @aliases [<-,antsImage,numeric,NULL,array-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "numeric", j = "NULL", value = "array"),
  definition = .bracket_set_method
)

#' @rdname brackets
#' @aliases [<-,antsImage,NULL,numeric,array-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "NULL", j = "numeric", value = "array"),
  definition = .bracket_set_method
)

#' @rdname brackets
#' @aliases [<-,antsImage,NULL,NULL,array-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "NULL", j = "NULL", value = "array"),
  definition = .bracket_set_method
)

#' @rdname brackets
#' @aliases [<-,antsImage,NULL,missing,array-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "NULL", j = "missing", value = "array"),
  definition = .bracket_set_method_null
)

#' @rdname brackets
#' @aliases [<-,antsImage,missing,NULL,array-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "missing", j = "NULL", value = "array"),
  definition = .bracket_set_method
)

#' @rdname brackets
#' @aliases [<-,antsImage,missing,missing,array-method
setMethod(
  f = "[<-",
  signature(x = "antsImage", i = "missing", j = "missing", value = "array"),
  definition = .bracket_set_method
)
