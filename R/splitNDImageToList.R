#' splitNDImageToList
#'
#' This function splits the dimensionality d input image into a list of images
#' with dimensonality d-1 by slicing the input image along its last dimension.
#'
#' @param img input image of class antsImage, last dimension will be split
#' @return output list filled with d-1 volumes of class antsImage
#' @author Pustina D, Avants B
#' @examples
#'
#' my4Dimage <- makeImage(c(5, 5, 5, 4))
#' my3Dlist <- splitNDImageToList(my4Dimage)
#'
#' @export splitNDImageToList
#'
splitNDImageToList <- function(img) {
  # check input is good
  if (!inherits(img, "antsImage")) stop("Input is not antsImage.")
  mydimv <- dim(img)
  mydim <- img@dimension
  if (img@dimension < 3) {
    stop("Input image dimensionality needs to be 3 or greater")
  }

  # put matrix to a list
  newimgs <- list()
  if (img@components > 1) {
    # split each channel once (through the scalar path below) and merge the
    # channels of each slice: slicing the multichannel image frame by frame
    # split all of its channels again for every frame
    perChannel <- lapply(splitChannels(img), splitNDImageToList)
    for (z in 1:mydimv[mydim]) {
      newimgs[[z]] <- mergeChannels(lapply(perChannel, `[[`, z))
    }
  } else {
    # the float copy for the native slicer, and for double and unsigned int
    # images the exact values, are made once rather than once per slice
    floatImg <- if (img@pixeltype == "float") img else antsImageClone(img, "float")
    arr <- if (identical(.int_floatingPixelType(img), "double")) as.array(img)
    for (z in 1:mydimv[mydim]) {
      newimgs[[z]] <- .int_extractSlice(img, z, mydim, 0,
        floatImage = floatImg, arr = arr
      )
    }
  }

  # copy headers to new images; each slice keeps the origin extractSlice gave
  # it (its first voxel): one origin for all slices misplaced the slices of
  # an oblique image
  direction <- antsGetDirection(img)[-mydim, -mydim]
  spacing <- antsGetSpacing(img)[-mydim]
  for (im in newimgs) {
    antsSetDirection(im, direction)
    antsSetSpacing(im, spacing)
  }
  return(newimgs)
}


#' mergeListToNDImage
#'
#' This function will copy a list of d-1 images into a d-dimension target image.
#' This function reverses the operation performed by \code{splitNDImageToList}.
#'
#' @param img input image of class antsImage, last dimension will be split
#' @param imgList input list to be merged back into dimension d space
#' @return output list filled with d-1 volumes of class antsImage
#' @author Pustina D, Avants B
#' @examples
#'
#' my4Dimage <- makeImage(c(5, 5, 5, 4), rnorm(5 * 5 * 5 * 4))
#' my3Dlist <- splitNDImageToList(my4Dimage)
#' my4DimageR <- mergeListToNDImage(my4Dimage, my3Dlist)
#'
#' @export mergeListToNDImage
#'
mergeListToNDImage <- function(img, imgList) {
  # check input is good
  if (!inherits(img, "antsImage")) stop("Input is not antsImage.")
  mydimv <- c(dim(imgList[[1]]), length(imgList))
  mydim <- img@dimension
  if (img@dimension < 3) {
    stop("Input image dimensionality needs to be 3 or greater")
  }
  # every slice must match the first: with more channels in a later slice
  # the extra channels were dropped
  for (i in seq_along(imgList)) {
    if (!is.antsImage(imgList[[i]])) {
      stop("imgList[[", i, "]] is not an antsImage.")
    }
    if (!identical(dim(imgList[[i]]), dim(imgList[[1]])) ||
      imgList[[i]]@components != imgList[[1]]@components) {
      stop("imgList[[", i, "]] has dimensions ",
        paste(dim(imgList[[i]]), collapse = " x "), " and ",
        imgList[[i]]@components, " channel(s), but imgList[[1]] has ",
        paste(dim(imgList[[1]]), collapse = " x "), " and ",
        imgList[[1]]@components, ". All slices must match.")
    }
  }
  if (length(dim(imgList[[1]])) != mydim - 1) {
    stop("The slices must have one dimension fewer than img.")
  }
  # the volume takes the first slice's grid, so every slice must lie on it:
  # the same spacing and direction, and its origin where the volume's last
  # axis puts it (the same origin for a time series). A slice on another
  # grid was stacked onto the first one's without notice.
  # Two conventions are accepted: every slice at the first one's origin (as
  # matrixToImages() gives the frames of a time series, also when the last
  # axis has a spatial component), or each slice at its own first voxel (as
  # extractSlice() gives for an oblique stack).
  step <- (antsGetDirection(img)[, mydim] * tail(antsGetSpacing(img), 1))[-mydim]
  others <- seq_along(imgList)[-1]
  sameOrigin <- all(vapply(others, function(i)
    .int_onGrid(imgList[[1]], imgList[[i]]), logical(1)))
  for (i in if (sameOrigin) integer(0) else others) {
    expectedOrigin <- antsGetOrigin(imgList[[1]]) + (i - 1) * step
    if (!.int_onGrid(imgList[[1]], imgList[[i]], expectedOrigin)) {
      stop("imgList[[", i, "]] is not on the grid of imgList[[1]] and img: ",
        "its spacing (", paste(signif(antsGetSpacing(imgList[[i]]), 6), collapse = ", "),
        ") or direction must match imgList[[1]]'s, and its origin (",
        paste(signif(antsGetOrigin(imgList[[i]]), 6), collapse = ", "),
        ") must be (", paste(signif(expectedOrigin, 6), collapse = ", "), ").")
    }
  }
  if (imgList[[1]]@components > 1) {
    # assemble each channel, then merge the channels: the array below holds
    # scalar slices only (multichannel slices gave a replacement-length error)
    channels <- lapply(imgList, splitChannels)
    return(mergeChannels(lapply(seq_len(imgList[[1]]@components),
      function(k) mergeListToNDImage(img, lapply(channels, `[[`, k)))))
  }

  iarr <- array(data = NA, dim = mydimv)
  for (i in 1:length(imgList))
  {
    temp <- as.array(imgList[[i]])
    if (mydim == 3) {
      iarr[, , i] <- temp
    }
    if (mydim == 4) {
      iarr[, , , i] <- temp
    }
  }
  # double when a slice needs it (as matrixToImages() gives for values above
  # 2^24): a float image rounded 16777217 to 16777216
  pixeltype <- if (any(vapply(imgList, function(x)
    identical(.int_floatingPixelType(x), "double"), logical(1)))) {
    "double"
  } else {
    "float"
  }
  iarr <- as.antsImage(iarr, pixeltype = pixeltype)
  antsCopyImageInfo(img, iarr)
  # the spatial axes take the slices' orientation, as they take their
  # spacing and origin: img's direction alone turned rotated slices
  direction <- antsGetDirection(img)
  direction[-mydim, -mydim] <- antsGetDirection(imgList[[1]])
  antsSetDirection(iarr, direction)
  antsSetSpacing(
    iarr,
    c(antsGetSpacing(imgList[[1]]), tail(antsGetSpacing(img), 1))
  )
  antsSetOrigin(
    iarr,
    c(antsGetOrigin(imgList[[1]]), tail(antsGetOrigin(img), 1))
  )
  return(iarr)
}


# Whether image (of the same size as reference) lies on the grid of
# reference, with its origin at `origin` (reference's own by default): every
# corner voxel of image must be within `tolerance` voxels of reference of
# where reference's grid puts it. Measuring displacements in voxels makes
# the check independent of where the grid sits and how fine it is, and
# measuring them at the corners accounts for the extent: separate tolerances
# on spacing and direction accepted a rotation that moved the far edge of a
# 4 x 256 grid by two voxels.
.int_onGrid <- function(reference, image, origin = antsGetOrigin(reference),
                        tolerance = 1e-3) {
  spacing <- antsGetSpacing(reference)
  direction <- antsGetDirection(reference)
  if (length(antsGetSpacing(image)) != length(spacing)) {
    return(FALSE)
  }
  # 0-based indices of the corners, one per column
  corners <- t(as.matrix(expand.grid(lapply(dim(reference) - 1,
    function(n) c(0, n)))))
  toVoxels <- direction %*% diag(spacing, length(spacing))
  # the displacement of each corner, without adding the origins to the
  # corner coordinates first: with a large origin and a fine grid that sum
  # rounded away a 10% spacing difference
  axisDifference <- antsGetDirection(image) %*%
    diag(antsGetSpacing(image), length(spacing)) - toVoxels
  displacement <- (antsGetOrigin(image) - origin) + axisDifference %*% corners
  all(abs(solve(toVoxels, displacement)) <= tolerance)
}
