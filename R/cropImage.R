#' crop a sub-image via a mask
#'
#' uses a label image to crop a smaller image from within a larger image
#'
#' @param image antsImage to crop
#' @param labelImage antsImage with label values, on the grid of
#'  \code{image} (same dimensions, spacing, origin and direction).
#'  If not supplied, estimated from data (from the first channel of a
#'  multichannel image).
#' @param label the label value to use
#' @return subimage
#' @author Brian B. Avants, Nicholas J. Tustison
#' @keywords crop
#' @examples
#'
#' fi <- antsImageRead(getANTsRData("r16"))
#' cropped <- cropImage(fi)
#' cropped <- cropImage(fi, fi, 100)
#'
#' @export cropImage
cropImage <- function(image, labelImage, label = 1) {
  image <- check_ants(image)

  if (missing(labelImage)) {
    # getMask() needs a scalar image: use the first channel of a
    # multichannel one
    labelImage <- getMask(if (image@components > 1) {
      splitChannels(image)[[1]]
    } else {
      image
    })
  }
  labelImage <- check_ants(labelImage)
  if (labelImage@components > 1) {
    stop("labelImage must have one channel.")
  }
  # the label's voxel indices are used in image, so the label image must be
  # on image's grid: a shifted label image selected the neighboring voxels
  if (!identical(as.integer(dim(labelImage)), as.integer(dim(image)))) {
    stop("labelImage has dimensions ", paste(dim(labelImage), collapse = " x "),
      " but image has ", paste(dim(image), collapse = " x "),
      "; they must be the same.")
  }
  if (!.int_onGrid(image, labelImage)) {
    stop("labelImage is not on the image's grid: its spacing, origin and ",
      "direction must match the image's. Resample it first, e.g. with ",
      "resampleImageToTarget(labelImage, image, \"nearestNeighbor\").")
  }
  # the native code works in float, which rounds image values and labels
  # above 2^24 (16777217 became 16777216, and the label 16777217 was not
  # found). For double and unsigned int images crop to the label's bounding
  # box (what the native code does) with an exact comparison instead.
  if (identical(.int_cropComputeType(image, labelImage), "double")) {
    labels <- as.array(labelImage)
    where <- which(!is.na(labels) & labels == label, arr.ind = TRUE)
    if (length(where) == 0) {
      stop("label ", format(label, scientific = FALSE),
        " is not in labelImage.")
    }
    where <- matrix(where, ncol = length(dim(labels)))
    return(cropIndices(image, apply(where, 2, min), apply(where, 2, max)))
  }
  if (image@components > 1) {
    # the native code crops scalar images: a multichannel image was read as
    # a scalar one and R crashed. Crop each channel with the same label.
    return(mergeChannels(lapply(splitChannels(image), cropImage,
      labelImage = labelImage, label = label)))
  }
  inpixeltype <- image@pixeltype
  if (image@pixeltype != "float") image <- antsImageClone(image, "float")
  if (labelImage@pixeltype != "float") {
    labelImage <- antsImageClone(labelImage, "float")
  }
  outimg <- ANTsRCore::CropImage(image, labelImage, label, 0, NULL, NULL)
  antsImageClone(outimg, inpixeltype)
}


#' crop a sub-image by image indices
#'
#' create a proper antsImage sub-image by indexing the image with indices.
#' this is similar to but different from array sub-setting in that the resulting
#' sub-image can be decropped back into its place without having to store its
#' original index locations explicitly.
#'
#' @param image antsImage to crop
#' @param lowerind vector of lower index, should be length image dimensionality
#' @param upperind vector of upper index, should be length image dimensionality
#' @return subimage
#' @author Brian B. Avants, Nicholas J. Tustison
#' @keywords crop
#' @examples
#'
#' fi <- antsImageRead(getANTsRData("r16"))
#' cropped <- cropIndices(fi, c(10, 10), c(100, 100))
#' cropped <- smoothImage(cropped, 5)
#' decropped <- decropImage(cropped, fi)
#'
#' @export cropIndices
cropIndices <- function(image, lowerind, upperind) {
  image <- check_ants(image)
  original <- image
  inpixeltype <- image@pixeltype
  if (image@pixeltype != "float") image <- antsImageClone(image, "float")
  if (image@dimension != length(lowerind) |
    image@dimension != length(upperind)) {
    stop("dimensionality and index length dont match")
  }
  if (any(lowerind < 1) |
    any(upperind > dim(image))) {
    stop("lowerind is < 1 or upperind is > dim(image)")
  }
  if (image@components == 1) {
    return(antsImageClone(
      .int_cropIndicesScalar(original, image, lowerind, upperind),
      inpixeltype
    ))
  }
  ilist <- splitChannels(image)
  olist <- splitChannels(original)
  for (k in 1:image@components) {
    ilist[[k]] <- .int_cropIndicesScalar(olist[[k]], ilist[[k]],
      lowerind, upperind)
  }
  return(antsImageClone(mergeChannels(ilist), inpixeltype))
}

# Crop one channel. The native code crops the float copy floatImage, which
# rounds values above 2^24; for double and unsigned int images keep its
# geometry but take the values from image itself.
.int_cropIndicesScalar <- function(image, floatImage, lowerind, upperind) {
  outimg <- ANTsRCore::CropImage(floatImage, floatImage, 1, 2,
    lowerind, upperind)
  if (identical(.int_floatingPixelType(image), "double")) {
    # the region the native code crops: it truncates each bound (so 2.75 to
    # 3.25 is voxels 2 and 3, where 2.75:3.25 is one value) and swaps bounds
    # given in decreasing order. These are computed from the bounds, not
    # from the cropped image's origin: mapping the origin back to an index
    # lost a voxel with an origin of 2^20 and a spacing of 2^-33.
    lower <- trunc(lowerind - 1) + 1
    upper <- trunc(upperind - 1) + 1
    index <- lapply(seq_along(lower), function(d)
      seq(min(lower[d], upper[d]), max(lower[d], upper[d])))
    stopifnot(identical(lengths(index), as.integer(dim(outimg))))
    values <- do.call(`[`, c(list(as.array(image)), index, drop = FALSE))
    outimg <- as.antsImage(values, reference = antsImageClone(outimg, "double"))
  }
  outimg
}


#' decrop a sub-image back into the full image
#'
#' the inverse function for \code{cropImage}
#'
#' @param croppedImage cropped antsImage
#' @param fullImage antsImage to put back into
#' @return decroppedImage
#' @author Brian B. Avants, Nicholas J. Tustison
#' @keywords decrop
#' @examples
#'
#' fi <- antsImageRead(getANTsRData("r16"))
#' mask <- getMask(fi)
#' cropped <- cropImage(fi, mask, 1)
#' cropped <- smoothImage(cropped, 1)
#' decropped <- decropImage(cropped, fi)
#'
#' @export decropImage
decropImage <- function(croppedImage, fullImage) {
  croppedImage <- check_ants(croppedImage)
  fullImage <- check_ants(fullImage)
  if (croppedImage@components > 1 || fullImage@components > 1) {
    # the native code pastes scalar images: multichannel images were read as
    # scalar ones and R crashed. Paste each channel; a one-channel full
    # image is the background of every channel.
    croppedChannels <- splitChannels(croppedImage)
    fullChannels <- if (fullImage@components == 1) {
      rep(list(fullImage), length(croppedChannels))
    } else {
      splitChannels(fullImage)
    }
    if (length(fullChannels) != length(croppedChannels)) {
      stop("croppedImage has ", croppedImage@components, " channel(s) and ",
        "fullImage has ", fullImage@components, "; they must be the same ",
        "(or fullImage must have one).")
    }
    return(mergeChannels(mapply(decropImage, croppedChannels, fullChannels,
      SIMPLIFY = FALSE)))
  }
  inpixeltype <- croppedImage@pixeltype
  original <- croppedImage
  originalFull <- fullImage
  if (croppedImage@pixeltype != "float") {
    croppedImage <- antsImageClone(croppedImage, "float")
  }
  if (fullImage@pixeltype != "float") {
    fullImage <- antsImageClone(fullImage, "float")
  }
  outimg <- ANTsRCore::CropImage(
    croppedImage, fullImage, 1, 1, NULL, NULL
  )
  # the native code works in float, which rounds values above 2^24. When the
  # output type can hold them (a double or unsigned int cropped image), take
  # the values from the inputs: fullImage's, with the cropped image placed at
  # the index of its origin, as the native code places it: ITK rounds half
  # a voxel up, and pastes only the voxels that fall inside fullImage.
  if (identical(.int_floatingPixelType(original), "double")) {
    corner <- .int_roundHalfUp(antsTransformPhysicalPointToIndex(originalFull,
      antsGetOrigin(original)))
    values <- as.array(originalFull)
    target <- lapply(seq_along(corner), function(d)
      corner[d] - 1 + seq_len(dim(original)[d]))
    inside <- lapply(seq_along(target), function(d)
      target[[d]] >= 1 & target[[d]] <= dim(values)[d])
    if (all(vapply(inside, any, logical(1)))) {
      source <- lapply(inside, which)
      target <- mapply(`[`, target, inside, SIMPLIFY = FALSE)
      pasted <- do.call(`[`, c(list(as.array(original)), source, drop = FALSE))
      values <- do.call(`[<-`, c(list(values), target, list(value = pasted)))
    }
    outimg <- as.antsImage(values, reference = antsImageClone(outimg, "double"))
  }
  antsImageClone(outimg, inpixeltype)
}




#' extract a slice from an image
#'
#' extract a slice from an image and return an image of dimensionality, d-1
#'
#' @param image antsImage to crop
#' @param slice which slice, integer
#' @param direction which axis, integer
#' @param collapseStrategy collapse sub-matrix.
#' 0: Collapse sub-matrix if positive definite.  Otherwise, thrown exception. Default.
#' 1: Set sub-matrix to identity.  2: Collapse if positive definite.  Otherwise,
#' set to identity.
#' @return antsImage of dimension - 1
#' @author Brian B. Avants, Nicholas J. Tustison
#' @keywords extract
#' @examples
#'
#' fi <- makeImage(c(10, 10, 10), rnorm(1000))
#' slice <- extractSlice(fi, 1, 1)
#'
#' @export extractSlice
extractSlice <- function(image, slice, direction, collapseStrategy = 0) {
  image <- check_ants(image)
  if (image@dimension < 3) stop("can't extract 1-d image")
  isWhole <- function(x) {
    is.numeric(x) && length(x) == 1 && is.finite(x) && x == round(x)
  }
  if (!isWhole(direction) || direction < 1 || direction > image@dimension) {
    stop("direction must be a whole number from 1 to ", image@dimension, ".")
  }
  # the native code truncates a fractional index while the origin below
  # used it as given, so slice = 2.5 gave slice 2's voxels at another origin
  if (!isWhole(slice) || slice < 1 || slice > dim(image)[direction]) {
    stop("slice must be a whole number from 1 to ", dim(image)[direction],
      " (the size of axis ", direction, ").")
  }
  if (collapseStrategy != 0 && collapseStrategy != 1 && collapseStrategy != 2) {
    stop("collapseStrategy must be 0, 1, or 2.")
  }
  if (image@components > 1) {
    # the native code slices scalar images: a multichannel image was sliced
    # as a scalar one, and cloning the result as multichannel crashed R
    return(mergeChannels(lapply(splitChannels(image), .int_extractSlice,
      slice = slice, direction = direction,
      collapseStrategy = collapseStrategy
    )))
  }
  .int_extractSlice(image, slice, direction, collapseStrategy)
}

# Slice a scalar image. floatImage (a float copy of image) and arr
# (as.array(image)) can be passed in so that a caller taking many slices,
# such as splitNDImageToList(), makes them once instead of once per slice.
.int_extractSlice <- function(image, slice, direction, collapseStrategy,
                              floatImage = NULL, arr = NULL) {
  if (is.null(floatImage)) {
    floatImage <- if (image@pixeltype == "float") {
      image
    } else {
      antsImageClone(image, "float")
    }
  }
  outimg <- ANTsRCore::ExtractSlice(
    floatImage, slice - 1, direction - 1, collapseStrategy
  )
  # the native code slices only float images, which rounds values above 2^24
  # (16777217 became 16777216). For double and unsigned int images keep its
  # geometry but take the values from the input itself.
  if (identical(.int_floatingPixelType(image), "double")) {
    if (is.null(arr)) arr <- as.array(image)
    index <- lapply(dim(arr), seq_len)
    index[[direction]] <- slice
    values <- do.call(`[`, c(list(arr), index, drop = FALSE))
    dim(values) <- dim(arr)[-direction]
    outimg <- as.antsImage(values, reference = antsImageClone(outimg, "double"))
  }
  outimg <- antsImageClone(outimg, image@pixeltype)
  # the native code keeps the input's origin, so every slice of an oblique
  # image had the same origin. Use the physical point of the slice's first
  # voxel (without the collapsed axis), which for an axis-aligned image is
  # the same as before.
  firstVoxel <- antsGetOrigin(image) + antsGetDirection(image)[, direction] *
    antsGetSpacing(image)[direction] * (slice - 1)
  antsSetOrigin(outimg, firstVoxel[-direction])
  outimg
}


# The floating type the native crop code would need: "double" when any of the
# images is double or unsigned int (a float copy rounds values above 2^24),
# else "float".
.int_cropComputeType <- function(...) {
  types <- vapply(list(...), .int_floatingPixelType, character(1))
  if (any(types == "double")) "double" else "float"
}

# Round a continuous index as ITK does (half up): round() rounds half to
# even, so a cropped image half a voxel off was placed one voxel away from
# where the native code puts it.
.int_roundHalfUp <- function(x) floor(x + 0.5)
