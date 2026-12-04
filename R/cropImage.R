#' crop a sub-image via a mask
#'
#' uses a label image to crop a smaller image from within a larger image
#'
#' @param image antsImage to crop
#' @param labelImage antsImage with label values.
#'  If not supplied, estimated from data.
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
    labelImage <- getMask(image)
  }
  labelImage <- check_ants(labelImage)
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
    return(antsImageClone(ANTsRCore::CropImage(
      image, image, 1, 2, lowerind, upperind
    ), inpixeltype))
  }
  ilist <- splitChannels(image)
  for (k in 1:image@components) {
    ilist[[k]] <- ANTsRCore::CropImage(
      ilist[[k]], ilist[[k]], 1, 2,
      lowerind, upperind
    )
  }
  return(antsImageClone(mergeChannels(ilist), inpixeltype))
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
  inpixeltype <- croppedImage@pixeltype
  if (croppedImage@pixeltype != "float") {
    croppedImage <- antsImageClone(croppedImage, "float")
  }
  if (fullImage@pixeltype != "float") {
    fullImage <- antsImageClone(fullImage, "float")
  }
  outimg <- ANTsRCore::CropImage(
    croppedImage, fullImage, 1, 1, NULL, NULL
  )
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
