#' Mask input image by mask image.
#'
#' Mask an input image by a mask image.  If the mask image has multiple labels,
#' it is possible to specify which label(s) to mask at.
#'
#'
#' @param img.in Input image.
#' @param img.mask Mask or label image.
#' @param level Level(s) at which to mask image: a single value (e.g.
#' \code{1}) or several (e.g. \code{1:3}). Voxels where \code{img.mask}
#' equals any of these values form the mask; all other voxels are outside it.
#' @param binarize If \code{FALSE} (the default), voxels inside the mask keep
#' their value from \code{img.in} and voxels outside it are set to 0. If
#' \code{TRUE}, the output is 1 where \code{img.in} is non-zero and inside the
#' mask (the intersection of the two), and 0 elsewhere (also where
#' \code{img.in} is \code{NA}). This is the same as in ANTsPy.
#' A multichannel \code{img.in} is masked channel by channel (with
#' \code{binarize = TRUE}, each channel is 1 where that channel is non-zero
#' and inside the mask); \code{img.mask} must have a single channel.
#' \code{img.mask} must be on the same grid as \code{img.in} (dimensions,
#' spacing, origin and direction), and its values are compared with
#' \code{level} exactly, as numbers (level 1.4 matches no voxel of an
#' integer label image).
#' @return An antsImage the same size as \code{img.in}.
#' @author Kandel BM and Avants B.
#' @examples
#'
#' myimg <- antsImageRead(getANTsRData("r16"))
#' mask <- getMask(myimg)
#' myimg.mask <- maskImage(myimg, mask, 3)
#' myimg.mask <- maskImage(myimg, mask)
#' seg <- kmeansSegmentation(myimg, 3)
#' myimg.mask <- maskImage(myimg, seg$segmentation, c(1, 3))
#'
#' @export maskImage
maskImage <- function(img.in, img.mask, level = 1, binarize = FALSE) {
  level <- unique(as.numeric(unlist(level)))
  img.in <- check_ants(img.in)
  img.mask <- check_ants(img.mask)
  if (img.mask@components > 1) {
    stop("img.mask must be a single-channel image")
  }
  # voxels are matched by index, so the mask must share img.in's grid: a
  # same-size mask with another origin, spacing or direction would select
  # the wrong voxels
  if (!identical(dim(img.in), dim(img.mask)) ||
    !.int_onGrid(img.in, img.mask)) {
    stop(
      "img.mask is not on the same grid (dimensions, spacing, origin and ",
      "direction) as img.in; resample it to img.in first, e.g. with ",
      "resampleImageToTarget(..., interpType = \"nearestNeighbor\")"
    )
  }
  if (img.in@components > 1) {
    # mask each channel as a scalar image and merge them back: assigning
    # through a mask on a multichannel image ignored binarize = TRUE and
    # could crash R (in ANTsRCore's antsImage_SetByImage)
    channels <- lapply(
      splitChannels(img.in), maskImage,
      img.mask = img.mask, level = level, binarize = binarize
    )
    return(mergeChannels(channels))
  }
  # one rule for one or several levels: keep img.in where the mask has any of
  # the levels and set every other voxel (including NA mask voxels) to 0.
  # The levels are compared as R numbers: comparing the antsImage with a
  # level converted it to the mask's pixel type, so level 1.4 matched label
  # 1 of an unsigned-char mask.
  inmask <- array(as.array(img.mask) %in% level[!is.na(level)],
    dim = dim(img.mask)
  )
  img.out <- antsImageClone(img.in)
  img.out[!inmask] <- 0
  if (binarize) {
    # a missing (NA) value is not known to be non-zero, so it is 0: the
    # comparison img.out != 0 is true for NA, which made it foreground
    values <- as.array(img.out)
    img.out <- as.antsImage(
      array(as.numeric(!is.na(values) & values != 0), dim = dim(values)),
      reference = img.out
    )
  }
  img.out
}
