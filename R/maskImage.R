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
  # the levels and set every other voxel to 0. (Several levels used to start
  # from img.in * 0, which keeps NA outside the mask, so binarize = TRUE
  # turned it into 1.) The levels are joined with a logical OR, not summed:
  # the comparisons are unsigned-char images, so a sum of 256 matches wraps
  # to 0 and would drop those voxels from the mask.
  inmask <- img.mask == level[1]
  for (mylevel in level[-1]) {
    inmask <- inmask | (img.mask == mylevel)
  }
  img.out <- antsImageClone(img.in)
  img.out[inmask == 0] <- 0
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
