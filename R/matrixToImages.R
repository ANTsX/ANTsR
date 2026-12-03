#' Convert rows of a matrix to images
#'
#' Unmasks rows of a matrix and writes as images.
#'
#'
#' @param dataMatrix A matrix such as that created by \code{imagesToMatrix}.
#' @param mask An \code{antsImage} containing a binary mask.
#' Rows of the matrix
#' are unmasked and written as images. The mask defines the output image space.
#' @return a list of images, one per row of \code{dataMatrix}, of pixel type
#' \code{"float"} (\code{"double"} for a double or unsigned int mask, or
#' for a row with a value beyond 2^24 in magnitude) whatever the pixel
#' type of the mask.
#' @author Cook PA
#' @seealso \code{\link{imagesToMatrix}, \link{getMask}}
#' @examples
#' \dontrun{
#' # mat = matrixToImages( aMat, mask )
#' }
#'
#' @export matrixToImages
matrixToImages <- function(dataMatrix, mask) {
  # Writes rows of a matrix to 3D images.  mask should be an antsImage of the
  # correct dimensions and physical space
  mask <- check_ants(mask)
  error_not_antsImage(mask, "mask")

  numImages <- nrow(dataMatrix)
  numVoxelsInMatrix <- ncol(dataMatrix)
  numVoxelsInMask <- sum(mask > 0.5)
  if (numVoxelsInMatrix != numVoxelsInMask) {
    stop(paste(
      "Number of masked voxels", numVoxelsInMask, " do not match data",
      numVoxelsInMatrix
    ))
  }
  imagelist <- list()
  for (i in 1:numImages) {
    # the mask gives only the geometry: an integer mask would truncate the
    # values (e.g. probabilities to 0), so use float, or double for a
    # double or unsigned int mask or for values beyond 2^24 (float would
    # round them), whatever the mask's pixel type
    img <- antsImageClone(
      mask, .int_floatingPixelType(mask, dataMatrix[i, ])
    )
    img[mask > 0.5] <- dataMatrix[i, ]
    imagelist[[i]] <- img
  }
  return(imagelist)
}
