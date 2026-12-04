#' Crop the center of an image.
#'
#' @param image Input ANTs image
#' @param cropSize width, height, depth (if 3-D), and time (if 4-D) of
#' the cropped image.
#'
#' @return a cropped image
#' @author Tustison NJ
#' @examples
#'
#' library( ANTsR )
#'
#' image <- antsImageRead( getANTsRData( "r16" ) )
#' croppedImage <- cropImageCenter( image, c( 64, 64 ) )
#'
#' @export
cropImageCenter <- function( image, cropSize )
{
  imageSize <- dim( image )

  if( length( imageSize ) != length( cropSize ) )
    {
    stop( "cropSize does not match image size." )
    }

  if( any( cropSize > imageSize ) )
    {
    stop( "A cropSize dimension is larger than imageSize." )
    }

  startIndex <- floor( 0.5 * ( imageSize - cropSize ) ) + 1
  endIndex <- startIndex + cropSize - 1

  croppedImage <- cropIndices( image, startIndex, endIndex )

  return( croppedImage )
}

#' Pad an image based on a factor.
#'
#' Pad image of size \code{(x, y, z)} to \code{(x', y', z')} where
#' \code{(x', y', z')} is a divisible by a user-specified factor.
#'
#' @param image Input ANTs image
#' @param factor padding factor.  Can be an integer or vector of size
#' equal to the image dimensionality.
#'
#' @return a padded image
#' @author Tustison NJ, Avants BB
#' @examples
#'
#' library( ANTsR )
#' image <- antsImageRead( getANTsRData( "r16" ) )
#' image <- cropImage( image )
#' paddedImage <- padImageByFactor( image, 4 )
#'
#' @export
padImageByFactor <- function( image, factor )
  {

  factorVector <- factor
  if( length( factor ) == 1 )
    {
    factorVector <- rep( factor, image@dimension )
    }
  if( length( factorVector ) != image@dimension )
    {
    stop( "factor must be scalar or the length of the image dimension." )
    }

  imageSize <- dim( image )
  deltaSize <- imageSize %% factorVector

  paddedSize <- imageSize
  for( i in seq.int( length( paddedSize ) ) )
    {
    if( deltaSize[i] > 0 )
      {
      paddedSize[i] <- imageSize[i] - deltaSize[i] + factorVector[i]
      }
    }

  paddedImage <- padOrCropImageToSize( image, paddedSize )

  return( paddedImage )
  }

#' Pad or crop image to a specified size
#'
#' @param image Input ANTs image
#' @param size size of the output image.
#'
#' @return a padded/cropped image
#' @author Tustison NJ
#' @examples
#'
#' library( ANTsR )
#'
#' image <- antsImageRead( getANTsRData( "r16" ) )
#' paddedImage <- padOrCropImageToSize( image, c( 333, 333 ) )
#'
#' @export
padOrCropImageToSize <- function( image, size )
  {
  imageSize <- dim( image )
  delta <- imageSize - size

  if( any( delta < 0 ) )
    {
    padSize <- ceiling( 0.5 * abs( min( delta ) ) )
    padded <- iMath( image, "PadImage", padSize )
    # iMath pads in float, which rounds values above 2^24 (unsigned 16777217
    # became 16777216): for double and unsigned int images keep the padded
    # geometry and put the exact values in its middle
    if( identical( .int_floatingPixelType( image ), "double" ) &&
      image@components == 1 )
      {
      values <- array( 0, dim = dim( padded ) )
      index <- lapply( imageSize, function( n ) padSize + seq_len( n ) )
      values <- do.call( `[<-`, c( list( values ), index,
        list( value = as.array( image ) ) ) )
      padded <- antsImageClone( as.antsImage( values,
        reference = antsImageClone( padded, "double" ) ), image@pixeltype )
      }
    image <- padded
    }
  croppedImage <- cropImageCenter( image, size )
  return( croppedImage )
  }

#' Crop a patch from an image around a center point
#'
#' @param image Input ANTs image
#' @param centerPoint Physical space coordinates of center point (vector).
#' @param patchSize Vector defining patch size.
#'
#' @return A cropped resampled patch image
#' @author Tustison NJ
#' @examples
#'
#' library( ANTsR )
#' image <- antsImageRead( getANTsRData( "r16" ) )
#' center <- c( 128, 128 )
#' patch <- cropImageFromCenterPoint( image, center, c( 64, 64 ) )
#'
#' @export
cropImageFromCenterPoint <- function( image, centerPoint, patchSize )
{
  # the centre is honoured even outside the image; the part of the patch
  # outside the image is zero
  index <- round( antsTransformPhysicalPointToIndex( image, centerPoint ) )

  # first (1-based) index of a patch centered on index; for even sizes the
  # point is the lower of the two central voxels, as in ANTsPy
  indexOffset <- as.numeric( index ) - ( patchSize - 1 ) %/% 2

  # physical location of that index (may lie outside the image, in which
  # case the out-of-image part of the patch is zero)
  spacing <- antsGetSpacing( image )
  direction <- antsGetDirection( image )
  patchOrigin <- antsGetOrigin( image ) +
    as.numeric( direction %*% ( ( indexOffset - 1 ) * spacing ) )

  # the patch is resampled into the target's pixel type: float, or double
  # for double and unsigned int images, whose values float would round
  patchImage <- makeImage( patchSize, 0, spacing = spacing,
    origin = patchOrigin, direction = direction,
    pixeltype = .int_floatingPixelType( image ) )

  return( resampleImageToTarget( image, patchImage ) )
}