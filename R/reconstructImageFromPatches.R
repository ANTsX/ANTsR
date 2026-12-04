#' Reconstruct image from a list of patches.
#'
#' @param patches List or array of patches defining an image.  Patches are assumed
#' to have the same format as returned by \code{extractImagePatches}.
#' @param domainImage Image or mask to define the geometric information of the
#' reconstructed image.  If this is a mask image, the reconstruction will only
#' use patches in the mask.
#' @param strideLength Defines the sequential patch overlap for
#' \code{maxNumberOfPatches = all}.  Can be a image-dimensional vector or a scalar.
#' Must be the \code{strideLength} passed to \code{extractImagePatches()};
#' an error is raised when the number of patches does not match it.
#' @param domainImageIsMask boolean specifying whether the domain image is a
#' mask used to limit the region of reconstruction from the patches.  The
#' patches are then those from \code{extractImagePatches( image, patchSize,
#' "all", strideLength = strideLength, maskImage = domainImage )}.
#'
#' @return an ANTs image with the geometry of \code{domainImage}.  Its pixel
#' type is \code{"float"}, or \code{"double"} when \code{domainImage} is
#' double or unsigned int or a patch value cannot be stored exactly in a
#' float (e.g. beyond 2^24, or 1 + 2^-30), so a mask of any type does not
#' truncate or round the patch values.  An empty
#' list of patches (with \code{domainImageIsMask = TRUE}) gives an image of
#' zeros, with the number of channels \code{extractImagePatches()} recorded
#' on the list.
#' @author Tustison NJ
#' @examples
#'
#' library( ANTsR )
#'
#' image <- antsImageRead( getANTsRData( "r16" ) )
#' patchSet <- extractImagePatches( image, c( 64, 64 ), "all", c( 8, 8 ) )
#' imageReconstructed <-
#'   reconstructImageFromPatches( patchSet, image, c( 8, 8 ) )
#' testthat::expect_equal(as.array(image), as.array(imageReconstructed))
#' rm(image); gc()
#' rm(patchSet); gc()
#' rm(imageReconstructed); gc()
#' @export
reconstructImageFromPatches <- function( patches, domainImage,
  strideLength = 1, domainImageIsMask = FALSE )
{
  imageSize <- dim( domainImage )
  dimensionality <- length( imageSize )

  if( dimensionality != 2 && dimensionality != 3 )
    {
    stop( "Unsupported dimensionality." )
    }

  isListPatches <- is.list( patches )

  # the domain image (or mask) gives only the geometry: the output is
  # floating point so the averaged patch values are kept: double for a
  # double or unsigned int domain image, or for patch values a float cannot
  # hold exactly (labels beyond 2^24, or values such as 1 + 2^-30 from a
  # double image, which a float mask rounded to 1), whatever the mask's
  # pixel type
  patchesFitFloat <- if( isListPatches )
    all( vapply( patches, .int_fitsInFloat, logical( 1 ) ) )
    else .int_fitsInFloat( patches )
  outputPixelType <- if( patchesFitFloat )
    .int_floatingPixelType( domainImage ) else "double"
  # (as.antsImage( reference = ) would take the reference's pixel type)
  asOutputImage <- function( array, components )
    {
    as.antsImage( array, pixeltype = outputPixelType,
      spacing = antsGetSpacing( domainImage ),
      origin = antsGetOrigin( domainImage ),
      direction = antsGetDirection( domainImage ),
      components = components > 1 )
    }

  if( isListPatches && length( patches ) == 0 )
    {
    # e.g. extractImagePatches() with a mask in which no patch fits; the
    # patch size is unknown, so there is nothing to check against
    if( !domainImageIsMask )
      {
      stop( "patches is an empty list." )
      }
    # extractImagePatches() records the dimensions of a patch on an empty
    # list, so a multi-channel image keeps its channels
    patchDimension <- attr( patches, "patchDimension" )
    # with the recorded patch size, check that this mask really has no patch
    # positions: with another mask the empty list is the wrong input, as it
    # is for an empty array of patches
    if( length( patchDimension ) >= dimensionality )
      {
      corners <- .patchGridCorners( imageSize,
        patchDimension[seq_len( dimensionality )], strideLength,
        maskArray = as.array( domainImage ) )
      if( nrow( corners ) > 0 )
        {
        stop( "There are 0 patches, but strideLength = ",
          paste( strideLength, collapse = " x " ), " and the mask give ",
          nrow( corners ), " patch positions. Use the strideLength ",
          "(and mask) that were passed to extractImagePatches().",
          call. = FALSE )
        }
      }
    components <- if( length( patchDimension ) > dimensionality )
      patchDimension[dimensionality + 1] else 1
    if( components == 1 )
      {
      return( asOutputImage( array( 0, dim = imageSize ), 1 ) )
      }
    return( asOutputImage( array( 0, dim = c( components, imageSize ) ),
      components ) )
    }

  patchSize <- c()
  numberOfImageComponents <- 1
  if( isListPatches )
    {
    patchDimension <- dim( patches[[1]] )
    # each patch is flattened before it is added, so a patch of another shape
    # would be recycled across the patch instead of raising an error
    sameShape <- vapply( patches, function( p ) identical( dim( p ),
      patchDimension ), logical( 1 ) )
    if( !all( sameShape ) )
      {
      bad <- which( !sameShape )[1]
      stop( "patches[[", bad, "]] has dimensions ",
        paste( dim( patches[[bad]] ), collapse = " x " ), ", but patches[[1]] has ",
        paste( patchDimension, collapse = " x " ),
        ". All patches must have the same dimensions.", call. = FALSE )
      }
    patchSize <- patchDimension[1:dimensionality]
    if( length( patchDimension ) > dimensionality )
      {
      numberOfImageComponents <- patchDimension[dimensionality + 1]
      }
    } else {
    patchDimension <- dim( patches )
    patchSize <- patchDimension[2:( 2 + dimensionality - 1 )]
    if( length( patchDimension ) > dimensionality + 1 )
      {
      numberOfImageComponents <- patchDimension[dimensionality + 2]
      }
    }
  imageArray <- array( data = 0, dim = c( imageSize, numberOfImageComponents ) )

  # the patch positions, in the order extractImagePatches() returns them for
  # maxNumberOfPatches = "all" with this strideLength (and the same mask)
  corners <- .patchGridCorners( imageSize, patchSize, strideLength,
    maskArray = if( domainImageIsMask ) as.array( domainImage ) )

  numberOfPatches <- if( isListPatches ) length( patches ) else patchDimension[1]
  if( numberOfPatches != nrow( corners ) )
    {
    stop( "There are ", numberOfPatches, " patches, but strideLength = ",
      paste( strideLength, collapse = " x " ),
      if( domainImageIsMask ) " and the mask" else "",
      " give ", nrow( corners ), " patch positions. Use the strideLength ",
      "(and mask) that were passed to extractImagePatches().", call. = FALSE )
    }

  # number of patches added at each voxel (cf. count_array in ANTsPy)
  countArray <- array( 0, dim = imageSize )

  # Add each patch through linear indices, so the arrays are updated in
  # place.  relOffsets are the voxels of a patch relative to its corner, in
  # the (column-major) order of as.vector( patch ).
  imageStrides <- cumprod( c( 1, imageSize ) )[seq_len( dimensionality )]
  relOffsets <- as.vector( as.matrix( expand.grid( lapply( patchSize,
    function( n ) seq_len( n ) - 1 ) ) ) %*% imageStrides )
  relOffsetsAll <- as.vector( outer( relOffsets,
    ( seq_len( numberOfImageComponents ) - 1 ) * prod( imageSize ), "+" ) )
  # elements of patch number 1 in an array of patches (patch number first)
  patchElements <- if( !isListPatches )
    ( seq_len( prod( patchDimension[-1] ) ) - 1 ) * numberOfPatches + 1

  for( count in seq_len( numberOfPatches ) )
    {
    if( isListPatches )
      {
      patch <- as.vector( patches[[count]] )
      } else {
      patch <- patches[patchElements + count - 1]
      }
    corner <- sum( ( corners[count, ] - 1 ) * imageStrides ) + 1
    index <- corner + relOffsetsAll
    imageArray[index] <- imageArray[index] + patch
    index <- corner + relOffsets
    countArray[index] <- countArray[index] + 1
    }

  countArray[countArray == 0] <- 1
  imageArray <- imageArray / as.vector( countArray )

  if( dimensionality == 2 )
    {
    imageArray <- aperm( imageArray, c( 3, 1, 2 ) )
    } else {
    imageArray <- aperm( imageArray, c( 4, 1, 2, 3 ) )
    }

  if( numberOfImageComponents == 1 )
    {
    # drop only the component axis: drop() would also remove a length-one
    # image axis (e.g. a 1 x 8 image)
    dim( imageArray ) <- imageSize
    reconstructedImage <- asOutputImage( imageArray, 1 )
    }
  else
    {
    reconstructedImage <- asOutputImage( imageArray, numberOfImageComponents )
    }

  return( reconstructedImage )
}


# Whether every finite value can be stored in a float without change.
.int_fitsInFloat <- function( values )
{
  values <- as.numeric( values )
  values <- values[is.finite( values )]
  if( length( values ) == 0 )
    {
    return( TRUE )
    }
  asFloat <- readBin( writeBin( values, raw(), size = 4 ), "double",
    size = 4, n = length( values ) )
  isTRUE( all( asFloat == values ) )
}
