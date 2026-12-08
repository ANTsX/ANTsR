#' Extract 2-D or 3-D image patches.
#'
#' @param image Input ANTs image with one or more components.
#' @param patchSize Width, height, and depth (if 3-D) of patches.
#' @param maxNumberOfPatches Maximum number of patches returned.  If
#' "all" is specified, then all patches in sequence (defined by the
#' \code{strideLength} are extracted.
#' @param strideLength Defines the sequential patch overlap for
#' \code{maxNumberOfPatches = "all"}.  Can be a image-dimensional vector or a scalar.
#' @param maskImage optional image specifying the sampling region for
#' the patches.  The way we constrain patch selection using a mask is by
#' forcing each returned patch to have a masked voxel at its center.  With
#' \code{maxNumberOfPatches = "all"}, the patches on the
#' \code{strideLength} grid whose center is masked are returned, in grid
#' order, which is what \code{reconstructImageFromPatches()} expects with
#' the same \code{strideLength} and \code{domainImageIsMask = TRUE}.
#' @param randomSeed integer seed that allows reproducible patch extraction
#' across runs.
#' @param returnAsArray specifies the return type of the function.  If
#' \code{FALSE} (default) the return type is a list where each element is
#' a single patch.  Otherwise the return type is an array of size
#' \code{dim( numberOfPatches, patchSize )}.
#' @param randomize boolean controlling whether we randomize indices when masking.
#' Ignored when \code{maxNumberOfPatches = "all"}.
#'
#' @details
#' When \code{maskImage} is given, candidate patches are those whose center
#' voxel is masked and that lie entirely within the image.  These candidates
#' are ordered with the last index varying fastest (as in ANTsPy's
#' \code{np.where()}, unmasked \code{maxNumberOfPatches = "all"} extraction
#' and \code{reconstructImageFromPatches()}).  Earlier versions ordered them
#' with the first index fastest, so callers that stored masked patches
#' (\code{randomize = FALSE}) alongside previously computed coordinates or
#' patch indices must recompute them.  The center of a patch is its middle
#' voxel, or the lower of the two middle voxels for an even size, as in
#' \code{cropImageFromCenterPoint()}.  Earlier versions put it one voxel
#' too low for odd sizes such as 5 and 9, so masked patches of those sizes
#' change.  With \code{randomize = FALSE}, the
#' first \code{maxNumberOfPatches} candidates in this order are returned;
#' with \code{randomize = TRUE}, \code{maxNumberOfPatches} are sampled.
#' \code{extractImagePatches()} and \code{extractImagePatchCoordinates()}
#' called with the same arguments (and \code{randomSeed}) return the same
#' number of patches in the same order, so the i-th coordinate is the corner
#' (or center) of the i-th patch.
#'
#' @return a list (or array) of image patches.
#' @author Tustison NJ
#' @examples
#'
#' library( ANTsR )
#'
#' image <- antsImageRead( getANTsRData( "r16" ) )
#' maskImage <- getMask( image, 1, 1000 )
#' patchSet1 <- extractImagePatches( image, c( 32, 32 ), 10, c( 32, 32 ), randomSeed = 0 )
#' patchSet2 <- extractImagePatches( image, c( 32, 32 ), 10, c( 32, 32 ), randomSeed = 1 )
#' patchSet3 <- extractImagePatches( image, c( 32, 32 ), 10, c( 32, 32 ), maskImage, randomSeed = 0 )
#'
#' @export
extractImagePatches <- function( image, patchSize, maxNumberOfPatches = 'all',
  strideLength = 1, maskImage = NULL, randomSeed, returnAsArray = FALSE, randomize=TRUE )
{
  .int_checkPatchMask( image, maskImage )
  if ( ! missing( randomSeed ) )
    {
    set.seed( randomSeed )
    }
  imageSize <- dim( image )
  dimensionality <- length( imageSize )

  if( dimensionality != 2 && dimensionality != 3 )
    {
    stop( "Unsupported dimensionality." )
    }

  numberOfImageComponents <- image@components

  if( length( imageSize ) != length( patchSize ) )
    {
    stop( "Mismatch between the image size and the specified patch size." )
    }
  if( any( patchSize > imageSize ) )
    {
    stop( "Patch size is greater than the image size.")
    }

  imageArray <- as.array( image )
  if( numberOfImageComponents > 1 )
    {
    if( dimensionality == 2 )
      {
      imageArray <- aperm( imageArray, c( 2, 3, 1 ) )
      } else {
      imageArray <- aperm( imageArray, c( 2, 3, 4, 1 ) )
      }
    }

  patchList <- list()
  patchArray <- array( data = NA )
  # offset of the patch center from the patch corner
  midPatchOffset <- .patchCenterOffset( patchSize )

  if( tolower( maxNumberOfPatches ) == 'all' )
    {
    randomIndices <- .patchGridCorners( imageSize, patchSize, strideLength,
      maskArray = if( !is.null( maskImage ) ) as.array( maskImage ) )
    numberOfExtractedPatches <- nrow( randomIndices )
    } else {

    numberOfExtractedPatches <- maxNumberOfPatches
    randomIndices <-
      array( data = NA, dim = c( maxNumberOfPatches, dimensionality ) )

    if( !is.null( maskImage ) )
      {
      maskArray <- as.array( maskImage )
      maskArray[which( maskArray != 0 )] <- 1

      # The way we constrain patch selection using a mask is by assuming that
      # each patch must have a masked voxel at its center (midPatchOffset from the corner).

      maskIndices <- which( maskArray != 0, arr.ind = TRUE )
      # which() lists the first index fastest; order the patches with the
      # last index fastest instead, as ANTsPy's np.where() and as
      # reconstructImageFromPatches() consumes them
      maskIndices <- maskIndices[do.call( order,
        unname( as.data.frame( maskIndices ) ) ), , drop = FALSE]

      shiftedMaskIndices <- maskIndices
      removeIndices <- c()
      for( d in seq_len( dimensionality ) )
        {
        # Patch corner; the patch must lie entirely within the image
        shiftedMaskIndices[, d] <- maskIndices[, d] - midPatchOffset[d]
        removeIndices <- append( removeIndices, which( shiftedMaskIndices[, d] <= 0 ) )
        removeIndices <- append( removeIndices,
          which( shiftedMaskIndices[, d] + patchSize[d] - 1 > imageSize[d] ) )
        }

      removeIndices <- unique( removeIndices )
      if( length( removeIndices ) > 0 )
        {
        maskIndices <- maskIndices[-removeIndices, , drop = FALSE]
        }

      # After pruning the mask indices, which were originally defined in terms of the
      # patch center, we subtract midPatchOffset so that it's now defined at the
      # corner for patch selection.

      for( d in seq_len( dimensionality ) )
        {
        maskIndices[, d] <- maskIndices[, d] - midPatchOffset[d]
        }

      numberOfExtractedPatches <- min( maxNumberOfPatches, nrow( maskIndices ) )
      if( randomize )
        {
        randomIndices <- maskIndices[
          sample.int( nrow( maskIndices ), numberOfExtractedPatches ), , drop = FALSE]
        } else {
        # first numberOfExtractedPatches in order, as in
        # extractImagePatchCoordinates()
        randomIndices <- maskIndices[
          seq_len( numberOfExtractedPatches ), , drop = FALSE]
        }
      } else {
      for( d in seq_len( dimensionality ) )
        {
        randomIndices[, d] <- sample.int(
          imageSize[d] - patchSize[d] + 1, maxNumberOfPatches, replace = TRUE )
        }
      }
    }

  if( returnAsArray )
    {
    if( numberOfImageComponents == 1 )
      {
      patchArray <- array( data = NA,
        dim = c( numberOfExtractedPatches, patchSize ) )
      } else {
      patchArray <- array( data = NA, dim =
        c( numberOfExtractedPatches, patchSize, numberOfImageComponents ) )
      }
    }

  startIndex <- rep( 1, dimensionality )
  for( i in seq_len( numberOfExtractedPatches ) )
    {
    startIndex <- randomIndices[i,]
    endIndex <- startIndex + patchSize - 1

    if( dimensionality == 2 )
      {
      if( numberOfImageComponents == 1 )
        {
        patch <- imageArray[startIndex[1]:endIndex[1],
          startIndex[2]:endIndex[2], drop = FALSE]
        } else {
        patch <- imageArray[startIndex[1]:endIndex[1],
          startIndex[2]:endIndex[2], , drop = FALSE]
        }
      } else {
      if( numberOfImageComponents == 1 )
        {
        patch <- imageArray[startIndex[1]:endIndex[1],
          startIndex[2]:endIndex[2], startIndex[3]:endIndex[3], drop = FALSE]
        } else {
        patch <- imageArray[startIndex[1]:endIndex[1],
          startIndex[2]:endIndex[2], startIndex[3]:endIndex[3], , drop = FALSE]
        }
      }

    if( returnAsArray )
      {
      if( dimensionality == 2 )
        {
        if( numberOfImageComponents == 1 )
          {
          patchArray[i,,] <- patch
          } else {
          patchArray[i,,,] <- patch
          }
        } else {
        if( numberOfImageComponents == 1 )
          {
          patchArray[i,,,] <- patch
          } else {
          patchArray[i,,,,] <- patch
          }
        }
      } else {
      patchList[[i]] <- patch
      }
    }

  if( returnAsArray )
    {
    return( patchArray )
    } else {
    if( length( patchList ) == 0 )
      {
      # an empty list carries no patch, so record the dimensions of one (as
      # an empty array does) for reconstructImageFromPatches()
      attr( patchList, "patchDimension" ) <- if( numberOfImageComponents > 1 )
        c( patchSize, numberOfImageComponents ) else patchSize
      }
    return( patchList )
    }
}


#' Extract 2-D or 3-D image patch coordinates.
#'
#' @param image Input ANTs image with one or more components.
#' @param patchSize Width, height, and depth (if 3-D) of patches.
#' @param maxNumberOfPatches Maximum number of patches returned.  If
#' "all" is specified, then all patches in sequence (defined by the
#' \code{strideLength} are extracted.
#' @param strideLength Defines the sequential patch overlap for
#' \code{maxNumberOfPatches = "all"}.  Can be a image-dimensional vector or a scalar.
#' @param maskImage optional image specifying the sampling region for
#' the patches.  The way we constrain patch selection using a mask is by
#' forcing each returned patch to have a masked voxel at its center.  With
#' \code{maxNumberOfPatches = "all"}, the patches on the
#' \code{strideLength} grid whose center is masked are returned, in grid
#' order, which is what \code{reconstructImageFromPatches()} expects with
#' the same \code{strideLength} and \code{domainImageIsMask = TRUE}.
#' @param physicalCoordinates boolean to determine whether indices or spatial
#' coordinates are returned.
#' @param cornerCoordinates boolean to determine whether indices or spatial
#' coordinates of the corner or the center are returned.
#' @param randomSeed integer seed that allows reproducible patch extraction
#' across runs.
#' @param randomize boolean controlling whether we randomize indices when masking.
#' Ignored when \code{maxNumberOfPatches = "all"}.
#'
#' @details
#' When \code{maskImage} is given, candidate patches are those whose center
#' voxel is masked and that lie entirely within the image.  These candidates
#' are ordered with the last index varying fastest (as in ANTsPy's
#' \code{np.where()}, unmasked \code{maxNumberOfPatches = "all"} extraction
#' and \code{reconstructImageFromPatches()}).  Earlier versions ordered them
#' with the first index fastest, so callers that stored masked patches
#' (\code{randomize = FALSE}) alongside previously computed coordinates or
#' patch indices must recompute them.  The center of a patch is its middle
#' voxel, or the lower of the two middle voxels for an even size, as in
#' \code{cropImageFromCenterPoint()}.  Earlier versions put it one voxel
#' too low for odd sizes such as 5 and 9, so masked patches of those sizes
#' change.  With \code{randomize = FALSE}, the
#' first \code{maxNumberOfPatches} candidates in this order are returned;
#' with \code{randomize = TRUE}, \code{maxNumberOfPatches} are sampled.
#' \code{extractImagePatches()} and \code{extractImagePatchCoordinates()}
#' called with the same arguments (and \code{randomSeed}) return the same
#' number of patches in the same order, so the i-th coordinate is the corner
#' (or center) of the i-th patch.
#'
#' @return a matrix of image patch spatial or index coordinates.
#' @author Tustison NJ, Avants B
#' @examples
#' \dontrun{
#' library( ANTsR )
#'
#' image <- antsImageRead( getANTsRData( "r16" ) )
#' maskImage <- getMask( image, 1, 1000 )
#' patchCoordsP <- extractImagePatchCoordinates( image, c( 32, 32 ), 10, c( 32, 32 ),
#'   maskImage, randomSeed = 0, physicalCoordinates = TRUE )
#' patchCoordsI <- extractImagePatchCoordinates( image, c( 32, 32 ), 10, c( 32, 32 ),
#'   maskImage, randomSeed = 0, physicalCoordinates = FALSE )
#' } 
#' @export extractImagePatchCoordinates
extractImagePatchCoordinates <- function( image, patchSize, maxNumberOfPatches = 'all',
  strideLength = 1, maskImage = NULL, physicalCoordinates = TRUE,
  cornerCoordinates = TRUE, randomSeed, randomize=TRUE  )
{
  .int_checkPatchMask( image, maskImage )

  # Indices are 1-based (R array convention, consistent with
  # extractImagePatches() and antsTransformIndexToPhysicalPoint()),
  # so no offset is applied.
  toPhysical <- function( inds, physical ) {
    if ( is.matrix( inds ) ) {
      ptmat = inds[ !is.na( inds[,1] ), , drop = FALSE ]
    } else {
      stop( "Index class unknown" )
    }
    if ( physical ) return( antsTransformIndexToPhysicalPoint( image, ptmat ) )
    return( ptmat )
  }

  if ( ! missing( randomSeed ) )
    {
    set.seed( randomSeed )
    }
  imageSize <- dim( image )
  dimensionality <- length( imageSize )

  if( dimensionality != 2 && dimensionality != 3 )
    {
    stop( "Unsupported dimensionality." )
    }

  numberOfImageComponents <- image@components

  if( length( imageSize ) != length( patchSize ) )
    {
    stop( "Mismatch between the image size and the specified patch size." )
    }
  if( any( patchSize > imageSize ) )
    {
    stop( "Patch size is greater than the image size.")
    }

  patchList <- list()
  # offset of the patch center from the patch corner
  midPatchOffset <- .patchCenterOffset( patchSize )

  numberOfExtractedPatches <- maxNumberOfPatches

  if( tolower( maxNumberOfPatches ) == 'all' )
    {
    corners <- .patchGridCorners( imageSize, patchSize, strideLength,
      maskArray = if( !is.null( maskImage ) ) as.array( maskImage ) )
    if ( ! cornerCoordinates )
      corners <- corners + rep( midPatchOffset, each = nrow( corners ) )
    return( toPhysical( corners, physicalCoordinates ) )
    } else {

    randomIndices <-
      array( data = NA, dim = c( maxNumberOfPatches, dimensionality ) )

    if( !is.null( maskImage ) )
      {
      maskArray <- as.array( maskImage )
      maskArray[which( maskArray != 0 )] <- 1

      # The way we constrain patch selection using a mask is by assuming that
      # each patch must have a masked voxel at its center (midPatchOffset from the corner).

      maskIndices <- which( maskArray != 0, arr.ind = TRUE )
      # which() lists the first index fastest; order the patches with the
      # last index fastest instead, as ANTsPy's np.where() and as
      # reconstructImageFromPatches() consumes them
      maskIndices <- maskIndices[do.call( order,
        unname( as.data.frame( maskIndices ) ) ), , drop = FALSE]

      shiftedMaskIndices <- maskIndices
      removeIndices <- c()
      for( d in seq_len( dimensionality ) )
        {
        # Patch corner; the patch must lie entirely within the image
        shiftedMaskIndices[, d] <- maskIndices[, d] - midPatchOffset[d]
        removeIndices <- append( removeIndices, which( shiftedMaskIndices[, d] <= 0 ) )
        removeIndices <- append( removeIndices,
          which( shiftedMaskIndices[, d] + patchSize[d] - 1 > imageSize[d] ) )
        }

      removeIndices <- unique( removeIndices )
      if( length( removeIndices ) > 0 )
        {
        maskIndices <- maskIndices[-removeIndices, , drop = FALSE]
        }

      # After pruning the mask indices, which were originally defined in terms of the
      # patch center, we subtract midPatchOffset so that it's now defined at the
      # corner for patch selection.

      for( d in seq_len( dimensionality ) )
        {
        maskIndices[, d] <- maskIndices[, d] - midPatchOffset[d]
        }

      numberOfExtractedPatches <- min( maxNumberOfPatches, nrow( maskIndices ) )

      if ( randomize ) {
        randomIndices <- maskIndices[
          sample.int( nrow( maskIndices ), numberOfExtractedPatches ), , drop = FALSE]
        } else {
        # cap at maxNumberOfPatches, as extractImagePatches() does
        randomIndices <- maskIndices[
          seq_len( numberOfExtractedPatches ), , drop = FALSE]
        }
      } else {
      for( d in seq_len( dimensionality ) )
        {
        randomIndices[, d] <- sample.int(
          imageSize[d] - patchSize[d] + 1, maxNumberOfPatches, replace = TRUE )
        }
      }

      if ( ! cornerCoordinates ) {
        for( d in seq_len( dimensionality ) )
          {
          randomIndices[, d] <- randomIndices[, d] + midPatchOffset[d]
          }
        }
      return( toPhysical( randomIndices, physicalCoordinates ) )
    }
}


# Offset of the center voxel of a patch from its (1-based) corner, as in
# cropImageFromCenterPoint(): the middle voxel for odd sizes and the lower of
# the two middle voxels for even sizes.  (round( patchSize / 2 ) - 1, as used
# before, rounds half to even and put e.g. the center of a 5-wide patch at
# its 2nd voxel.)
.patchCenterOffset <- function( patchSize )
{
  ( patchSize - 1 ) %/% 2
}

# Corners (1-based, one row per patch) of the patches on the strideLength
# grid, ordered with the last index varying fastest. With maskArray, only the
# patches whose center voxel is non-zero are kept. extractImagePatches(),
# extractImagePatchCoordinates() and reconstructImageFromPatches() all use
# this, so that "all" extraction and reconstruction agree on which patches
# there are and in what order.
.patchGridCorners <- function( imageSize, patchSize, strideLength,
  maskArray = NULL )
{
  dimensionality <- length( imageSize )
  if( length( strideLength ) == 1 )
    {
    strideLength <- rep.int( strideLength, dimensionality )
    } else if( length( strideLength ) != dimensionality ) {
    stop( "strideLength is not a scalar or vector of length dimensionality." )
    }
  # a fractional stride gives fractional corners, which extraction truncates
  # per axis but reconstruction would truncate in the linear index
  if( !is.numeric( strideLength ) || anyNA( strideLength ) ||
    any( strideLength < 1 ) || any( strideLength != round( strideLength ) ) )
    {
    stop( "strideLength elements must be positive integers." )
    }
  indices <- lapply( seq_len( dimensionality ), function( d )
    seq.int( from = 1, to = imageSize[d] - patchSize[d] + 1,
      by = strideLength[d] ) )
  # expand.grid() varies its first argument fastest
  corners <- as.matrix( expand.grid( rev( indices ) ) )[, dimensionality:1,
    drop = FALSE]
  dimnames( corners ) <- NULL
  if( !is.null( maskArray ) )
    {
    if( !identical( as.integer( dim( maskArray ) ), as.integer( imageSize ) ) )
      {
      stop( "The mask and the image must have the same dimensions." )
      }
    midPatchOffset <- .patchCenterOffset( patchSize )
    centres <- corners + rep( midPatchOffset, each = nrow( corners ) )
    # an NA mask voxel is not masked, as in the count-limited extraction
    # (which() drops it); a logical NA index would add a row of NAs
    centreValues <- maskArray[centres]
    corners <- corners[!is.na( centreValues ) & centreValues != 0, ,
      drop = FALSE]
    }
  corners
}


# The mask of extractImagePatches() and extractImagePatchCoordinates() is
# read voxel for voxel, so it must have the image's size and, if it is an
# image, lie on the image's grid. Checked for every number of patches: only
# "all" checked the size, and a mask translated by a voxel sampled the
# neighbouring voxel. An array of the image's size is read in its voxel
# space.
.int_checkPatchMask <- function( image, maskImage )
{
  if( is.null( maskImage ) )
    {
    return( invisible( NULL ) )
    }
  if( !identical( as.integer( dim( maskImage ) ), as.integer( dim( image ) ) ) )
    {
    stop( "maskImage has dimensions ", paste( dim( maskImage ), collapse = " x " ),
      " but image has ", paste( dim( image ), collapse = " x " ),
      "; the mask and the image must have the same dimensions.",
      call. = FALSE )
    }
  if( is.antsImage( maskImage ) && is.antsImage( image ) &&
    !.int_onGrid( image, maskImage ) )
    {
    stop( "maskImage is not on the image's grid: its spacing, origin and ",
      "direction must match the image's. Resample it first, e.g. with ",
      "resampleImageToTarget( maskImage, image, \"nearestNeighbor\" ).",
      call. = FALSE )
    }
  invisible( NULL )
}
