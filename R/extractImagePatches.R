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
#' the patches when \code{maximumNumberOfPatches} does not equal "all".
#' The way we constrain patch selection using a mask is by forcing
#' each returned patch to have a masked voxel at its center.
#' @param randomSeed integer seed that allows reproducible patch extraction
#' across runs.
#' @param returnAsArray specifies the return type of the function.  If
#' \code{FALSE} (default) the return type is a list where each element is
#' a single patch.  Otherwise the return type is an array of size
#' \code{dim( numberOfPatches, patchSize )}.
#' @param randomize boolean controlling whether we randomize indices when masking.
#'
#' @details
#' When \code{maskImage} is given, candidate patches are those whose center
#' voxel is masked and that lie entirely within the image.  These candidates
#' are ordered with the last index varying fastest (as in ANTsPy's
#' \code{np.where()}, unmasked \code{maxNumberOfPatches = "all"} extraction
#' and \code{reconstructImageFromPatches()}).  Earlier versions ordered them
#' with the first index fastest, so callers that stored masked patches
#' (\code{randomize = FALSE}) alongside previously computed coordinates or
#' patch indices must recompute them.  With \code{randomize = FALSE}, the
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
  # 1-based index of the patch center within a patch (as in
  # reconstructImageFromPatches() and ANTsPy's 0-based
  # round( 0.5 * patchSize ) - 1); offset from the patch corner is
  # midPatchIndex - 1.
  midPatchIndex <- pmax( round( patchSize / 2 ), 1 )
  midPatchOffset <- midPatchIndex - 1

  numberOfExtractedPatches <- maxNumberOfPatches

  if( tolower( maxNumberOfPatches ) == 'all' )
    {
    strideLengthVector <- strideLength
    if( length( strideLength ) == 1 )
      {
      strideLengthVector <- rep.int( strideLength, dimensionality )
      } else if( length( strideLength ) != dimensionality ) {
      stop( paste0( "strideLength is not a scalar or vector of
        length dimensionality." ) )
      } else if( any( strideLength < 1 ) ) {
      stop( paste0( "strideLength elements must be positive integers." ) )
      }

    numberOfExtractedPatches <- 1

    indices <- list()
    for( d in seq_len( dimensionality ) )
      {
      indices[[d]] <- seq.int( from = 1, to = imageSize[d] - patchSize[d] + 1,
        by = strideLengthVector[d] )
      numberOfExtractedPatches <-
        numberOfExtractedPatches * length( indices[[d]] )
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

    count <- 1
    if( dimensionality == 2 )
      {
      for( i in indices[[1]] )
        {
        for( j in indices[[2]] )
          {
          startIndex <- c( i, j )
          endIndex <- startIndex + patchSize - 1

          if( numberOfImageComponents == 1 )
            {
            patch <- imageArray[startIndex[1]:endIndex[1],
              startIndex[2]:endIndex[2]]
            } else {
            patch <- imageArray[startIndex[1]:endIndex[1],
              startIndex[2]:endIndex[2],]
            }

          if( returnAsArray )
            {
            if( numberOfImageComponents == 1 )
              {
              patchArray[count,,] <- patch
              } else {
              patchArray[count,,,] <- patch
              }
            } else {
            patchList[[count]] <- patch
            }

          count <- count + 1
          }
        }
      } else {
      for( i in indices[[1]] )
        {
        for( j in indices[[2]] )
          {
          for( k in indices[[3]] )
            {
            startIndex <- c( i, j, k )
            endIndex <- startIndex + patchSize - 1

            if( numberOfImageComponents == 1 )
              {
              patch <- imageArray[startIndex[1]:endIndex[1],
                startIndex[2]:endIndex[2], startIndex[3]:endIndex[3]]
              } else {
              patch <- imageArray[startIndex[1]:endIndex[1],
                startIndex[2]:endIndex[2], startIndex[3]:endIndex[3],]
              }

            if( returnAsArray )
              {
              if( numberOfImageComponents == 1 )
                {
                patchArray[count,,,] <- patch
                } else {
                patchArray[count,,,,] <- patch
                }
              } else {
              patchList[[count]] <- patch
              }

            count <- count + 1
            }
          }
        }
      }
    } else {

    randomIndices <-
      array( data = NA, dim = c( maxNumberOfPatches, dimensionality ) )

    if( !is.null( maskImage ) )
      {
      maskArray <- as.array( maskImage )
      maskArray[which( maskArray != 0 )] <- 1

      # The way we constrain patch selection using a mask is by assuming that
      # each patch must have a masked voxel at its midPatchIndex.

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
      # midPatchIndex, we subtract the midPatchIndex so that it's now defined at the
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
            startIndex[2]:endIndex[2]]
          } else {
          patch <- imageArray[startIndex[1]:endIndex[1],
            startIndex[2]:endIndex[2],]
          }
        } else {
        if( numberOfImageComponents == 1 )
          {
          patch <- imageArray[startIndex[1]:endIndex[1],
            startIndex[2]:endIndex[2], startIndex[3]:endIndex[3]]
          } else {
          patch <- imageArray[startIndex[1]:endIndex[1],
            startIndex[2]:endIndex[2], startIndex[3]:endIndex[3],]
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
    }

  if( returnAsArray )
    {
    return( patchArray )
    } else {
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
#' the patches when \code{maximumNumberOfPatches} does not equal "all".
#' The way we constrain patch selection using a mask is by forcing
#' each returned patch to have a masked voxel at its center.
#' @param physicalCoordinates boolean to determine whether indices or spatial
#' coordinates are returned.
#' @param cornerCoordinates boolean to determine whether indices or spatial
#' coordinates of the corner or the center are returned.
#' @param randomSeed integer seed that allows reproducible patch extraction
#' across runs.
#' @param randomize boolean controlling whether we randomize indices when masking.
#'
#' @details
#' When \code{maskImage} is given, candidate patches are those whose center
#' voxel is masked and that lie entirely within the image.  These candidates
#' are ordered with the last index varying fastest (as in ANTsPy's
#' \code{np.where()}, unmasked \code{maxNumberOfPatches = "all"} extraction
#' and \code{reconstructImageFromPatches()}).  Earlier versions ordered them
#' with the first index fastest, so callers that stored masked patches
#' (\code{randomize = FALSE}) alongside previously computed coordinates or
#' patch indices must recompute them.  With \code{randomize = FALSE}, the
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

  indexList = list()
  # Indices are 1-based (R array convention, consistent with
  # extractImagePatches() and antsTransformIndexToPhysicalPoint()),
  # so no offset is applied.
  toPhysical <- function( inds, physical ) {
    if ( is.list( inds ) ) {
      ptmat = matrix( unlist( inds ), ncol = image@dimension, byrow = TRUE )
    } else if ( is.matrix( inds ) ) {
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
  # 1-based index of the patch center within a patch (as in
  # reconstructImageFromPatches() and ANTsPy's 0-based
  # round( 0.5 * patchSize ) - 1); offset from the patch corner is
  # midPatchIndex - 1.
  midPatchIndex <- pmax( round( patchSize / 2 ), 1 )
  midPatchOffset <- midPatchIndex - 1

  numberOfExtractedPatches <- maxNumberOfPatches

  if( tolower( maxNumberOfPatches ) == 'all' )
    {
    strideLengthVector <- strideLength
    if( length( strideLength ) == 1 )
      {
      strideLengthVector <- rep.int( strideLength, dimensionality )
      } else if( length( strideLength ) != dimensionality ) {
      stop( paste0( "strideLength is not a scalar or vector of
        length dimensionality." ) )
      } else if( any( strideLength < 1 ) ) {
      stop( paste0( "strideLength elements must be positive integers." ) )
      }

    numberOfExtractedPatches <- 1

    indices <- list()
    for( d in seq_len( dimensionality ) )
      {
      indices[[d]] <- seq.int( from = 1, to = imageSize[d] - patchSize[d] + 1,
        by = strideLengthVector[d] )
      numberOfExtractedPatches <-
        numberOfExtractedPatches * length( indices[[d]] )
      }
    count <- 1
    if( dimensionality == 2 )
      {
      for( i in indices[[1]] )
        {
        for( j in indices[[2]] )
          {
          startIndex <- c( i, j )
          endIndex <- startIndex + patchSize - 1
          indexList[[ count ]] = c( i, j )
          if ( ! cornerCoordinates )
            indexList[[ count ]] = indexList[[ count ]] + midPatchOffset
          count <- count + 1
          }
        }
      } else {
      for( i in indices[[1]] )
        {
        for( j in indices[[2]] )
          {
          for( k in indices[[3]] )
            {
            startIndex <- c( i, j, k )
            endIndex <- startIndex + patchSize - 1
            indexList[[ count ]] = c( i, j, k )
            if ( ! cornerCoordinates )
              indexList[[ count ]] = indexList[[ count ]] + midPatchOffset
            count <- count + 1
            }
          }
        }
      }
      return( toPhysical( indexList, physicalCoordinates ) )
    } else {

    randomIndices <-
      array( data = NA, dim = c( maxNumberOfPatches, dimensionality ) )

    if( !is.null( maskImage ) )
      {
      maskArray <- as.array( maskImage )
      maskArray[which( maskArray != 0 )] <- 1

      # The way we constrain patch selection using a mask is by assuming that
      # each patch must have a masked voxel at its midPatchIndex.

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
      # midPatchIndex, we subtract the midPatchIndex so that it's now defined at the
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
