#' Apply transforms to images.
#'
#' Apply a transform list to map an image from one domain to another. In image
#' registration, one computes mappings between (usually) pairs of images.
#' These transforms are often a sequence of increasingly complex maps, e.g.
#' from translation, to rigid, to affine to deformation.  The list of such
#' transforms is passed to this function to interpolate one image domain
#' into the next image domain, as below.  The order matters strongly and the
#' user is advised to familiarize with the standards established in examples.
#'
#' @param fixed fixed image defining domain into which the moving image is
#' transformed.
#' @param moving moving image to be mapped to fixed space.
#' @param transformlist transforms to apply, in the order expected by
#' \code{antsApplyTransforms}.  Either a character vector of transform
#' filenames (e.g. the \code{fwdtransforms} of \code{\link{antsRegistration}}),
#' a single transform object, or a list mixing filenames and objects.
#' Objects can be \code{antsImage} displacement fields or
#' \code{\link[=antsrTransform-class]{antsrTransform}}s; they are written to temporary files,
#' which are removed afterwards.  A linear \code{antsrTransform} is written
#' as a \code{.mat} file, so it can be inverted with \code{whichtoinvert};
#' composite, displacement-field and other non-linear transforms are written
#' as \code{.h5}.
#' @param interpolator Choice of interpolator.  Supports partial matching.
#' \describe{
#' \item{linear}{}
#' \item{nearestNeighbor}{}
#' \item{multiLabel}{ for label images but genericlabel is preferred}
#' \item{gaussian}{}
#' \item{bSpline}{}
#' \item{cosineWindowedSinc}{}
#' \item{welchWindowedSinc}{}
#' \item{hammingWindowedSinc}{}
#' \item{lanczosWindowedSinc}{}
#' \item{genericLabel}{ use this for label images}
#' }
#' @param imagetype choose 0/1/2/3 mapping to scalar/vector/tensor/time-series
#' @param whichtoinvert optional list of booleans, same length as transforms.
#' whichtoinvert[i] is TRUE if transformlist[i] is a matrix, and the matrix should
#' be inverted. If transformlist[i] is a warp field, whichtoinvert[i] must be FALSE.
#'
#' If the transform list is a \code{.mat} matrix followed by a displacement
#' field (an image, or a \code{DisplacementFieldTransform}), as in the
#' \code{invtransforms} of \code{antsRegistration}, whichtoinvert defaults
#' to c(TRUE,FALSE). Otherwise (e.g. an affine followed by a composite
#' transform or another affine) it defaults to rep(FALSE, length(transformlist)).
#' @param compose if it is a character string pointing to a valid file location,
#' this will force the function to return a composite transformation filename.
#' @param verbose print command and run verbose application of transform.
#' @param ... extra parameters
#' @return an antsImage or transformation filename is output. 1 -- Failure
#' The output has the pixel type of \code{fixed}, except that a vector
#' image (\code{imagetype = 1}) is returned as \code{float} (\code{double}
#' if either image is double or unsigned int), since its components can be
#' negative or fractional. The interpolation is
#' computed in single precision, or in double precision when \code{fixed} or
#' \code{moving} is a double image.
#' @author Shrinidhi KL, Avants BB
#' @examples
#'
#' # will give the full form of help
#' antsApplyTransforms("-h")
#' # see antsRegistration
#' # example 1 - simplified
#' fixed <- ri(1)
#' moving <- ri(2)
#' fixed <- resampleImage(fixed, c(64, 64), 1, 0)
#' moving <- resampleImage(moving, c(68, 68), 1, 0)
#' mytx <- antsRegistration(
#'   fixed = fixed, moving = moving,
#'   typeofTransform = "SyN", verbose = TRUE, printArgs = TRUE
#' )
#' mywarpedimage <- antsApplyTransforms(
#'   fixed = fixed, moving = moving,
#'   transformlist = mytx$fwdtransforms
#' )
#' testthat::expect_true(antsImagePhysicalSpaceConsistency(mywarpedimage, fixed))
#' invwarped_image <- antsApplyTransforms(
#'   fixed = moving, moving = fixed,
#'   transformlist = mytx$invtransforms
#' )
#' testthat::expect_true(antsImagePhysicalSpaceConsistency(invwarped_image, moving))
#' # full access via listing the inputs in standard ANTs format
#'
#' res1 <- antsApplyTransforms(
#'   fixed = fixed, moving = moving,
#'   transformlist = mytx$fwdtransforms[2],
#'   whichtoinvert = 1, verbose = TRUE
#' )
#' cfile <- antsApplyTransforms(
#'   fixed = fixed, moving = moving,
#'   transformlist = mytx$fwdtransforms,
#'   compose = tempfile()
#' )
#' cimg <- antsImageRead(cfile)
#' cout <- antsApplyTransforms(
#'   fixed = fixed, moving = moving,
#'   transformlist = cimg
#' )
#' testthat::expect_error(
#'   antsApplyTransforms(
#'     fixed = fixed, moving = moving,
#'     transformlist = cimg, whichtoinvert = 1
#'   ), "nnot invert transform"
#' )
#' testthat::expect_error(
#'   antsApplyTransforms(
#'     fixed = fixed, moving = moving,
#'     transformlist = cimg, whichtoinvert = c(1, 2)
#'   ), "same length"
#' )
#' testthat::expect_error(antsApplyTransforms(
#'   fixed = fixed, moving = moving,
#'   transformlist = ""
#' ))
#' # transforms can also be passed as objects instead of filenames
#' field <- antsImageRead(mytx$fwdtransforms[1])
#' affine <- readAntsrTransform(mytx$fwdtransforms[2])
#' res2 <- antsApplyTransforms(
#'   fixed = fixed, moving = moving,
#'   transformlist = list(field, affine)
#' )
#'
#' @seealso \code{\link{antsRegistration}}
#' @export antsApplyTransforms
antsApplyTransforms <- function(
    fixed,
    moving,
    transformlist = "",
    interpolator = c(
      "linear",
      "nearestNeighbor",
      "multiLabel",
      "gaussian",
      "bSpline",
      "cosineWindowedSinc",
      "welchWindowedSinc",
      "hammingWindowedSinc",
      "lanczosWindowedSinc",
      "genericLabel"
    ),
    imagetype = 0, whichtoinvert = NA,
    compose = NA, verbose = FALSE, ...) {
  if (is.character(fixed)) {
    if (fixed == "-h") {
      ANTsRCore::AntsApplyTransforms(.int_antsProcessArguments(
        list("-h")
      ))
      return()
    }
  }
  if (missing(fixed) | missing(moving) | missing(transformlist)) {
    print("missing inputs")
    return(NA)
  }
  interpolator[1] <- paste(tolower(substring(interpolator[1], 1, 1)),
    substring(interpolator[1], 2),
    sep = "", collapse = " "
  )
  interpOpts <- c(
    "linear",
    "nearestNeighbor",
    "multiLabel",
    "gaussian",
    "bSpline",
    "cosineWindowedSinc",
    "welchWindowedSinc",
    "hammingWindowedSinc",
    "lanczosWindowedSinc",
    "genericLabel"
  )
  interpolator <- match.arg(interpolator, interpOpts)

  # if (is.antsImage(moving)) {
  # moving = antsImageClone(moving)
  # }
  # if (is.antsImage(fixed)) {
  # fixed = antsImageClone(fixed)
  # }
  # in-memory transforms (displacement field antsImages, antsrTransforms)
  # are written to temporary files, which are removed on exit
  transformlist <- .int_transformlistToFiles(transformlist)
  on.exit(unlink(attr(transformlist, "tempfiles")), add = TRUE)

  args <- list(fixed, moving, transformlist, interpolator, ...)
  if (!is.character(fixed)) {
    moving <- check_ants(moving)
    if (fixed@class[[1]] == "antsImage" & moving@class[[1]] == "antsImage") {
      for (i in 1:length(transformlist)) {
        if (!file.exists(transformlist[i])) {
          stop(paste("Transform ", transformlist[i], " does not exist.", sep = ""))
        }
      }
      inpixeltype <- fixed@pixeltype
      f <- fixed
      # only the geometry of the reference is used, and a multi-component
      # reference crashes antsApplyTransforms, so use its first channel
      if (fixed@components > 1) {
        f <- splitChannels(fixed)[[1]]
      }
      if (moving@components > 1 && imagetype %in% c(0, 1)) {
        if (!is.na(compose)) {
          # moving is not used when composing transforms; it is replaced by
          # a scalar image, which the native call cannot read as a vector
          moving <- f
          imagetype <- 0
        } else {
          # the native call cannot read in-memory multi-component images
          # (it crashes for imagetype 0 and fails for imagetype 1), so warp
          # each channel and merge
          channels <- splitChannels(moving)
          if (imagetype == 1) {
            # rotate and interpolate in floating point: an unsigned (or
            # integer reference) vector cannot hold negative components
            computeType <- if (.int_useDoublePrecision(f, moving)) "double" else "float"
            channels <- lapply(channels, antsImageClone, computeType)
            f <- antsImageClone(f, computeType)
            if (moving@components != moving@dimension) {
              stop(
                "imagetype = 1 needs a vector image with one component per ",
                "dimension (", moving@dimension, "), not ", moving@components
              )
            }
            # as CorrectImageVectorDirection in ANTs, express the vectors in
            # the reference image's basis before interpolating them
            # component-wise: v' = t(D_reference) %*% D_moving %*% v
            rot <- t(antsGetDirection(f)) %*% antsGetDirection(moving)
            if (!isTRUE(all.equal(rot, diag(nrow(rot)),
              tolerance = 1e-5, check.attributes = FALSE
            ))) {
              channels <- lapply(seq_len(nrow(rot)), function(i) {
                Reduce(`+`, lapply(seq_len(ncol(rot)), function(j) {
                  channels[[j]] * rot[i, j]
                }))
              })
            }
          }
          warped <- lapply(channels, function(channel) {
            antsApplyTransforms(
              fixed = f, moving = channel, transformlist = transformlist,
              interpolator = interpolator, imagetype = 0,
              whichtoinvert = whichtoinvert, verbose = verbose, ...
            )
          })
          return(mergeChannels(warped))
        }
      }
      # compute in double when either image is double; the native code then
      # reads the moving, reference and output images as double images
      useDouble <- .int_useDoublePrecision(f, moving)
      # the native code reads (and writes) the images in the precision it
      # computes in, so integer images are converted first: an unsigned char
      # moving image and output buffer gave wrong voxels
      computeType <- if (useDouble) "double" else "float"
      f <- if (f@pixeltype != computeType) antsImageClone(f, computeType) else f
      m <- if (moving@pixeltype != computeType) antsImageClone(moving, computeType) else moving
      warpedmovout <- antsImageClone(m)
      movingArg <- m
      outputArg <- warpedmovout
      tensorOut <- NULL
      if (moving@components > 1 && imagetype == 2 && is.na(compose)) {
        # the native code reads an in-memory multi-component image as a
        # scalar one, and a tensor image crashed R. It reads tensor files
        # correctly, so pass the tensor and the result through files (NRRD
        # keeps the header in double precision).
        nTensor <- moving@dimension * (moving@dimension + 1) / 2
        if (moving@components != nTensor) {
          stop("imagetype = 2 needs a tensor image with ", nTensor,
            " components (the upper triangle, xx, xy, xz, yy, yz, zz in 3-D), ",
            "not ", moving@components, ".")
        }
        movingArg <- tempfile(fileext = ".nrrd")
        tensorOut <- tempfile(fileext = ".nrrd")
        on.exit(unlink(c(movingArg, tensorOut)), add = TRUE)
        antsImageWrite(m, movingArg)
        outputArg <- tensorOut
      }
      if ((moving@dimension == 4) & (fixed@dimension == 3) &
        (imagetype == 0)) {
        stop("Set imagetype 3 to transform time series images.")
      }
      mytx <- list()
      # If whichtoinvert is NA, then attempt to guess the right thing to do
      #
      # If the transform list is (affine.mat, warp), whichtoinvert = c("T", "F")
      #
      # else whichtoinvert = rep("F", length(transformlist))
      if (all(is.na(whichtoinvert))) {
        # only an (affine .mat, displacement field) pair, e.g. invtransforms:
        # an affine followed by a composite (.h5) or another affine (.txt)
        # is applied forward
        if (length(transformlist) == 2 && grepl("\\.mat$", transformlist[1]) &&
          .int_isDisplacementFieldFile(transformlist[2])) {
          whichtoinvert <- c(TRUE, FALSE)
        } else {
          whichtoinvert <- rep(FALSE, length(transformlist))
        }
      }
      if (length(whichtoinvert) != length(transformlist)) {
        stop("Transform list and inversion list must be the same length")
      }
      for (i in c(1:length(transformlist))) {
        ismat <- FALSE
        if (grepl("\\.mat$", transformlist[i]) || grepl("\\.txt$", transformlist[i])) {
          ismat <- TRUE
        }
        if (whichtoinvert[i] && !(ismat)) {
          # Can't invert a warp field, user should pass inverseWarp directly. Something wrong
          stop(paste("Cannot invert transform ", i, " ( ", transformlist[i], " ), because it is not a matrix. ", sep = ""))
        }
        if (whichtoinvert[i]) {
          mytx <- list(mytx, "-t", paste("[", transformlist[i], ",1]",
            sep = ""
          ))
        } else {
          mytx <- list(mytx, "-t", transformlist[i])
        }
      }
      # extra options in ... (e.g. "default-value" = 9) go to the native
      # code, as for filenames and in resampleImageToTarget()
      if (is.na(compose)) {
        args <- list(
          d = fixed@dimension, i = movingArg, o = outputArg, r = f,
          n = interpolator, unlist(mytx), ...
        )
      }
      tfn <- paste(compose, "comptx.nii.gz", sep = "")
      if (!is.na(compose)) {
        mycompo <- paste("[", tfn, ",1]", sep = "")
        args <- list(
          d = fixed@dimension, i = m, o = mycompo, r = f,
          n = interpolator, unlist(mytx), ...
        )
      }
      myargs <- .int_antsProcessArguments(c(args))
      for (jj in c(1:length(myargs))) {
        if (!is.na(myargs[jj])) {
          if (myargs[jj] == "-") {
            myargs2 <- rep(NA, (length(myargs) - 1))
            myargs2[1:(jj - 1)] <- myargs[1:(jj - 1)]
            myargs2[jj:(length(myargs) - 1)] <- myargs[(jj + 1):(length(myargs))]
            myargs <- myargs2
          }
        }
      }
      myverb <- as.numeric(verbose)
      if (verbose) print(myargs)
      status <- ANTsRCore::AntsApplyTransforms(c(
        myargs, "-z", 1, "-v", myverb,
        "--float", as.integer(!useDouble), "-e", imagetype
      ))
      # 0 is success; on failure the output image is left unwarped
      if (!identical(as.integer(status), 0L)) {
        stop("antsApplyTransforms failed (status ", status, "); ",
          "see the ANTs message above.")
      }

      if (!is.null(tensorOut)) {
        # a tensor keeps its floating type: cloning it to an integer
        # reference type would truncate its components
        return(antsImageRead(tensorOut, pixeltype = computeType))
      }
      if (is.na(compose)) {
        return(antsImageClone(warpedmovout, inpixeltype))
      }
      if (!is.na(compose)) if (file.exists(tfn)) {
        return(tfn)
      } else {
        return(NA)
      }
    }
    # Get here if fixed, moving, transformlist are not missing, fixed is not of type character,
    # and fixed and moving are not both of type antsImage
    stop(paste0(
      "fixed, moving, transformlist are not missing,",
      " fixed is not of type character,",
      " and fixed and moving are not both of type antsImage"
    ))
    return(1)
  }
  # if ( Sys.info()['sysname'] == 'XXX' ) { mycmd<-.antsrParseListToString( c(args)
  # ) system( paste('antsApplyTransforms ', mycmd$mystr ) ) return( antsImageRead(
  # mycmd$outimg, as.numeric(mycmd$outdim) ) ) }
  ANTsRCore::AntsApplyTransforms(.int_antsProcessArguments(
    c(args, "-z", 1, "--float", 1, "-e", imagetype)
  ))
}


# antsrTransform types that ITK can write to and read from .mat files
.int_isLinearTransformType <- function(type) {
  type %in% c(
    "AffineTransform", "CenteredAffineTransform",
    "Euler2DTransform", "Euler3DTransform",
    "CenteredEuler3DTransform", "Rigid2DTransform", "Rigid3DTransform",
    "CenteredRigid2DTransform", "Similarity2DTransform",
    "Similarity3DTransform", "CenteredSimilarity2DTransform",
    "QuaternionRigidTransform", "VersorRigid3DTransform",
    "ScaleVersor3DTransform", "ScaleSkewVersor3DTransform",
    "MatrixOffsetTransformBase", "TranslationTransform"
  )
}


# Convert a transformlist that may hold antsImage displacement fields or
# antsrTransform objects into a character vector of filenames.  Files written
# here are listed in the "tempfiles" attribute so the caller can remove them.
.int_transformlistToFiles <- function(transformlist) {
  if (is.antsImage(transformlist) || inherits(transformlist, "antsrTransform")) {
    transformlist <- list(transformlist)
  }
  if (is.character(transformlist)) {
    return(structure(transformlist, tempfiles = character(0)))
  }
  if (!is.list(transformlist)) {
    stop("transformlist must be a character vector of filenames, an ",
      "antsImage, an antsrTransform, or a list of these")
  }
  tempfiles <- character(0)
  # if a later entry is invalid, remove the files already written
  done <- FALSE
  on.exit(if (!done) unlink(tempfiles), add = TRUE)
  out <- vapply(seq_along(transformlist), function(i) {
    tx <- transformlist[[i]]
    if (is.character(tx) && length(tx) == 1) {
      return(tx)
    }
    if (is.antsImage(tx)) {
      if (tx@components != tx@dimension) {
        stop("transformlist[[", i, "]] is an antsImage but not a ",
          "displacement field (", tx@dimension, " components expected, found ",
          tx@components, ")")
      }
      # NRRD keeps the origin, spacing and direction in double precision:
      # NIfTI stores them as floats, so an origin of 1000.12345 was read
      # back as 1000.1234741
      tfile <- tempfile(fileext = ".nrrd")
      # register the path before writing so a writer that leaves a partial
      # file behind and then errors is still cleaned up
      tempfiles <<- c(tempfiles, tfile)
      antsImageWrite(tx, tfile)
    } else if (inherits(tx, "antsrTransform")) {
      # only matrix-offset (linear) transforms can be stored in .mat files;
      # composite, displacement-field and other transforms need HDF5
      ext <- if (.int_isLinearTransformType(tx@type)) ".mat" else ".h5"
      tfile <- tempfile(fileext = ext)
      tempfiles <<- c(tempfiles, tfile)
      writeAntsrTransform(tx, tfile)
    } else {
      stop("transformlist[[", i, "]] must be a filename, an antsImage ",
        "displacement field, or an antsrTransform")
    }
    tfile
  }, character(1))
  done <- TRUE
  structure(out, tempfiles = tempfiles)
}


# .antsrParseListToString <- function(mylist, outimg = NA, outdim = NA) {
#   mystr <- ""
#   len <- length(mylist)
#   outimg <- ""
#   outdim <- 11
#   for (x in 1:len) {
#     if (is.antsImage(mylist[[x]])) {
#       tfn <- paste(tempdir(), "img", x, ".nii.gz", sep = "")
#       antsImageWrite(mylist[[x]], tfn)
#       mystr <- paste(mystr, tfn)
#       outdim <- mylist[[x]]@dimension
#       if (typeof(mylist[[x - 1]]) == "character") {
#         if (mylist[[x - 1]] == "-o")
#           outimg <- tfn
#       }
#       if (typeof(mylist[[x - 1]]) != "S4")
#         if (mylist[[x - 1]] == "-o")
#           outimg <- tfn
#     } else mystr <- paste(mystr, toString(mylist[[x]]))
#   }
#   mystr <- sub(",", " ", mystr)
#   mystr <- sub(" - ", " ", mystr)
#   mystr <- sub("-t,", "-t ", mystr)
#   mystr <- sub(", ", " ", mystr)
#   return(list(mystr = mystr, outimg = outimg, outdim = outdim))
# }
#
# ..antsrParseListToString2 <- function(mylist, outimg = NA, outdim = NA) {
#   mystr <- ""
#   outimg <- ""
#   outdim <- 11
#   len <- length(mylist)
#   for (x in 1:len) {
#     mystr <- paste(mystr, " -", names(mylist)[x], " ", sep = "")
#     if (is.antsImage(mylist[[x]])) {
#       tfn <- paste(tempdir(), "img", x, ".nii.gz", sep = "")
#       antsImageWrite(mylist[[x]], tfn)
#       mystr <- paste(mystr, tfn)
#       outdim <- mylist[[x]]@dimension
#       if (names(mylist)[x] == "o")
#         outimg <- tfn
#     } else mystr <- paste(mystr, toString(mylist[[x]]))
#   }
#   mystr <- sub(",", " ", mystr)
#   mystr <- sub(" - ", " ", mystr)
#   mystr <- sub("-t,", "-t ", mystr)
#   mystr <- sub(", ", " ", mystr)
#   return(list(mystr = mystr, outimg = outimg, outdim = outdim))
# }

# antsApplyTransforms computes in single precision ("--float 1") unless asked
# for double. The native code reads the moving, reference and output images
# as images of the computation precision, so a double image read in float
# gives garbage; use double precision whenever either image is double (or
# unsigned int, whose values above 2^24 float would round).
.int_useDoublePrecision <- function(fixed, moving) {
  identical(.int_floatingPixelType(fixed), "double") ||
    identical(.int_floatingPixelType(moving), "double")
}

# The floating-point pixel type that holds every value of an image (and
# fractional results computed from it): "double" for double and unsigned int
# images (unsigned int values above 2^24 do not fit in a float), else "float".
# With values (e.g. data written into a mask's geometry), "double" also when
# any finite value exceeds 2^24 in magnitude, where float cannot hold every
# integer (16777217 would become 16777216).
.int_floatingPixelType <- function(image, values = NULL) {
  if (image@pixeltype %in% c("double", "unsigned int")) {
    return("double")
  }
  if (length(values) > 0 && any(abs(values) > 2^24, na.rm = TRUE)) {
    return("double")
  }
  "float"
}

# Whether a transform file is a displacement field: an image file, or a
# transform file (e.g. .h5) holding a DisplacementFieldTransform. An
# unreadable file is not; .int_checkPointTransform() reports it.
.int_isDisplacementFieldFile <- function(file) {
  if (grepl("\\.(nii|nii\\.gz|nrrd|nhdr|mha|mhd)$", file, ignore.case = TRUE)) {
    return(TRUE)
  }
  tx <- tryCatch(readAntsrTransform(file), error = function(e) NULL)
  !is.null(tx) && identical(tx@type, "DisplacementFieldTransform")
}
