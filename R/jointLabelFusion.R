#' joint label and intensity fusion
#'
#' A multiple atlas voting scheme to customize labels for a new subject. This
#' function will also perform intensity fusion. It almost directly calls the
#' \code{C++} in the ANTs executable so is much faster than other variants in ANTsR.
#' One may want to normalize image intensities for each input image before
#' passing to this function.  If no labels are passed, we do intensity fusion.
#' Note on computation time: the underlying \code{C++}
#' is multithreaded.  You can control the number of threads by setting the
#' environment variable \code{ITK_GLOBAL_DEFAULT_NUMBER_OF_THREADS} e.g. to use all or
#' some of your CPUs.  This will improve performance substantially. For instance,
#' on a macbook pro from 2015, 8 cores improves speed by about 4x.
#'
#' @param targetI antsImage to be approximated
#' @param targetIMask mask: its non-zero voxels (e.g. 1 or 255) are inside it
#' @param atlasList list containing antsImages with intensity images
#' @param beta weight sharpness, default to 2
#' @param rad neighborhood radius, default to 2
#' @param labelList optional list containing antsImages with segmentation labels
#' @param rho ridge penalty increases robustness to outliers but also
#'   makes image converge to average
#' @param usecor if \code{TRUE} (the current default), use correlation
#' (\code{"PC"}) as the local similarity; if \code{FALSE}, use mean squares
#' (\code{"MSQ"}). The default will change to \code{FALSE}, as in ANTsPy, in
#' a future version; a warning (once per session) is given when
#' \code{usecor} is not set. Set it explicitly to keep results stable.
#' @param rSearch radius of search, default is 3
#' @param nonnegative constrain weights to be non-negative
#' @param maxLabelPlusOne boolean
#' this will add max label plus one to the non-zero parts of each label where the target mask
#' is greater than one.  NOTE: this will have a side effect of adding to the original label
#' images that are passed to the program.  It also guarantees that every position in the
#' labels have some label, rather than none.  Ie it guarantees to explicitly parcellate the
#' input data.
#' @param noZeroes boolean will zero out target mask regions that have any zero label.
#' this prevents JLF from computing a solution in regions not covered by the initial library.
#' @param verbose boolean
#' @return approximated image, segmentation and probabilities
#' @author Brian B. Avants, Hongzhi Wang, Paul Yushkevich, Nicholas J. Tustison
#' @keywords fusion
#' @keywords template
#' @examples
#'
#' set.seed(123)
#' ref <- ri(1)
#' ref <- resampleImage(ref, c(50, 50), 1, 0)
#' ref <- iMath(ref, "Normalize")
#' mi <- ri(2)
#' mi2 <- ri(3)
#' mi3 <- ri(4)
#' mi4 <- ri(5)
#' mi5 <- ri(6)
#' refmask <- getMask(ref)
#' refmask <- iMath(refmask, "ME", 2) # just to speed things up
#' ilist <- list(mi, mi2, mi3, mi4, mi5)
#' seglist <- list()
#' for (i in 1:length(ilist))
#' {
#'   ilist[[i]] <- iMath(ilist[[i]], "Normalize")
#'   mytx <- antsRegistration(
#'     fixed = ref, moving = ilist[[i]],
#'     typeofTransform = c("Affine"), verbose = TRUE
#'   )
#'   mywarpedimage <- antsApplyTransforms(
#'     fixed = ref,
#'     moving = ilist[[i]],
#'     transformlist = mytx$fwdtransforms
#'   )
#'   ilist[[i]] <- mywarpedimage
#'   seg <- thresholdImage(ilist[[i]], "Otsu", 3)
#'   seglist[[i]] <- seg
#' }
#' r <- 2
#' pp <- jointLabelFusion(ref, refmask, ilist,
#'   rSearch = 2,
#'   labelList = seglist, rad = rep(r, length(dim(ref)))
#' )
#' pp2 <- jointLabelFusion(ref, refmask, ilist,
#'   rSearch = 2,
#'   labelList = seglist, rad = rep(r, length(dim(ref)))
#' )
#' testthat::expect_equal(pp2$segmentation, pp$segmentation)
#' pp <- jointLabelFusion(ref, refmask, ilist,
#'   rSearch = 2,
#'   rad = rep(r, length(dim(ref)))
#' )
#'
#' \dontrun{
#' ref <- antsImageRead(getANTsRData("ch2"))
#' n <- 50
#' ref <- resampleImage(ref, c(n, n, n), 1, 0)
#' ref <- iMath(ref, "Normalize")
#' refmask <- getMask(ref)
#' ilist <- list()
#' seglist <- list()
#' for (k in 1:5) {
#'   mi <- antsImageClone(ref) + rnorm(n^3, 0, 0.1)
#'   mykseg <- kmeansSegmentation(mi, 3, refmask)$segmentation
#'   ilist[[k]] <- mi
#'   seglist[[k]] <- mykseg
#' }
#' pp <- jointLabelFusion(ref, refmask, ilist,
#'   rSearch = 2,
#'   labelList = seglist, rad = rep(2, length(dim(ref))), verbose = TRUE
#' )
#' plot(ref, pp$segmentation)
#' plot(pp$intensity)
#' }
#'
#' @export jointLabelFusion
jointLabelFusion <- function(
    targetI,
    targetIMask,
    atlasList,
    beta = 4,
    rad = 2,
    labelList = NULL,
    rho = 0.01,
    usecor = TRUE,
    rSearch = 3,
    nonnegative = FALSE,
    maxLabelPlusOne = FALSE,
    noZeroes = FALSE,
    verbose = FALSE) {
  if (missing(usecor)) {
    .int_warnOnce(
      "jointLabelFusion",
      "jointLabelFusion(): `usecor` defaults to TRUE (correlation, \"PC\"); ",
      "this default will change to FALSE (mean squares, \"MSQ\", as ANTsPy) ",
      "in a future version of ANTsR. Set `usecor` explicitly to keep results ",
      "stable."
    )
  }
  targetI <- check_ants(targetI)
  # a 0/1 copy of the mask (so that noZeroes does not modify the caller's
  # mask in place): the labels are read where the mask is 1 and the
  # segmentation is multiplied by it, so a mask with 255 for foreground
  # found no labels and turned label 3 into 765. Non-zero is foreground.
  targetIMask <- check_ants(targetIMask)
  maskValues <- as.array(targetIMask)
  targetIMask <- as.antsImage(
    array(as.numeric(!is.na(maskValues) & maskValues != 0), dim = dim(maskValues)),
    pixeltype = "float", spacing = antsGetSpacing(targetIMask),
    origin = antsGetOrigin(targetIMask), direction = antsGetDirection(targetIMask)
  )
  if (length(atlasList) < 2) {
    stop("jointLabelFusion requires at least 2 atlases.")
  }
  segpixtype <- "unsigned int"
  if (is.null(labelList)) doJif <- TRUE else doJif <- FALSE
  if (!doJif) {
    if (length(labelList) != length(atlasList)) {
      stop("length(labelList) != length(atlasList)")
    }
    if (noZeroes) {
      for (n in 1:length(labelList)) {
        targetIMask[labelList[[n]] == 0] <- 0
      }
    }
    inlabs <- sort(unique(labelList[[1]][targetIMask == 1]))
    # voxels with a label in any atlas. A logical OR, not a sum: the sum of
    # two unsigned char 128 labels wrapped to 0 and dropped those voxels
    anyLabel <- labelList[[1]] != 0
    for (n in seq_along(labelList)[-1]) {
      inlabs <- sort(unique(c(inlabs, labelList[[n]][targetIMask == 1])))
      anyLabel <- anyLabel | (labelList[[n]] != 0)
    }
    maxLab <- max(inlabs)
    if (maxLabelPlusOne && maxLab + 1 > 2^32 - 1) {
      stop("maxLabelPlusOne needs a label for the background above every ",
        "label, but the largest label, ", format(maxLab, scientific = FALSE),
        ", is the largest unsigned int label.")
    }
    if (maxLabelPlusOne) {
      # work on copies in the label type used below: assigning into the
      # caller's images changed them in place, and maxLab + 1 = 256 would
      # wrap to 0 in an unsigned char image
      labelList <- lapply(labelList, function(x) {
        x <- antsImageClone(x, segpixtype)
        x[x == 0] <- maxLab + 1
        x
      })
    }
    mymask <- antsImageClone(targetIMask)
    mymask[anyLabel == 0] <- 0
  } else {
    mymask <- (targetIMask)
  }
  tdir <- tempdir()
  segdir <- tempdir()
  osegfn <- tempfile(pattern = "antsr", tmpdir = segdir, fileext = "myseg.nii.gz")
  if (file.exists(osegfn)) file.remove(osegfn)
  probs <- tempfile(pattern = "antsr", tmpdir = tdir, fileext = "prob%02d.nii.gz")
  probsbase <- basename(probs)
  searchpattern <- sub("%02d", "*", probsbase)
  mydim <- as.numeric(targetIMask@dimension)
  if (!doJif) {
    outimg <- new("antsImage", segpixtype, mydim)
    outimgi <- new("antsImage", "float", mydim)
    outs <- paste("[",
      antsrGetPointerName(outimg), ",",
      antsrGetPointerName(outimgi), ",", probs, "]",
      sep = ""
    )
  } else {
    outimgi <- new("antsImage", "float", mydim)
    outs <- antsrGetPointerName(outimgi)
  }
  # this is a temporary FIXME for some type issue i cant figure out right now
  #  outs <- paste("[",
  #    osegfn,",",
  #    antsrGetPointerName(outimgi), ",", probs, "]", sep = "")
  mymask <- antsImageClone(mymask, segpixtype)
  if (length(rad) == 1) myrad <- rep(rad, mydim) else myrad <- rad
  if (length(myrad) != mydim) {
    stop("patch radius dimensionality must equal image dimensionality")
  }
  myrad <- paste(myrad, collapse = "x")
  if (verbose == TRUE) vnum <- 1 else vnum <- 0
  if (nonnegative == TRUE) nnum <- 1 else nnum <- 0
  myargs <- list(
    d = mydim,
    t = targetI,
    a = rho, # or alpha in the paper
    b = beta,
    c = nnum, # constrain non-negative
    p = myrad, # patch radius
    m = if (usecor) "PC" else "MSQ",
    s = rSearch,
    #    e =     # -e, --exclusion-image label[exclusionImage] # FIXME
    x = mymask,
    o = outs,
    v = vnum
  )
  # now add the intensity and label images
  kct <- length(myargs)
  for (k in 1:length(atlasList))
  {
    kct <- kct + 1
    myargs[[kct]] <- atlasList[[k]]
    names(myargs)[[kct]] <- "g"
    if (!doJif) {
      kct <- kct + 1
      castseg <- antsImageClone(labelList[[k]], segpixtype)
      myargs[[kct]] <- castseg
      names(myargs)[[kct]] <- "l"
    }
  }
  ANTsRCore::antsJointFusion(.int_antsProcessArguments(c(myargs)))
  if (doJif) {
    return(outimgi)
  }
  probsout <- list.files(
    path = tdir,
    pattern = glob2rx(searchpattern), full.names = TRUE,
    recursive = FALSE
  )

  segmentation_numbers <- rep(NA, length(probsout))
  for (i in 1:length(probsout)) {
    temp <- unlist(strsplit(probsout[i], "prob"))
    segnum <- as.numeric(tools::file_path_sans_ext(temp[length(temp)], TRUE))
    # ANTs writes the (unsigned int) label as a signed int, so labels above
    # 2^31 - 1 appear negative (2147483648 as -2147483648); as.integer()
    # also gave NA for them
    if (!is.na(segnum) && segnum < 0) segnum <- segnum + 2^32
    segmentation_numbers[i] <- segnum
  }

  probimgs <- imageFileNames2ImageList(probsout)

  if (!maxLabelPlusOne) {
    segmat <- imageListToMatrix(probimgs, mymask)
    finalsegvec <- apply(segmat, FUN = which.max, MARGIN = 2)
    finalsegvec2 <- finalsegvec * 0

    for (i in 1:length(probsout)) {
      finalsegvec2[finalsegvec == i] <- segmentation_numbers[i]
    }

    outimg <- makeImage(mymask, finalsegvec2) * mymask
    return(list(
      segmentation = outimg,
      intensity = outimgi,
      probabilityimages = probimgs,
      segmentationNumbers = segmentation_numbers,
      jlfmask = mymask
    ))
  } else {
    # the synthetic background class is maxLab + 1, and it has no probability
    # image when no background voxel is in the mask. Dropping the highest
    # class regardless erased the highest real label (and, with one
    # foreground label, left no labels at all).
    themaxlab <- which(segmentation_numbers == maxLab + 1)
    if (length(themaxlab) == 1) {
      backgroundProb <- probimgs[[themaxlab]]
      segmentation_numbers <- segmentation_numbers[-themaxlab]
      probsout <- probsout[-themaxlab]
      probimgs <- probimgs[-themaxlab]
    } else {
      backgroundProb <- probimgs[[1]] * 0
    }
    segmat <- imageListToMatrix(probimgs, mymask)
    fgndProb <- colSums(segmat)
    finalsegvec <- apply(segmat, FUN = which.max, MARGIN = 2)
    finalsegvec2 <- finalsegvec * 0
    for (i in 1:length(probsout)) {
      finalsegvec2[finalsegvec == i] <- segmentation_numbers[i]
    }
    outimg <- makeImage(mymask, finalsegvec2) * mymask

    # next decide what is "background" based on the sum of the first k labels vs the prob of the last one
    firstK <- probimgs[[1]] * 0
    for (i in 1:length(probimgs)) {
      firstK <- firstK + probimgs[[i]]
    }

    segmat <- imageListToMatrix(list(backgroundProb, firstK), mymask)
    bkgsegvec <- apply(segmat, FUN = which.max, MARGIN = 2) - 1
    bkgdseg <- makeImage(mymask, bkgsegvec) * mymask
    return(list(
      segmentation = outimg * bkgdseg,
      segmentation_raw = outimg,
      intensity = outimgi,
      probabilityimages = probimgs,
      segmentationNumbers = segmentation_numbers,
      backgroundProb = backgroundProb,
      jlfmask = mymask
    ))
  }
}





#' local joint label and intensity fusion
#'
#' A local version of joint label fusion that focuses on one or more specific labels.
#' This is primarily different from standard JLF because it performs registration
#' on a per label basis and focuses JLF on the label(s) alone.  It requires an
#' initial segmentation of the target region which can be provided either by
#' a manual or automated initialization.  Registration by SyN is a good choice
#' for the latter approach.
#'
#' @param targetI antsImage to be labeled
#' @param whichLabels label number(s) from the library on which to focus
#' @param targetMask a mask for the target image (optional), passed to joint fusion
#' @param initialLabel the initial approximate label(s) for the target region.
#' @param atlasList list containing antsImages with intensity images
#' @param labelList list containing antsImages with segmentation labels
#' @param submaskDilation amount to dilate initial mask to define region on which
#' we perform focused registration
#' @param typeofTransform passed to \code{antsRegistration}.
#' @param affMetric the metric for the affine part (GC, mattes, meansquares)
#' @param synMetric the metric for the syn part (CC, mattes, meansquares, demons)
#' @param synSampling the nbins or radius parameter for the syn metric
#' @param regIterations vector of iterations for syn.  we will set the smoothing
#' and multi-resolution parameters based on the length of this vector.
#' passed to \code{antsRegistration}.
#' @param affIterations vector of iterations for low-dimensional transforms.
#' @param localMaskTransform type of transform for local mask initialization;
#' would usually set to Rigid, Similarity or Affine
#' @param maxLabelPlusOne boolean
#' this will add max label plus one to the non-zero parts of each label where the target mask
#' is greater than one.  NOTE: this will have a side effect of adding to the original label
#' images that are passed to the program.  It also guarantees that every position in the
#' labels have some label, rather than none.  Ie it guarantees to explicitly parcellate the
#' input data.
#' @param noZeroes boolean will zero out target mask regions that have any zero label.
#' this prevents JLF from computing a solution in regions not covered by the initial library.
#' @param verbose boolean
#' @param ... extra parameters passed to JLF
#' @return label probabilities and segmentations
#' @author Brian B. Avants
#' @keywords fusion
#' @keywords template
#'
#' @export localJointLabelFusion
localJointLabelFusion <- function(
    targetI,
    whichLabels,
    targetMask,
    initialLabel,
    atlasList,
    labelList,
    submaskDilation = 10,
    typeofTransform = "SyN",
    affMetric = "meansquares",
    synMetric = "mattes",
    synSampling = 32,
    regIterations = c(40, 20, 0),
    affIterations,
    localMaskTransform,
    maxLabelPlusOne = FALSE,
    noZeroes = FALSE,
    verbose = FALSE,
    ...) {
  #  reg = antsRegistration( targetI, template, typeofTransform = typeofTransform )
  # isolate region
  myregion <- maskImage(initialLabel, initialLabel, level = whichLabels, binarize = FALSE)
  if (max(myregion) == 0) {
    myregion <- thresholdImage(initialLabel, 1, Inf)
  }
  if (max(myregion) == 0) stop(paste("Target Mask is empty in maskImage call in localJointLabelFusion"))
  myregionb <- thresholdImage(myregion, 1, Inf)
  myregionAroundRegion <- iMath(myregionb, "MD", submaskDilation)
  # non-zero is inside targetMask: multiplying by a 255 mask made the region
  # 255, so the crops below (at label 1) found nothing
  if (!missing(targetMask)) {
    myregionAroundRegion <- myregionAroundRegion * (check_ants(targetMask) != 0)
  }
  croppedImage <- cropImage(targetI, myregionAroundRegion)
  croppedMask <- cropImage(myregionAroundRegion, myregionAroundRegion)
  croppedRegion <- cropImage(myregion, myregionAroundRegion)
  croppedmappedImages <- list()
  croppedmappedSegs <- list()
  if (missing(localMaskTransform)) localMaskTransform <- "Similarity"
  for (k in 1:length(atlasList)) {
    if (verbose) cat(paste0(k, "..."))
    initMap <- NA
    libregion <- maskImage(labelList[[k]], labelList[[k]], level = whichLabels, binarize = FALSE)
    if (max(libregion) == 0) stop(paste("Lib Mask is empty in maskImage call in localJointLabelFusion: case:", k))
    if (missing(affIterations)) {
      initMap <- tryCatch(
        {
          antsRegistration(
            smoothImage(croppedRegion, 1, sigmaInPhysicalCoordinates = FALSE),
            smoothImage(libregion, 1, sigmaInPhysicalCoordinates = FALSE),
            typeofTransform = localMaskTransform, affMetric = affMetric,
            samplingPercentage = 1.0,
            estimateLearningRateOnce = TRUE,
            verbose = verbose
          )$fwdtransforms
        },
        error = function(e) {
        }, finally = {
        }
      )
    } else {
      initMap <- tryCatch(
        {
          antsRegistration(
            smoothImage(croppedRegion, 1, sigmaInPhysicalCoordinates = FALSE),
            smoothImage(libregion, 1, sigmaInPhysicalCoordinates = FALSE),
            typeofTransform = localMaskTransform, affMetric = affMetric,
            samplingPercentage = 1.0,
            estimateLearningRateOnce = TRUE,
            affIterations = affIterations,
            verbose = verbose
          )$fwdtransforms
        },
        error = function(e) {
        }, finally = {
        }
      )
    }
    initMapOk <- length(initMap) > 0 && !any(is.na(initMap))
    if (initMapOk) {
      rr <- readAntsrTransform(initMap[1])
      initMapOk <- all(!is.na(getAntsrTransformParameters(rr)))
    }
    if (initMapOk) {
      localReg <- antsRegistration(croppedImage, atlasList[[k]],
        regIterations = regIterations, synMetric = synMetric, synSampling = synSampling,
        typeofTransform = typeofTransform, initialTransform = initMap, verbose = verbose
      )
      transformedImage <- antsApplyTransforms(
        croppedImage, atlasList[[k]],
        localReg$fwdtransforms
      )
      transformedLabels <- antsApplyTransforms(croppedImage, labelList[[k]],
        localReg$fwdtransforms,
        interpolator = "nearestNeighbor"
      )
      croppedmappedImages[[k]] <- transformedImage
      croppedmappedSegs[[k]] <- transformedLabels
    }
  }
  croppedmappedImages <- croppedmappedImages[!sapply(croppedmappedImages, is.null)]
  croppedmappedSegs <- croppedmappedSegs[!sapply(croppedmappedSegs, is.null)]
  return(list(
    jlf = jointLabelFusion(
      croppedImage,
      croppedMask,
      atlasList = croppedmappedImages,
      labelList = croppedmappedSegs,
      maxLabelPlusOne = maxLabelPlusOne,
      noZeroes = noZeroes,
      verbose = verbose, ...
    ),
    croppedmappedImages = croppedmappedImages,
    croppedmappedSegs = croppedmappedSegs
  ))
}
