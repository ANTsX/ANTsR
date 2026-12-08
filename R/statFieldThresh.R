#' Produces a threshold value based on cluster or voxel level statistics
#'
#' @param x statistical map of class antsImage
#' @param pval p-value for determining threshold
#' @param nvox minimum desired cluster size (in voxels)
#' @param n number of images in conjunction
#' @param fwhm full width at half maxima
#' @param resels resolution elements in search region
#' @param df degrees of freedom expressed as df = c(degrees of interest, degrees of error).
#' Following \code{\link{euler}}, T- and chi-square fields use \code{df[2]},
#' F-fields use \code{df[1]} and \code{df[2]}.
#' @param fieldType
#' \describe{
#' \item{T: }{T-field}
#' \item{F: }{F-field}
#' \item{X: }{Chi-square field'}
#' \item{Z: }{Gaussian field}
#' }
#' @param threshType
#' \describe{
#' 	\item{cRFT: }{computes a threshold per expected cluster level probability}
#' 	\item{pRFT: }{uses the mask and pval calculates the minimum statistical threshold}
#' 	\item{cFDR: }{cluster-extent FDR at the primary height \code{pp} (as \code{spm_uc_clusterFDR})}
#' 	\item{pFDR: }{topological peak FDR on local maxima above the primary height \code{pp} (as \code{spm_uc_peakFDR})}
#' }
#' @param pp primary (initial) p-value threshold used in FDR methods
#' @param verbose enables verbose output
#' @param RPVImg optional resels-per-voxel image (e.g. from
#' \code{\link{estSmooth}}); with \code{"cFDR"} cluster extents are then
#' measured in resels from it, as in \code{\link{rftResults}}, instead of
#' with the global \code{fwhm}
#' @return Outputs a statistical value to be used for threshold a SPM.
#' For \code{"cFDR"} this is the primary height, with the FDR cluster-extent
#' threshold in resels in \code{attr(u, "extentResels")}: exactly the clusters of
#' at least that many resels pass.  Without \code{RPVImg} resels are
#' proportional to voxels, and the same threshold in voxels (at least
#' \code{nvox}) is also given in \code{attr(u, "k")}.  With \code{RPVImg} no
#' voxel count separates passing from failing clusters, so \code{attr(u, "k")}
#' is not set; use \code{\link{rftResults}} for the passing clusters.
#' \code{RPVImg} must be on the grid of \code{x}.
#' @details
#'
#' A statistical threshold level is determined using the estimated p-value \code{pval}
#' given the provided parameters. "cRFT" and "pRFT" specify the method of estimation
#' should use RFT cluster and peak statistic estimates respectively.
#' The threshold is the lowest height with a corrected p-value of at most
#' \code{pval}, found by stepping down from the largest finite value (in steps
#' of 0.01, or 1/10000 of the value range if larger) and bisecting the step
#' where the p-value first exceeds \code{pval}. The corrected p-value need not
#' be monotone in the height, so a crossing narrower than the step can be
#' missed; if no sampled height fails, the smallest finite value is returned
#' with a warning.
#'
#' In addition to RFT based thresholds the user may choose to utilize
#' topological false-discovery rate (FDR) thresholds (Chumbley et al., 2010).
#' Both use a primary p-value threshold (default \code{pp = .001}) to define a
#' primary height. "pFDR" applies Benjamini-Hochberg at \code{pval} to the
#' conditional p-values of the local maxima above that height,
#' \eqn{E[EC](z_i) / E[EC](u)}, and returns the observed height of the last
#' peak that passes, so the threshold is never below the primary height.
#' A local maximum is a connected plateau (full connectivity: 8 neighbours in
#' 2D, 26 in 3D) of voxels with the same value and no strictly greater
#' neighbour outside it; a flat plateau therefore counts as a single peak.
#' Non-finite voxels (\code{NA}, \code{NaN}, \code{Inf}, \code{-Inf}) are
#' treated as absent, like voxels outside the image: they are never peaks and
#' never prevent a finite neighbour from being one.
#' "cFDR" keeps the primary height and applies Benjamini-Hochberg to the
#' uncorrected cluster-extent p-values of the clusters at that height; the
#' smallest passing extent is returned (see Value).  Clusters are the
#' connected components of finite voxels at or above the height, with the
#' same full connectivity as the local maxima.
#'
#' It is important that the user recognize that when statistical analyses are computed
#' using RFT that the threshold level plays a role in predicting the p-value. This is
#' because the probability of obtaining results is weighted against the probability of
#' any occurence given the threshold. For example, if two clusters where exactly the
#' same but had one was obtained using a lower threshold it would have a lower p-value.
#' This has been shown with a power analysis using similar parameters to those presented
#' herein with the additional variable of signal characteristics to demonstrate the effect
#' of image modality on analysis (Friston et al., 1996). Therefore, parameters should be
#' chosen according to the type of analysis being performed (fMRI, PET, or VBM) and the
#' hypothesis being tested. Due to widely varying oppinions on appropriate thresholding
#' procedures no specific recommendations are made here. This function simply facilitates
#' the use of several approaches that users may utilize after consulting available literature.
#'
#' @references
#' Chumbley J., (2010) Topological FDR for neuroimaging
#'
#' Friston K.J., (1994) Assessing the Significance of Focal Activations Using Their Spatial Extent
#'
#' Friston K.J., (1996) Detecting Activations in PET and fMRI: Levels of Inference and Power
#' @author Zachary P. Christensen
#' @examples
#' \dontrun{
#' # threshold according to estimated peak height
#' thresh_image <- statFieldThresh(timg, .05, 10, 1, mysmooth$fwhm,
#'   c(1, fit$df.residual),
#'   fieldType = "T",
#'   threshType = pRFT
#' )
#' }
#' @export statFieldThresh
statFieldThresh <- function(x, pval, nvox, n, fwhm, resels, df,
                            fieldType, threshType, pp = .001, verbose = FALSE,
                            RPVImg = NULL) {
  D <- x@dimension
  vox2res <- 1 / prod(fwhm)
  k <- nvox * vox2res
  # RFT based thresholding ------------------------------------------------------------------------------------------
  if (threshType == "cRFT" | threshType == "pRFT") {
    kk <- if (threshType == "cRFT") k else 0
    alphaAt <- function(u) {
      rftPval(D = D, c = 1, k = kk, u = u, n = n, resels = resels, df = df,
        fieldType = fieldType)$Pcor
    }
    # candidate heights lie between the smallest and largest finite values
    # of x (an Inf voxel would never step down, and no height below the
    # smallest value thresholds anything more)
    xfin <- as.array(x)
    xfin <- xfin[is.finite(xfin)]
    hi <- max(xfin)
    lower <- min(xfin)
    if (alphaAt(hi) > pval) {
      stop("No voxels survive threshold given the parameters")
    }
    # walk down (in steps of .01, or 1/10000 of the range if that is
    # larger, so the walk stays finite) to the first sampled height whose
    # corrected p-value exceeds pval, never below the smallest value, then
    # bisect that step: u is the lowest height found with a corrected
    # p-value of at most pval (stepping alone overshot it).  The corrected
    # p-value need not be monotone, so a crossing narrower than the step
    # can be missed
    step <- max(.01, (hi - lower) / 10000)
    repeat {
      lo <- max(hi - step, lower)
      if (lo >= hi || !isTRUE(alphaAt(lo) <= pval)) break
      hi <- lo
    }
    if (hi <= lower) {
      # no sampled height down to the smallest value fails, e.g. when the
      # search region is so small that the corrected p-value never exceeds
      # pval (or exceeds it only between two sampled heights)
      warning(
        "No crossing found: the corrected p-value is at most pval at every ",
        "sampled height (step ", signif(step, 3), ") from the largest down ",
        "to the smallest finite value of x; returning the smallest value as ",
        "the threshold. A crossing narrower than the step may be missed."
      )
      u <- lower
    } else {
      for (i in seq_len(60)) {
        mid <- (lo + hi) / 2
        if (mid <= lo || mid >= hi) break
        if (isTRUE(alphaAt(mid) <= pval)) hi <- mid else lo <- mid
      }
      u <- hi
    }

    # FDR based thresholding ------------------------------------------------------------------------------------------
  } else if (threshType == "cFDR" | threshType == "pFDR") {
    # primary height for the given fieldType; degrees of freedom follow
    # the conventions used in euler() (Worsley et al., 1996): T and
    # chi-square fields use df[2], F-fields use df[1] and df[2]
    stat <- .int_upperTailQuantile(pp, df, fieldType)
    if (threshType == "pFDR") {
      # topological peak FDR (Chumbley et al., 2010; spm_uc_peakFDR): BH on
      # the conditional p-values of local maxima above the primary height,
      # p_i = E[EC](peak_i) / E[EC](stat).  The threshold is the observed
      # height of the last peak that passes.  rftResults() reports the same
      # adjusted values (.int_peakFDR).
      pk <- .int_peakFDR(as.array(x), stat,
        D = D, n = n, resels = resels, df = df, fieldType = fieldType,
        verbose = verbose
      )
      if (length(pk$values) == 0) {
        stop("No voxels survive the primary threshold given the parameters")
      }
      passing <- pk$q <= pval
      if (!any(passing)) {
        stop("No voxels survive FDR threshold given the parameters")
      }
      u <- max(min(pk$values[passing]), stat)
    } else {
      # cluster FDR (spm_uc_clusterFDR): clusters at the fixed primary
      # height, BH on their uncorrected extent p-values P(extent >= k | stat).
      # The height stays at the primary threshold; the passing extent
      # threshold is returned as attributes (see Value).  rftResults() reports
      # the same clusters and adjusted values (.int_clusterFDR).
      cl <- .int_clusterFDR(x, stat,
        D = D, n = n, resels = resels, df = df, fieldType = fieldType,
        vox2res = vox2res, RPVImg = RPVImg, verbose = verbose
      )
      if (length(cl$labels) == 0) {
        stop("No voxels survive the primary threshold given the parameters")
      }
      passing <- cl$q <= pval
      if (!any(passing)) {
        stop("No voxels survive FDR threshold given the parameters")
      }
      u <- stat
      # BH passes every cluster whose extent p-value is at most the cutoff,
      # and that p-value falls with the extent in resels, so the passing set
      # is exactly the clusters of at least extentResels resels
      attr(u, "extentResels") <- min(cl$K[passing])
      if (is.null(RPVImg)) {
        # resels are proportional to voxels: the same set as a voxel cutoff
        attr(u, "k") <- max(min(cl$voxels[passing]), nvox)
      }
    }
  }
  u
}

# Peak FDR q-values (BH-adjusted conditional peak p-values
# E[EC](peak) / E[EC](h)) of every local maximum at or above height h.
# Used both to choose the pFDR threshold and to report Pfdr in rftResults(),
# so the two always agree.
.int_peakFDR <- function(xarr, h, D, n, resels, df, fieldType,
                         verbose = FALSE) {
  lm <- .int_localMaxima(xarr, h, index = TRUE)
  ord <- order(lm$values, decreasing = TRUE)
  values <- lm$values[ord]
  index <- lm$index[ord]
  if (length(values) == 0) {
    return(list(values = numeric(0), index = integer(0), q = numeric(0)))
  }
  Eh <- rftPval(D = D, c = 1, k = 0, u = h, n = n, resels = resels,
    df = df, fieldType = fieldType)$Ec
  if (isTRUE(verbose)) {
    progress <- txtProgressBar(min = 0, max = length(values), style = 3)
  }
  ps <- numeric(length(values))
  for (i in seq_along(values)) {
    ps[i] <- rftPval(D = D, c = 1, k = 0, u = values[i], n = n,
      resels = resels, df = df, fieldType = fieldType)$Ec / Eh
    if (isTRUE(verbose)) setTxtProgressBar(progress, i)
  }
  if (isTRUE(verbose)) close(progress)
  list(values = values, index = index, q = p.adjust(pmin(ps, 1), "BH"))
}

# Extent of each labelled cluster in resels: voxels / prod(fwhm), or, with
# an RPV image, from the resels per voxel inside the cluster.
.int_clusterResels <- function(clust, labels, voxels, vox2res, RPVImg = NULL) {
  if (is.null(RPVImg)) {
    return(voxels * vox2res)
  }
  RPVImg <- check_ants(RPVImg)
  vapply(seq_along(labels), function(i) {
    cmask <- thresholdImage(clust, labels[i], labels[i])
    lkc <- sum(RPVImg[cmask == 1]) / voxels[i]
    iv <- matrix(resels(cmask, c(1, 1, 1)), nrow = 1)
    as.numeric(iv %*% matrix(c(1 / 2, 2 / 3, 2 / 3, 1), ncol = 1)) * lkc
  }, numeric(1))
}

# Stop unless RPVImg is an image on the grid of x (same dimensions, spacing,
# origin and direction): it is read voxel by voxel against clusters of x.
# Origin offsets are measured in voxels along each axis.
.int_checkRPVGrid <- function(x, RPVImg) {
  if (!is.antsImage(RPVImg)) {
    stop("RPVImg must be an antsImage")
  }
  sp <- antsGetSpacing(x)
  dr <- antsGetDirection(x)
  ok <- identical(as.integer(dim(x)), as.integer(dim(RPVImg))) &&
    all(abs(antsGetSpacing(RPVImg) - sp) <= 1e-4 * sp) &&
    max(abs(antsGetDirection(RPVImg) - dr)) <= 1e-4 &&
    all(abs(crossprod(dr, antsGetOrigin(RPVImg) - antsGetOrigin(x))) <=
      1e-3 * sp)
  if (!ok) {
    stop(
      "RPVImg is not on the same grid (dimensions, spacing, origin and ",
      "direction) as x; resample it to x first"
    )
  }
  invisible(TRUE)
}

# Every cluster of x at height u (finite voxels only, any size): labels,
# voxel counts, extents in resels, uncorrected extent p-values and their
# BH-adjusted q-values.  Used both to choose the cFDR extent and to report
# Pfdr in rftResults(), with the same extent model.
.int_clusterFDR <- function(x, u, D, n, resels, df, fieldType, vox2res,
                            RPVImg = NULL, verbose = FALSE) {
  if (!is.null(RPVImg)) {
    RPVImg <- check_ants(RPVImg)
    .int_checkRPVGrid(x, RPVImg)
  }
  # label the binary image of finite voxels at or above u, so that a
  # non-finite voxel is never part of a cluster whatever u is; clusters use
  # full connectivity (8 neighbours in 2D, 26 in 3D), as the local maxima
  # do, so every cluster contains its own highest peak
  xarr <- as.array(x)
  above <- is.finite(xarr) & xarr >= u
  clust <- labelClusters(as.antsImage(above * 1, reference = x),
    minClusterSize = 1, minThresh = 0.5, maxThresh = 1.5,
    fullyConnected = TRUE
  )
  carr <- as.array(clust)
  labels <- sort(unique(carr[carr > 0]))
  voxels <- vapply(labels, function(lab) sum(carr == lab), numeric(1))
  K <- .int_clusterResels(clust, labels, voxels, vox2res, RPVImg)
  if (isTRUE(verbose) && length(K)) {
    progress <- txtProgressBar(min = 0, max = length(K), style = 3)
  }
  p <- numeric(length(K))
  for (i in seq_along(K)) {
    p[i] <- rftPval(D = D, c = 1, k = K[i], u = u, n = n, resels = resels,
      df = df, fieldType = fieldType)$Punc
    if (isTRUE(verbose)) setTxtProgressBar(progress, i)
  }
  if (isTRUE(verbose) && length(K)) close(progress)
  list(
    clust = clust, labels = labels, voxels = voxels, K = K, p = p,
    q = if (length(p)) p.adjust(p, "BH") else numeric(0)
  )
}

# quantile with upper-tail probability p for the given field type
.int_upperTailQuantile <- function(p, df, fieldType) {
  switch(fieldType,
    Z = qnorm(p, lower.tail = FALSE),
    T = qt(p, df[2], lower.tail = FALSE),
    F = qf(p, df[1], df[2], lower.tail = FALSE),
    X = qchisq(p, df[2], lower.tail = FALSE),
    stop("fieldType must be one of Z, T, F or X")
  )
}

# Values of the local maxima at or above height u, one value per peak.
#
# A peak is a connected plateau (full connectivity: 8 neighbours in 2D, 26 in
# 3D) of voxels sharing the same value, none of whose neighbours outside the
# plateau is strictly greater.  A single voxel is a plateau of size one, so a
# flat region of equal maximal value counts as one peak, not one per voxel.
#
# Non-finite voxels (NA, NaN, Inf, -Inf) are treated as absent, like voxels
# outside the image: they are never peaks, never join a plateau, and never
# stop a finite neighbour from being a peak.
#
# With index = TRUE, a list of the values and, for each peak, the linear
# index of one of its voxels, so a peak can be located rather than matched
# by height.
.int_localMaxima <- function(arr, u, index = FALSE) {
  d <- dim(arr)
  if (is.null(d)) d <- length(arr)
  D <- length(d)
  v <- as.vector(arr)
  cand <- which(is.finite(v) & v >= u)
  if (length(cand) == 0) {
    if (index) return(list(values = numeric(0), index = integer(0)))
    return(numeric(0))
  }
  # pad by one voxel on every side; absent (padding or non-finite) = -Inf
  pd <- d + 2
  padded <- array(-Inf, pd)
  inner <- as.matrix(expand.grid(lapply(d, function(n) seq_len(n) + 1)))
  pidx <- (inner - 1) %*% cumprod(c(1, pd[-D])) + 1
  padded[pidx] <- ifelse(is.finite(v), v, -Inf)
  # linear offsets of the 3^D - 1 neighbours in the padded array
  offsets <- as.matrix(expand.grid(rep(list(-1:1), D)))
  offsets <- offsets[rowSums(abs(offsets)) > 0, , drop = FALSE]
  loff <- as.vector(offsets %*% cumprod(c(1, pd[-D])))

  cp <- pidx[cand]
  cv <- v[cand]
  dominated <- logical(length(cand))
  for (o in loff) {
    dominated <- dominated | (padded[cp + o] > cv)
  }
  # label plateaus: propagate the smallest label across equal-valued
  # neighbours until stable
  labpad <- rep(Inf, prod(pd))
  lab <- seq_along(cand)
  repeat {
    labpad[cp] <- lab
    old <- lab
    for (o in loff) {
      same <- padded[cp + o] == cv
      lab[same] <- pmin(lab[same], labpad[cp[same] + o])
    }
    if (identical(lab, old)) break
  }
  peaklabs <- setdiff(unique(lab), unique(lab[dominated]))
  first <- match(peaklabs, lab)
  if (index) {
    return(list(values = cv[first], index = cand[first]))
  }
  cv[first]
}
