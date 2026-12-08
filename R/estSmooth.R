#' Estimate image smoothness
#'
#' Estimates smoothness of a single image or image matrix
#'
#' @param x may be an image of class "antsImage" or an image matrix
#' @param mask input mask, must match matrix
#' @param rdf residual degrees of freedom
#' @param scaleResid logical. if TRUE residuals are scaled
#' @param sample number of images to use for estimating smoothing (default uses all images)
#' @param verbose enables verbose output
#' @return Outputs the estimated FWHM and RPV image
#' @details
#' The partial derivatives of an image in x, y, and z directions are used to
#' create a covariance matrix which in turn is used to calculate the
#' full-widths at half maxima (FWHM). The FWHM is equivalent to the estimated
#' image smoothness.
#'
#' The resels per voxel image (\code{RPVImg}) represents the estimated resel at
#' each individual voxel throughout the search region. This may be used in
#' place of volumetric measurements (or sum voxel measurements) when estimating
#' the p-value of a cluster using \code{rftPval}. The intent behind using the
#' RPV image to estimate cluster level statistics is to offset the natural
#' probability of obtaining significant clusters solely by chance in very
#' smooth regions at low thresholds.
#'
#' With fewer images than dimensions (e.g. a single 2D or 3D
#' image), the local gradient covariance at each voxel is rank-deficient, so
#' the resels per voxel are estimated from the gradient covariance pooled
#' over the mask: the FWHM is a global estimate and the RPV image is
#' constant over the mask. With \code{scaleResid = TRUE} (the default) a
#' single image is first standardized within the mask, since smoothness is
#' defined for a unit-variance field.
#'
#' It is possible to use a single statistical field image to estimate the FWHM.
#' However, it's recommended that FWHM estimates are obtained from the scaled
#' residuals of statistical models (Stefan J.K et al., 1999). Therefore, this
#' function is optimized to estimate the pooled smoothness of the residual
#' images from a fitted model. By default residuals are scaled
#' (\code{scaleResid = TRUE}).
#'
#' A scaling factor is used to correct for differences when using the
#' \code{sample} option. Scaling isn't effective when the number of images is
#' very low and typically results in an overestimation of the the FWHM. If only
#' one image or numeric vector is entered then the scaling factor is not used.
#' If a numeric vector is entered the \code{imageMake} function is used to
#' prepare it for smoothness estimation (see Worsley et al., 1999).
#'
#' Any NA values in \code{object} will be set to zero.
#' @references
#' Hayasaka (2004) Nonstationary cluster-size inference with random field and permutation methods.
#'
#' Worsley K.J. (1992) A Three-Dimensional Statistical Analysis for CBF Activation Studies in Human Brain.
#'
#' Worsley K.J. (1996) A Unified Statistical Approach for Determining Significant Signals in Images of Cerebral Activation.
#'
#' Worsley K.J. (1999) Detecting Changes in Nonisotropic Images
#'
#' Stefan J.K. (1999) Robust Smoothness Estimation in Statistical Parametric Maps Using Standardized Residual from the General Linear Model
#' @author Zachary P. Christensen
#' @seealso resels
#' @examples
#' # estimate individual image
#' mnit1 <- antsImageRead(getANTsRData("r16"))
#' mask <- getMask(mnit1)
#' fwhm1 <- estSmooth(mnit1, mask)
#'
#' @export estSmooth
estSmooth <- function(x, mask, rdf, scaleResid = TRUE, sample = NULL, verbose = TRUE) {
  if (missing(mask)) {
    stop("Must specify mask.")
  }
  D <- mask@dimension
  if (anyNA(if (is.antsImage(x)) as.array(x) else x)) {
    x[is.na(x)] <- 0
  }
  # create iterators---------------------------------------------------------
  dimx <- 1:dim(mask)[1]
  dimx1 <- 2:(dim(mask)[1] + 1)
  if (D > 1) {
    dimy <- 1:dim(mask)[2]
    dimy1 <- 2:(dim(mask)[2] + 1)
  }
  if (D > 2) {
    dimz <- 1:dim(mask)[3]
    dimz1 <- 2:(dim(mask)[3] + 1)
  }

  # image matrix or antsImage--------------------------------------------------
  if (inherits(x, "antsImage")) {
    scale <- 1
    n <- 1
    mrss <- 1
  } else if (inherits(x, "matrix")) {
    if (missing(rdf)) {
      rdf <- nrow(x) - 2
    }
    nfull <- nrow(x) # original number of images (rows)
    if (!is.null(sample)) {
      rsamples <- sample(nrow(x), sample)
      x <- x[rsamples, ]
    }
    if (scaleResid == "TRUE") {
      mrss <- sqrt(colSums(x^2) / rdf)
    } else {
      mrss <- 1
    }
    n <- nrow(x) # number of images in sample (rows)
    scale <- (nfull / (rdf)) * (1 / n)
  }
  # set up for loop------------------------------------------------------------
  if (D == 1) {
    d1 <- m1 <- matrix(0, dim(mask)[1] + 1)
    maskar <- as.numeric(mask)
    m1[dimx1] <- maskar
    m3 <- ((m1[dimx1] * m1[dimx]))
    Vxx <- matrix(0, dim(mask)[1])
  } else if (D == 2) {
    d1 <- m1 <- matrix(0, dim(mask)[1] + 1, dim(mask)[2] + 1)
    maskar <- as.matrix(mask)
    m1[dimx1, dimy1] <- maskar
    m3 <- ((m1[dimx1, dimy1] * m1[dimx, dimy1])) *
      ((m1[dimx1, dimy1] * m1[dimx1, dimy]))
    Vxx <- Vyy <- Vxy <- matrix(0, dim(mask)[1], dim(mask)[2])
  } else if (D == 3) {
    d1 <- m1 <- array(0, dim = dim(mask) + 1)
    maskar <- as.array(mask)
    m1[dimx1, dimy1, dimz1] <- maskar
    m3 <- ((m1[dimx1, dimy1, dimz1] * m1[dimx, dimy1, dimz1])) *
      ((m1[dimx1, dimy1, dimz1] * m1[dimx1, dimy, dimz1])) *
      ((m1[dimx1, dimy1, dimz1] * m1[dimx1, dimy1, dimz])) # mask to eliminate all cortical voxels
    Vxx <- Vyy <- Vzz <- Vxy <- Vxz <- Vyz <- array(0, dim = dim(mask))
  }
  # partial derivatives of each image------------------------------------------
  if (verbose) {
    progress <- txtProgressBar(min = 0, max = n, style = 3)
  }
  # work on plain arrays: range indexing of antsImage objects is not reliable
  if (inherits(x, "antsImage")) {
    xar <- as.array(x)
    if (isTRUE(as.logical(scaleResid))) {
      # smoothness is defined for a unit-variance field: standardize the
      # image within the mask (otherwise the FWHM scales with intensity)
      inm <- as.array(mask) > 0
      s <- sd(xar[inm])
      if (is.finite(s) && s > 0) {
        xar <- (xar - mean(xar[inm])) / s
      }
    }
  }
  for (i in 1:n) {
    if (inherits(x, "matrix")) {
      xar <- as.array(makeImage(mask, x[i, ] / mrss))
    }
    if (D == 1) {
      d1[dimx1] <- xar[dimx]
    } else if (D == 2) {
      d1[dimx1, dimy1] <- xar[dimx, dimy]
    } else if (D == 3) {
      d1[dimx1, dimy1, dimz1] <- xar[dimx, dimy, dimz]
    }
    if (D == 1) {
      dx <- (d1[dimx1] - d1[dimx]) * m3
    } else if (D == 2) {
      dx <- (d1[dimx1, dimy1] - d1[dimx, dimy1]) * m3
      dy <- (d1[dimx1, dimy1] - d1[dimx1, dimy]) * m3
    } else if (D == 3) {
      dx <- (d1[dimx1, dimy1, dimz1] - d1[dimx, dimy1, dimz1]) * m3
      dy <- (d1[dimx1, dimy1, dimz1] - d1[dimx1, dimy, dimz1]) * m3
      dz <- (d1[dimx1, dimy1, dimz1] - d1[dimx1, dimy1, dimz]) * m3
    }

    Vxx <- Vxx + (dx * dx)
    if (D > 1) {
      Vyy <- Vyy + (dy * dy)
      Vxy <- Vxy + (dx * dy)
    }
    if (D > 2) {
      Vzz <- Vzz + (dz * dz)
      Vxz <- Vxz + (dx * dz)
      Vyz <- Vyz + (dy * dz)
    }

    if (verbose) {
      setTxtProgressBar(progress, i)
    }
  }
  if (verbose) {
    close(progress)
  }
  # scale variances/covariances------------------------------------------------
  Vxx <- Vxx * scale
  if (D > 1) {
    Vyy <- Vyy * scale
    Vxy <- Vxy * scale
  }
  if (D > 2) {
    Vzz <- Vzz * scale
    Vxz <- Vxz * scale
    Vyz <- Vyz * scale
  }
  if (D == 1) {
    xyz <- Vxx * m3
  } else if (D == 2) {
    xyz <- cbind(matrix(Vxx * m3, ncol = 1), matrix(Vyy * m3, ncol = 1))
    # determinant of the 2x2 gradient covariance matrix, as in the 3D case
    rpv <- (Vxx * Vyy) - (Vxy * Vxy)
  } else if (D == 3) {
    xyz <- cbind(Vxx * m3, Vyy * m3, Vzz * m3)
    rpv <- (Vxx * Vyy * Vzz) +
      (Vxy * Vyz * Vxz * 2) -
      (Vyz * Vyz * Vxx) -
      (Vxy * Vxy * Vzz) -
      (Vxz * Vxz * Vyy)
  }
  if (D > 1 && n < D) {
    # with fewer images than dimensions each voxel's gradient covariance has
    # rank n < D, so its determinant is 0 (an all-zero RPV image and an
    # infinite FWHM). Pool the covariance over the mask instead: a global
    # estimate, so the RPV image is that constant over the mask.
    pooled <- function(V) sum(V * m3) / sum(m3)
    if (D == 2) {
      rpvg <- pooled(Vxx) * pooled(Vyy) - pooled(Vxy)^2
    } else {
      rpvg <- pooled(Vxx) * pooled(Vyy) * pooled(Vzz) +
        2 * pooled(Vxy) * pooled(Vyz) * pooled(Vxz) -
        pooled(Vyz)^2 * pooled(Vxx) -
        pooled(Vxy)^2 * pooled(Vzz) -
        pooled(Vxz)^2 * pooled(Vyy)
    }
    rpv <- rpvg * m3
  }
  # make RPV Image-------------------------------------------------------------
  rpv[rpv < 0] <- 0
  rpv <- sqrt(rpv / (4 * log(2))^D)
  # on the mask's grid (origin, spacing and direction), as a floating-point
  # image whatever the mask's pixel type, so it lines up with images on it
  RPVImg <- as.antsImage(rpv * maskar,
    pixeltype = "float", spacing = antsGetSpacing(mask),
    origin = antsGetOrigin(mask), direction = antsGetDirection(mask)
  )
  # estimate fwhm--------------------------------------------------------------
  xyz <- sqrt((xyz) / (4 * log(2)))
  nvox <- sum(m3)
  rpv <- sum(rpv) / nvox
  xyz <- colSums(xyz) / nvox
  resels <- rpv^(1 / D) * (xyz / prod(xyz)^(1 / D))
  fwhm <- 1 / resels
  list(fwhm = fwhm, RPVImg = RPVImg)
}
