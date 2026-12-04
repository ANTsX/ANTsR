#' composeDisplacementFields
#'
#' Compose displacement fields.
#'
#' As in ANTsPy (\code{itk::ComposeDisplacementFieldsImageFilter}), the
#' result is \eqn{u(x) = w(x) + d(x + w(x))}, where \eqn{d} is
#' \code{displacementField} and \eqn{w} is \code{warpingField}: the warping
#' field is applied first.  The result is defined on the grid of
#' \code{displacementField}.
#'
#' @param displacementField displacement field.
#' @param warpingField warping field.
#' @return composite displacement field
#'
#' @author NJ Tustison
#' @examples
#' d <- as.antsImage(array(0.5, c(2, 8, 8)), components = TRUE)
#' w <- as.antsImage(array(1, c(2, 8, 8)), components = TRUE)
#' u <- composeDisplacementFields(d, w)
#'
#' @export composeDisplacementFields
composeDisplacementFields <- function(
    displacementField,
    warpingField
) {
  # As in ANTsPy (itk::ComposeDisplacementFieldsImageFilter) the result is
  # u(x) = w(x) + d(x + w(x)), which the composite transform built by
  # antsApplyTransforms gives for the order (warping, displacement); checked
  # in test-composeDisplacementFields.R.  The fields are passed as objects,
  # so antsApplyTransforms writes (and removes) the temporary files.
  # compute in double when either field is double: antsApplyTransforms
  # takes its precision from the reference image (displacementField) alone
  pixeltype <- if (.int_useDoublePrecision(displacementField, warpingField)) {
    "double"
  } else {
    "float"
  }
  if (pixeltype == "double") {
    displacementField <- antsImageClone(displacementField, "double")
    warpingField <- antsImageClone(warpingField, "double")
  }
  composed <- antsApplyTransforms(
    fixed = displacementField,
    moving = displacementField,
    transformlist = list(warpingField, displacementField),
    whichtoinvert = c(FALSE, FALSE),
    compose = tempfile()
  )
  if (is.na(composed)) {
    stop("Displacement field composition failed.")
  }
  on.exit(unlink(composed), add = TRUE)
  # the composed field is written as NIfTI, which stores the origin, spacing
  # and direction as floats (an origin of 1000.12345 became 1000.1234741,
  # off the grid at spacing 0.01), and antsImageRead() reads it as float
  # (a double displacement of 1 + 2^-35 became 1). The result is on the
  # grid of displacementField, so read it in the precision it was computed
  # in and give it that grid exactly.
  out <- antsImageRead(composed, pixeltype = pixeltype)
  antsSetSpacing(out, antsGetSpacing(displacementField))
  antsSetOrigin(out, antsGetOrigin(displacementField))
  antsSetDirection(out, antsGetDirection(displacementField))
  out
}
