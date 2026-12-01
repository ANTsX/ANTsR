#' Read file info from image header
#'
#' Read file info from image header
#'
#'
#' @param filename name of image file to scan for info

#' @author Duda JT
#' @examples
#' antsImageHeaderInfo(getANTsRData("r16"))
#'
#' @return outputs a list containing:
#' \describe{
#'   \item{pixelclass: }{Type of pixel (scalar, vector, etc).}
#'   \item{pixeltype: }{Type of pixel values (int, float, etc).}
#'   \item{nDimensions: }{Number of image dimensions.}
#'   \item{nComponents: }{Number of pixel dimensions.}
#'   \item{dimensions: }{Size of image dimensions.}
#'   \item{spacing: }{Pixel resolution.}
#'   \item{origin: }{Spatial origin of image}
#'   \item{pixelclass: }{Spatial directions of image axes.}
#' }
#' @export antsImageHeaderInfo
#' @examples
#' img <- antsImageRead(getANTsRData("r16"))
#' antsImageHeaderInfo(img)
#' antsImageHeaderInfo(getANTsRData("r16"))
#' testthat::expect_error(antsImageHeaderInfo(""))
antsImageHeaderInfo <- function(filename) {
  if (is.antsImage(filename)) {
    tfile <- tempfile(fileext = ".nii.gz")
    antsImageWrite(filename, tfile)
    on.exit(unlink(tfile))
    filename <- tfile
  } else {
    filename <- path.expand(filename)
  }
  if (!file.exists(filename)) {
    stop("File does not exist")
  }

  if (!.antsCoreHeaderInfoIsSafe()) {
    # ANTsRCore < 0.8.6 dereferences a null ImageIO, crashing R, when ITK
    # cannot identify the file's format. Have ITK's reader open the file
    # first (it errors cleanly); a 4D scalar image, as reading into fewer
    # dimensions than the file has can also crash
    img <- try(ANTsRCore::AntsImageRead(filename, "float", 4L, 1L),
      silent = TRUE)
    if (inherits(img, "try-error")) {
      stop("cannot read image header: ITK cannot read ", filename,
        call. = FALSE)
    }
    rm(img)
  }
  ret <- ANTsRCore::AntsImageHeaderInfo(filename)
  return(ret)
}

# TRUE when ANTsRCore's AntsImageHeaderInfo() errors, instead of crashing R,
# on a file whose format ITK cannot identify (fixed in ANTsRCore 0.8.6)
.antsCoreHeaderInfoIsSafe <- function() {
  utils::packageVersion("ANTsRCore") >= "0.8.6"
}
