#' Convert DICOM images to PGM/PPM, PNG, JPEG or BMP using
#' \code{dcmj2pnm} from DCMTK
#'
#' @details DCMTK 3.6.9 deprecates \code{dcmj2pnm} in favor of
#' \code{dcm2img}, which accepts the same options.  If \code{dcmj2pnm}
#' is not installed but \code{dcm2img} is, \code{dcm2img} is used.
#'
#' @template requires
#' @templateVar cmd dcmj2pnm
#' @param file DICOM file name
#' @param outfile output file name passed to \code{\link{dcmtk_cmd}}
#' @param opts opts passed to \code{\link{dcmtk_cmd}}
#' @param ... options passed to \code{\link{dcmtk_cmd}}
#' \code{intern}
#'
#' @return Character vector of information
#' @export
#' @examples
#' if (have_dcmtk_cmd("dcmj2pnm")) {
#'   file = system.file("extdata", "example.dcm", package = "dcmtk")
#'   png_file = dcmj2pnm(file)
#'   print(png_file)
#'   print(file.exists(png_file))
#'   print(normalizePath(png_file))
#'   img = png::readPNG(png_file)
#'   plot(1:2, type='n')
#'   image(img)
#' }
dcmj2pnm = function(file,
                    outfile = tempfile(fileext = ".png"),
                    opts = "--write-png",
                    ...) {

  file = shQuote(normalizePath(file, winslash = "/"))
  outfile = path.expand(outfile)
  names(outfile) = NULL
  cmd = "dcmj2pnm"
  if (!have_dcmtk_cmd(cmd) && have_dcmtk_cmd("dcm2img")) {
    cmd = "dcm2img"
  }
  res = dcmtk_cmd(
    cmd = cmd,
    file = file,
    opts = opts,
    outfile = outfile,
    ...)
  status = attr(res, "status")
  if (!is.null(status)) {
    status = as.numeric(status)
    if (is.na(status) || status > 0) {
      warning(paste0(cmd, " gave back non-zero status"))
    }
  }
  attr(outfile, "input_file") = file
  return(outfile)
}