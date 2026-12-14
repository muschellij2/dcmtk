#' @title Encode DICOM with JPEG
#' @description Wrapper of \code{dcmcjpeg} from DCMTK to
#' compress DICOM pixel data with JPEG (lossy baseline by default; pass
#' e.g. \code{opts = "+e1"} or \code{opts = "--encode-lossless"} for
#' lossless).
#'
#' @param file DICOM file name
#' @param opts options to pass to \code{dcmcjpeg}
#' @param outfile output DICOM filename
#' @param ... additional arguments passed to \code{\link{dcmtk_cmd}},
#' such as \code{verbose = FALSE}
#'
#' @template requires
#' @templateVar cmd dcmcjpeg
#' @return Character vector of output filename
#' @export
dcmcjpeg = function(
  file,
  opts = "",
  outfile = NULL,
  ...
) {

  if (is.null(outfile)) {
    outfile = tempfile(fileext = ".dcm")
  }
  run_converter("dcmcjpeg", file = file, opts = opts, outfile = outfile, ...)
}
