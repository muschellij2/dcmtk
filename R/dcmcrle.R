#' @title Encode DICOM with RLE
#' @description Wrapper of \code{dcmcrle} from DCMTK to
#' encode DICOM with run-length encoding
#'
#' @param file DICOM file name
#' @param opts options to pass to \code{dcmcrle}
#' @param outfile output DICOM filename
#' @param ... additional arguments passed to \code{\link{dcmtk_cmd}},
#' such as \code{verbose = FALSE}
#'
#' @template requires
#' @templateVar cmd dcmcrle
#' @return Character vector of output filename
#' @export
dcmcrle = function(
  file,
  opts = "",
  outfile = NULL,
  ...
) {

  if (is.null(outfile)) {
    outfile = tempfile(fileext = ".dcm")
  }
  run_converter("dcmcrle", file = file, opts = opts, outfile = outfile, ...)
}
