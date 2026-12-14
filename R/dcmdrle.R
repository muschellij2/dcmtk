#' @title Decode DICOM with RLE
#' @description Wrapper of \code{dcmdrle} from DCMTK to
#' decode DICOM with run-length encoding
#'
#' @param file DICOM file name
#' @param opts options to pass to \code{dcmdrle}
#' @param outfile output DICOM filename
#' @param ... additional arguments passed to \code{\link{dcmtk_cmd}},
#' such as \code{verbose = FALSE}
#'
#' @template requires
#' @templateVar cmd dcmdrle
#' @return Character vector of output filename
#' @export
dcmdrle = function(
  file,
  opts = "",
  outfile = NULL,
  ...
) {

  if (is.null(outfile)) {
    outfile = tempfile(fileext = ".dcm")
  }
  run_converter("dcmdrle", file = file, opts = opts, outfile = outfile, ...)
}
