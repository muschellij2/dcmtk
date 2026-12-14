#' @title DICOM to XML
#' @description Wrapper of \code{dcm2xml} from DCMTK
#'
#' @param file DICOM file name
#' @param opts options to pass to \code{dcm2xml}
#' @param outfile output XML filename
#' @param ... additional arguments passed to \code{\link{dcmtk_cmd}},
#' such as \code{verbose = FALSE}
#'
#' @template requires
#' @templateVar cmd dcm2xml
#' @return Character vector of output filename
#' @export
dcm2xml = function(
  file,
  opts = "",
  outfile = NULL,
  ...
) {

  if (is.null(outfile)) {
    outfile = tempfile(fileext = ".xml")
  }
  run_converter("dcm2xml", file = file, opts = opts, outfile = outfile, ...)
}
