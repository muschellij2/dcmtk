#' @title DICOM to PDF
#' @description Wrapper of \code{dcm2pdf} from DCMTK
#'
#' @param file DICOM file name
#' @param opts options to pass to \code{dcm2pdf}
#' @param outfile output PDF filename
#' @param ... additional arguments passed to \code{\link{dcmtk_cmd}},
#' such as \code{verbose = FALSE}
#'
#' @template requires
#' @templateVar cmd dcm2pdf
#' @return Character vector of output filename
#' @export
dcm2pdf = function(
  file,
  opts = "",
  outfile = NULL,
  ...
) {

  if (is.null(outfile)) {
    outfile = tempfile(fileext = ".pdf")
  }
  run_converter("dcm2pdf", file = file, opts = opts, outfile = outfile, ...)
  # earlier versions returned outfile without path expansion
  return(outfile)
}
