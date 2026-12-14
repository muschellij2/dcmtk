#' @title DICOM to JSON
#' @description Wrapper of \code{dcm2json} from DCMTK (version 3.6.1 or later),
#' which writes the DICOM JSON Model (PS3.18 Annex F).
#'
#' @param file DICOM file name
#' @param opts options to pass to \code{dcm2json}
#' @param outfile output JSON filename
#' @param ... additional arguments passed to \code{\link{dcmtk_cmd}},
#' such as \code{verbose = FALSE}
#'
#' @template requires
#' @templateVar cmd dcm2json
#' @return Character vector of output filename
#' @export
dcm2json = function(
  file,
  opts = "",
  outfile = NULL,
  ...
) {

  if (is.null(outfile)) {
    outfile = tempfile(fileext = ".json")
  }
  run_converter("dcm2json", file = file, opts = opts, outfile = outfile, ...)
}
