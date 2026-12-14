#' @title Logical check if a DCMTK function is available
#' @description \code{have_dcmtk_cmd} checks if a DCMTK command can be
#' found (see \code{\link{dcmtk_cmd_path}} for where the package looks).
#' \code{check_dcmtk_cmd} throws an error, with installation instructions,
#' if it cannot.
#' @param cmd DCMTK command name
#' @return \code{have_dcmtk_cmd}: logical \code{TRUE} if command is available.
#' \code{check_dcmtk_cmd}: invisible \code{NULL}, or an error.
#' @seealso \code{\link{have_dcmtk}}, \code{\link{dcmtk_sitrep}},
#' \code{\link{dcmtk_install_instructions}}
#' @export
#' @examples
#' have_dcmtk_cmd("dcmodify")
have_dcmtk_cmd = function(cmd){
  res = dcmtk_cmd_path(cmd)
  ret = res != ""
  return(ret)
}


#' @rdname have_dcmtk_cmd
#' @export
check_dcmtk_cmd = function(cmd){
  ret = have_dcmtk_cmd(cmd)
  run_str = paste0("DCMTK command ", cmd, " not found! ",
                   "If DCMTK not installed system wide, ",
                   "see info https://dicom.offis.de/en/dcmtk/dcmtk-tools/!")
  if (!ret || !file.exists(dcmtk_cmd_path(cmd))) {
    extra = tryCatch(
      dcmtk_install_instructions(quiet = TRUE),
      error = function(e) character(0))
    stop(paste(c(run_str, "", extra), collapse = "\n"))
  }
  return(invisible(NULL))
}
