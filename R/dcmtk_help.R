#' @title Wrapper for getting DCMTK help
#' @description This function takes in the function and returns the
#' help from DCMTK for that function
#' @param cmd DCMTK command
#' @param help.arg Argument to print help, usually "--help"
#' @template requires
#' @templateVar cmd cmd
#' @return Prints help output and returns output as character vector
#' @export
#' @examples
#' if (have_dcmtk_cmd("dcmdump")) {
#'   dcmtk_help("dcmdump")
#' }
dcmtk_help = function(cmd, help.arg = "--help"){
  suppressWarnings({
    res = dcmtk_cmd(cmd = cmd,
              run = TRUE,
              opts = help.arg,
              intern = TRUE)
  })
  message(paste(res, collapse = "\n"))
  return(invisible(res))
}
