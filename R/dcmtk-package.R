#' @keywords internal
#' @section Finding DCMTK:
#' \pkg{dcmtk} wraps the DCMTK command-line programs (\code{dcmdump},
#' \code{dcmodify}, \code{dcmdjpeg}, ...).  It does not bundle, download or
#' compile DCMTK; it uses a system-level installation, located in this order:
#' \enumerate{
#' \item the \code{PATH};
#' \item \code{options(dcmtk.path = "/path/to/dcmtk")} (a folder holding
#' \file{bin/}, or the \file{bin} folder itself);
#' \item a \file{bin} folder inside the installed package (from the old
#' \code{install_dcmtk()});
#' \item the \code{DCMTK_HOME} or \code{DCMTK_PATH} environment variables;
#' \item standard locations (Homebrew, MacPorts, \file{/usr/bin}, Linuxbrew,
#' conda, Chocolatey, \file{C:/Program Files/DCMTK*}).
#' }
#' Run \code{\link{dcmtk_sitrep}()} to see what was found and
#' \code{\link{dcmtk_install_instructions}()} for how to install DCMTK.
#' @seealso \code{\link{dcmtk_cmd_path}}, \code{\link{have_dcmtk}}
"_PACKAGE"
