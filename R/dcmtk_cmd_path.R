#' @title Get path for DCMTK command
#' @description Locates a DCMTK command-line program.  The package does not
#' install DCMTK itself; it finds a system-level installation.
#'
#' @details Locations are searched in this order, and the first match wins:
#' \enumerate{
#' \item the \code{PATH}, via \code{\link{Sys.which}};
#' \item \code{getOption("dcmtk.path")}, as \code{<dcmtk.path>/bin/<cmd>}
#' (or, if that does not exist, \code{<dcmtk.path>/<cmd>});
#' \item a \code{bin} folder inside the installed \pkg{dcmtk} package
#' (left by \code{install_dcmtk()} in versions before 0.8.0);
#' \item the \code{DCMTK_HOME} and \code{DCMTK_PATH} environment variables
#' (as \code{<dir>/bin/<cmd>} or \code{<dir>/<cmd>});
#' \item standard install locations for the platform, such as Homebrew
#' (\file{/opt/homebrew/bin}, \file{/usr/local/bin}), MacPorts
#' (\file{/opt/local/bin}), Linux packages (\file{/usr/bin}), Linuxbrew,
#' an active conda environment (\code{CONDA_PREFIX}), Chocolatey,
#' and \file{C:/Program Files/DCMTK*} on Windows.
#' }
#' Steps 1--3 are exactly the lookups used by earlier versions of the package,
#' so any command found before is found at the same path.  Steps 4 and 5 only
#' run when the earlier steps fail.  They help most when R is launched
#' from a GUI such as RStudio on macOS, which often does not inherit the shell
#' \code{PATH}.
#'
#' @param cmd DCMTK command name
#' @return Character path to the command, or \code{""} if it is not found.
#' @seealso \code{\link{dcmtk_sitrep}} for a summary of the DCMTK installation
#' that was found, and \code{\link{dcmtk_install_instructions}} for how to
#' install DCMTK.
#' @export
#' @examples
#' dcmtk_cmd_path("dcmdump")
#' if (have_dcmtk_cmd("dcmodify")) {
#'    dcmtk_cmd("dcmodify")
#' }
dcmtk_cmd_path = function(cmd){
  dcmtk_locate(cmd)$path
}

# Internal: locate a command and report how it was found.
# Returns list(path = <same value dcmtk_cmd_path always returned>,
#              source = one of "PATH", "option", "package", "env",
#                       "standard location", or NA if not found)
dcmtk_locate = function(cmd) {

  # putting in the exe for Windows
  sysname = dcmtk_sysname()
  if (sysname %in% "windows") {
    ext = tools::file_ext(cmd)
    if (ext == "") {
      cmd = paste0(cmd, ".exe")
    }
  }

  source = NA_character_
  ##############################################
  # 1-3: the lookups used by earlier versions
  ##############################################
  check_cmd = Sys.which(cmd)
  if (check_cmd != "") {
    source = "PATH"
  }
  if (check_cmd == "") {
    dcmtk_dir = getOption("dcmtk.path")
    if (!is.null(dcmtk_dir)) {
      check_cmd = file.path(dcmtk_dir, "bin", cmd)
      if (!file.exists(check_cmd)) {
        check_cmd = ""
        # new: allow dcmtk.path to point at the bin folder itself
        alt = file.path(dcmtk_dir, cmd)
        if (length(alt) == 1 && file.exists(alt) && !dir.exists(alt)) {
          check_cmd = alt
        }
      }
      if (check_cmd != "") {
        source = "option"
      }
    }
    if (check_cmd == "") {
      check_cmd = system.file("bin", cmd, package = "dcmtk")
      if (check_cmd != "") {
        source = "package"
      }
    }
  }

  ##############################################
  # 4: environment variables (new)
  ##############################################
  if (check_cmd == "") {
    found = dcmtk_first_existing(dcmtk_env_dirs(), cmd)
    if (found != "") {
      check_cmd = found
      source = "env"
    }
  }

  ##############################################
  # 5: standard install locations (new)
  ##############################################
  if (check_cmd == "") {
    found = dcmtk_first_existing(dcmtk_standard_dirs(sysname), cmd)
    if (found != "") {
      check_cmd = found
      source = "standard location"
    }
  }

  if (sysname %in% "windows") {
    check_cmd = gsub("\\\\", "/", check_cmd)
    check_cmd = gsub("\\\\", "/", check_cmd)
  }
  if (is.null(check_cmd)) {
    check_cmd = ""
  }
  list(path = check_cmd, source = source)
}

dcmtk_sysname = function() {
  tolower(Sys.info()[["sysname"]])
}

# Return the first <dir>/<cmd> that exists and is a file, else ""
dcmtk_first_existing = function(dirs, cmd) {
  dirs = unique(dirs[!is.na(dirs) & nzchar(dirs)])
  for (d in dirs) {
    f = file.path(d, cmd)
    if (file.exists(f) && !dir.exists(f)) {
      return(f)
    }
  }
  return("")
}

# Directories implied by environment variables
dcmtk_env_dirs = function() {
  out = character(0)
  for (v in c("DCMTK_HOME", "DCMTK_PATH")) {
    d = Sys.getenv(v, unset = "")
    if (nzchar(d)) {
      d = path.expand(d)
      out = c(out, file.path(d, "bin"), d)
    }
  }
  out
}

# Standard install locations by platform
dcmtk_standard_dirs = function(sysname = dcmtk_sysname()) {
  conda = Sys.getenv("CONDA_PREFIX", unset = "")
  home = path.expand("~")
  if (sysname %in% "windows") {
    pf = c(Sys.getenv("ProgramFiles", unset = "C:/Program Files"),
           Sys.getenv("ProgramFiles(x86)", unset = "C:/Program Files (x86)"),
           Sys.getenv("ProgramW6432", unset = ""))
    pf = unique(pf[nzchar(pf)])
    choco = Sys.getenv("ChocolateyInstall", unset = "C:/ProgramData/chocolatey")
    globbed = unlist(lapply(c(pf, "C:"), function(p) {
      Sys.glob(file.path(p, "dcmtk*", "bin"))
    }))
    globbed = c(globbed, unlist(lapply(pf, function(p) {
      Sys.glob(file.path(p, "DCMTK*", "bin"))
    })))
    dirs = c(
      file.path(choco, "bin"),
      file.path(pf, "DCMTK", "bin"),
      globbed,
      if (nzchar(conda)) file.path(conda, "Library", "bin"),
      if (nzchar(conda)) file.path(conda, "bin")
    )
  } else {
    dirs = c(
      if (nzchar(conda)) file.path(conda, "bin"),
      if (sysname %in% "darwin") c("/opt/homebrew/bin", "/usr/local/bin",
                                   "/opt/local/bin"),
      if (!sysname %in% "darwin") c("/usr/bin", "/usr/local/bin",
                                    "/home/linuxbrew/.linuxbrew/bin",
                                    file.path(home, ".linuxbrew", "bin")),
      "/opt/dcmtk/bin",
      Sys.glob("/opt/dcmtk*/bin"),
      file.path(home, ".local", "bin")
    )
  }
  dirs = unique(dirs[!is.na(dirs) & nzchar(dirs)])
  # only Windows paths need normalizing (backslashes); normalizing POSIX
  # paths on Windows would prepend a drive letter
  if (sysname %in% "windows") {
    dirs = unique(normalizePath(dirs, winslash = "/", mustWork = FALSE))
  }
  dirs
}
