#' @title Is DCMTK available?
#' @description Checks whether a system-level DCMTK installation can be found.
#' This is a shortcut for \code{have_dcmtk_cmd("dcmdump")}.
#' @return Logical scalar.
#' @seealso \code{\link{dcmtk_cmd_path}} for where the package looks, and
#' \code{\link{dcmtk_install_instructions}} for how to install DCMTK.
#' @export
#' @examples
#' have_dcmtk()
have_dcmtk = function() {
  unname(have_dcmtk_cmd("dcmdump"))
}

#' @title DCMTK binary directory
#' @description Returns the directory that holds the DCMTK command-line
#' programs, based on where \code{dcmdump} is found.
#' @param cmd command used to locate the directory.
#' @return Character path, or \code{""} if DCMTK is not found.
#' @export
#' @examples
#' dcmtk_bin_dir()
dcmtk_bin_dir = function(cmd = "dcmdump") {
  path = unname(dcmtk_cmd_path(cmd))
  if (!nzchar(path)) {
    return("")
  }
  dirname(path)
}

#' @title DCMTK version
#' @description Runs \code{<cmd> --version} and parses the DCMTK version.
#' @param cmd DCMTK command to query.
#' @return A \code{\link{package_version}}, or \code{NA} if DCMTK is not
#' found or the version cannot be parsed.  The raw output is kept in the
#' \code{"output"} attribute.
#' @export
#' @examples
#' dcmtk_version()
dcmtk_version = function(cmd = "dcmdump") {
  path = unname(dcmtk_cmd_path(cmd))
  if (!nzchar(path)) {
    return(NA)
  }
  out = suppressWarnings(tryCatch(
    system2(path, "--version", stdout = TRUE, stderr = TRUE),
    error = function(e) character(0)))
  ver = regmatches(out, regexpr("v[0-9]+\\.[0-9]+(\\.[0-9]+)?", out))
  if (length(ver) == 0) {
    return(NA)
  }
  ver = package_version(sub("^v", "", ver[1]))
  attr(ver, "output") = out
  ver
}

# commands wrapped by this package, and the R function that wraps them
dcmtk_wrapped_cmds = function() {
  data.frame(
    cmd = c("dcmdump", "dcmodify", "dcm2xml", "dcm2json", "dcm2pdf",
            "dcmdjpeg", "dcmcjpeg", "dcmdrle", "dcmcrle",
            "dcmj2pnm", "dcm2img"),
    r_function = c("dcmdump(), read_dicom_header()",
                   "dcmodify(), dcm_anon(), dcm_subtract_date()",
                   "dcm2xml()", "dcm2json()", "dcm2pdf()",
                   "dcmdjpeg()", "dcmcjpeg()", "dcmdrle()", "dcmcrle()",
                   "dcmj2pnm()", "dcmj2pnm() (fallback)"),
    stringsAsFactors = FALSE)
}

#' @title DCMTK situation report
#' @description Reports whether DCMTK was found, where, how it was found,
#' its version, the dictionary in use, and which of the programs wrapped by
#' this package are available.
#' @param quiet if \code{TRUE}, do not print the report.
#' @return Invisibly, a list with elements \code{found}, \code{bin_dir},
#' \code{source}, \code{version}, \code{dictionary}, and \code{commands}
#' (a \code{data.frame}).
#' @export
#' @examples
#' dcmtk_sitrep()
dcmtk_sitrep = function(quiet = FALSE) {
  loc = dcmtk_locate("dcmdump")
  path = unname(loc$path)
  found = nzchar(path)
  bin_dir = if (found) dirname(path) else ""
  version = if (found) dcmtk_version() else NA

  dict_env = Sys.getenv("DCMDICTPATH", unset = "")
  dictionary = if (nzchar(dict_env)) {
    paste0(dict_env, " (from DCMDICTPATH)")
  } else if (found) {
    d = file.path(dirname(bin_dir), "share", "dcmtk", "dicom.dic")
    if (file.exists(d) && !dcmtk_sysname() %in% "windows") {
      paste0(d, " (set as DCMDICTPATH when running commands)")
    } else {
      "default for this DCMTK build (usually built-in)"
    }
  } else {
    NA_character_
  }

  cmds = dcmtk_wrapped_cmds()
  cmds$path = vapply(cmds$cmd, function(x) unname(dcmtk_cmd_path(x)),
                     character(1), USE.NAMES = FALSE)
  cmds$available = nzchar(cmds$path)

  res = list(found = found, bin_dir = bin_dir, source = loc$source,
             version = version, dictionary = dictionary, commands = cmds)

  if (!quiet) {
    if (found) {
      src = switch(
        loc$source,
        "PATH" = "the PATH",
        "option" = "options(dcmtk.path)",
        "package" = "a copy inside the dcmtk R package",
        "env" = "DCMTK_HOME / DCMTK_PATH",
        "standard location" = "a standard install location (not on PATH)",
        loc$source)
      lines = c(
        "DCMTK: found",
        paste0("  Location:   ", bin_dir),
        paste0("  Found via:  ", src),
        paste0("  Version:    ",
               if (inherits(version, "package_version")) {
                 as.character(version)
               } else {
                 "unknown"
               }),
        paste0("  Dictionary: ", dictionary),
        "  Commands:")
      w = max(nchar(cmds$cmd))
      lines = c(lines, paste0(
        "    ", ifelse(cmds$available, "[x] ", "[ ] "),
        formatC(cmds$cmd, width = -w), "  ", cmds$r_function))
    } else {
      lines = c("DCMTK: NOT found.",
                "", dcmtk_install_instructions(quiet = TRUE))
    }
    message(paste(lines, collapse = "\n"))
  }
  invisible(res)
}

#' @title How to install DCMTK
#' @description Gives platform-specific instructions for installing the
#' DCMTK command-line tools at the system level.  This package does not
#' download or build DCMTK itself.
#' @param os one of \code{"auto"}, \code{"macos"}, \code{"linux"},
#' \code{"windows"}, or \code{"all"}.  \code{"auto"} uses the current
#' platform.
#' @param quiet if \code{TRUE}, do not print the instructions.
#' @return Invisibly, a character vector of instruction lines.
#' @export
#' @examples
#' dcmtk_install_instructions()
#' dcmtk_install_instructions("all")
dcmtk_install_instructions = function(
    os = c("auto", "macos", "linux", "windows", "all"),
    quiet = FALSE) {
  os = match.arg(os)
  if (os == "auto") {
    os = switch(dcmtk_sysname(),
                darwin = "macos", windows = "windows", linux = "linux",
                "linux")
  }
  blocks = list(
    macos = c(
      "macOS:",
      "  Homebrew:  brew install dcmtk",
      "  MacPorts:  sudo port install dcmtk"),
    linux = c(
      "Linux:",
      "  Debian/Ubuntu:  sudo apt-get install dcmtk",
      "  Fedora/RHEL:    sudo dnf install dcmtk   (RHEL needs EPEL)",
      "  Arch:           sudo pacman -S dcmtk",
      "  openSUSE:       sudo zypper install dcmtk"),
    windows = c(
      "Windows:",
      "  Chocolatey:  choco install dcmtk",
      "  Or download a binary from https://dicom.offis.de/en/dcmtk/dcmtk-tools/",
      "  and add its 'bin' folder to the PATH."),
    any = c(
      "Any platform:",
      "  conda:  conda install -c conda-forge dcmtk",
      "  Source: https://github.com/DCMTK/dcmtk")
  )
  shown = if (os == "all") names(blocks) else c(os, "any")
  lines = c(
    "Install the DCMTK command-line tools with one of:",
    "",
    unlist(lapply(blocks[shown], function(x) c(x, ""))),
    "If DCMTK is installed but not found, point the package at it with",
    "  options(dcmtk.path = \"/path/to/dcmtk\")  # folder holding bin/",
    "or set the DCMTK_HOME environment variable (for example in ~/.Renviron).",
    "Then check with dcmtk_sitrep().")
  if (!quiet) {
    message(paste(lines, collapse = "\n"))
  }
  invisible(lines)
}

#' @title Install DCMTK (deprecated)
#' @description These functions used to download DCMTK binaries into the
#' package library.  They no longer download anything: the package uses a
#' system-level DCMTK installation.  They are kept so that existing code
#' calling them keeps running.  They return \code{TRUE} if DCMTK is found
#' and \code{FALSE} (with installation instructions) otherwise.
#' @param ... ignored; accepted for compatibility with the old arguments
#' (\code{type}, \code{force}, \code{version}, \code{arch},
#' \code{install_dir}).
#' @return Logical: whether DCMTK is available.
#' @seealso \code{\link{dcmtk_install_instructions}},
#' \code{\link{dcmtk_sitrep}}
#' @export
#' @examples
#' install_dcmtk()
install_dcmtk = function(...) {
  message("install_dcmtk() no longer downloads DCMTK; ",
          "the dcmtk package uses a system-level installation.")
  ok = have_dcmtk()
  if (ok) {
    message("DCMTK found at: ", dcmtk_bin_dir())
  } else {
    dcmtk_install_instructions()
  }
  ok
}

#' @rdname install_dcmtk
#' @export
source_install_dcmtk = function(...) {
  install_dcmtk(...)
}
