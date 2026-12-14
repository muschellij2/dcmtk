# dcmtk 0.9.0

## Finding DCMTK

* The package uses a system-level DCMTK installation; it does not download
  or build DCMTK.  `dcmtk_cmd_path()` still checks the `PATH`,
  `options(dcmtk.path)`, and the package `bin` folder first, in the same
  order, so any command found before is found at the same path.  When those
  fail it now also checks:
  * the `DCMTK_HOME` and `DCMTK_PATH` environment variables;
  * standard install locations (Homebrew `/opt/homebrew/bin` and
    `/usr/local/bin`, MacPorts, `/usr/bin`, Linuxbrew, `CONDA_PREFIX`,
    Chocolatey, `C:/Program Files/DCMTK*`).  This helps when R is launched
    from a GUI (e.g. RStudio on macOS) that does not inherit the shell `PATH`.
* `options(dcmtk.path)` may now also point at the `bin` folder itself.

## New functions

* `have_dcmtk()`: is DCMTK available?
* `dcmtk_bin_dir()`: the folder holding the DCMTK programs.
* `dcmtk_version()`: the installed DCMTK version.
* `dcmtk_sitrep()`: reports what was found, where, how, the version,
  dictionary, and which wrapped programs are available.
* `dcmtk_install_instructions()`: platform-specific install commands.
* `dcm2json()`: wrapper of `dcm2json` (DICOM JSON Model).
* `dcmcjpeg()`: wrapper of `dcmcjpeg` (JPEG compression).
* `install_dcmtk()` and `source_install_dcmtk()` are back as deprecated
  stand-ins so old scripts run.  They no longer download anything.  They
  return `TRUE` if DCMTK is found, otherwise `FALSE` with install
  instructions.

## Enhancements (existing behavior unchanged)

* `check_dcmtk_cmd()` errors now include install instructions after the
  original message.
* `dcm2xml()`, `dcm2pdf()`, `dcmcrle()`, and `dcmdrle()` gain `...`, passed
  to `dcmtk_cmd()` (e.g. `verbose = FALSE`).  Positional arguments are
  unchanged.
* `dcmj2pnm()` falls back to `dcm2img` when `dcmj2pnm` (deprecated in DCMTK
  3.6.9) is not installed.
* Paths with spaces now work in `dcmdump()`, `dcmodify()`, and the converter
  outputs.  Paths without special characters, and glob patterns, are passed
  exactly as before.
* All wrappers document the DCMTK program they need, in a common
  "DCMTK requirement" section.

## Bug fixes

* `dcmtk_help(cmd)` showed the help for `dcmodify` whatever `cmd` was.  It now
  shows the help for `cmd`.
* `dcmdump_full()` always failed with "argument "file" is missing".  It now
  works.

# dcmtk 0.6.8

* More robust checking for system `dcmtk`.

# dcmtk 0.6.7

* Added a `NEWS.md` file to track changes to the package.
* Removed non-ASCII data from `dicom_tags`.