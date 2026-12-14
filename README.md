
<!-- README.md is generated from README.Rmd. Please edit that file -->

# dcmtk

<!-- badges: start -->

[![Coverage
Status](https://img.shields.io/coveralls/muschellij2/dcmtk.svg)](https://coveralls.io/r/muschellij2/dcmtk?branch=master)
[![R-CMD-check](https://github.com/muschellij2/dcmtk/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/muschellij2/dcmtk/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

`dcmtk` wraps the command-line programs of the ‘DICOM’ Toolkit
([DCMTK](https://dicom.offis.de/dcmtk)) from OFFIS, for working with
Digital Imaging and Communications in Medicine (‘DICOM’) files from R:
reading headers into a `data.frame`, anonymizing, modifying tags,
decompressing (JPEG, RLE), and converting to XML, JSON, PDF and PNG.

`dcmtk` does **not** bundle, download or compile DCMTK. It uses a
**system-level DCMTK installation**, which it finds for you.

## Installation

### 1. Install DCMTK (once per machine)

| Platform | Command |
|----|----|
| macOS | `brew install dcmtk` (or `sudo port install dcmtk`) |
| Debian / Ubuntu | `sudo apt-get install dcmtk` |
| Fedora / RHEL | `sudo dnf install dcmtk` (RHEL needs EPEL) |
| Arch | `sudo pacman -S dcmtk` |
| Windows | `choco install dcmtk`, or a [binary from OFFIS](https://dicom.offis.de/en/dcmtk/dcmtk-tools/) with its `bin` folder on the `PATH` |
| Any (conda) | `conda install -c conda-forge dcmtk` |

`dcmtk_install_instructions()` prints the instructions for your
platform.

### 2. Install the R package

``` r
# install.packages("remotes")
remotes::install_github("muschellij2/dcmtk")
```

### 3. Check what was found

``` r
library(dcmtk)
dcmtk_sitrep()
#> DCMTK: found
#>   Location:   /opt/homebrew/bin
#>   Found via:  the PATH
#>   Version:    3.6.9
#>   Dictionary: default for this DCMTK build (usually built-in)
#>   Commands:
#>     [x] dcmdump   dcmdump(), read_dicom_header()
#>     [x] dcmodify  dcmodify(), dcm_anon(), dcm_subtract_date()
#>     ...
```

## How DCMTK is found

`dcmtk_cmd_path()` searches these locations in order; the first match
wins:

1.  the `PATH` (`Sys.which()`);
2.  `options(dcmtk.path = "/path/to/dcmtk")`: a folder holding `bin/`,
    or the `bin` folder itself;
3.  a `bin` folder inside the installed package (left by
    `install_dcmtk()` in versions before 0.8.0);
4.  the `DCMTK_HOME` or `DCMTK_PATH` environment variables;
5.  standard install locations: Homebrew (`/opt/homebrew/bin`,
    `/usr/local/bin`), MacPorts (`/opt/local/bin`), `/usr/bin`,
    Linuxbrew, `$CONDA_PREFIX`, Chocolatey, and
    `C:/Program Files/DCMTK*`.

Steps 1–3 are unchanged from earlier versions, so code that worked
before finds the same programs. Step 5 matters most on macOS, where
RStudio started from the Dock does not see the Homebrew `PATH`.

To pin a particular installation for every session, add a line to
`~/.Renviron`:

    DCMTK_HOME=/opt/dcmtk-3.6.9

or to `~/.Rprofile`: `options(dcmtk.path = "/opt/dcmtk-3.6.9")`.

Helpers: `have_dcmtk()`, `have_dcmtk_cmd()`, `check_dcmtk_cmd()`,
`dcmtk_bin_dir()`, `dcmtk_version()`, `dcmtk_sitrep()`,
`dcmtk_install_instructions()`. `install_dcmtk()` no longer downloads
anything; it is kept so old scripts run, and returns whether DCMTK was
found.

## Example

``` r
library(dcmtk)
file = system.file("extdata", "example.dcm", package = "dcmtk")
if (have_dcmtk()) {
  hdr = read_dicom_header(file)               # one row per tag
  wide = wide_hdr(hdr)                        # one row per file
  f = tempfile(fileext = ".dcm"); file.copy(file, f)
  anon = dcm_anon(f, new_date = "20000101")   # anonymizes f in place
  png  = dcmj2pnm(file)                       # render to PNG
  json = dcm2json(file)                       # DICOM JSON Model
  raw  = dcmdjpeg(file)                       # decompress JPEG
  dcmtk_help("dcmdump")                       # DCMTK's own --help
}
```

Any DCMTK program can be run with `dcmtk_cmd()`, for example
`dcmtk_cmd("dcmconv", file = file, frontopts = "+te", outfile = "out.dcm")`.

## `dcmtk` and `dicomtk`

[`dicomtk`](https://github.com/lauyeehow1986-hub/dicomtk) is a separate
package that grew from this one. It takes a different approach: it
compiles its own C++17 DICOM engine (plus the DCMTK data dictionary)
through Rcpp, and adds a large set of higher-level features. Both
packages are useful; they suit different jobs.

|  | `dcmtk` (this package) | `dicomtk` |
|----|----|----|
| Engine | The real OFFIS DCMTK programs, as installed | A new C++17 parser; DCMTK is linked only if built with `DICOMTK_BUILD_DCMTK` / `DICOMTK_USE_SYSTEM_DCMTK` |
| Install | Pure R, no compiler; DCMTK from your package manager | Needs a C++17 toolchain (or an R-universe binary) |
| R dependencies | 4 non-base (`dplyr`, `tidyr`, `stringr`, `lubridate`) | 11 non-base (`Rcpp`, `ggplot2`, `httr2`, `cli`, `rlang`, `tibble`, …) |
| Compressed pixel data | Everything your DCMTK supports: JPEG baseline/lossless (`dcmdjpeg`, `dcmcjpeg`), RLE, JPEG-LS and more via `dcmtk_cmd()` | RLE only in the default build (`dcmdjpeg()` uses the RLE transcoder) |
| Header output | Byte-for-byte `dcmdump` output, parsed by `parse_hdr()` | Re-formatted output from its own parser |
| Any DCMTK tool | Yes: `dcmtk_cmd()` runs any program with any flags | Only the functions it implements |
| DCMTK version / bug fixes | Follows your system DCMTK (security updates from your OS) | Fixed at the version compiled in |
| Old `dcmtk` code | Runs unchanged; old outputs are reproduced exactly | `dcmodify()`, `dcm_anon()`, `dcm_subtract_date()`, `dcm2xml()` take different arguments; `dcmtk_cmd()`, `dcmtk_help()`, `parse_hdr()`, `have_dcmtk_cmd()`, `read_single_dicom_header()` are not exported |
| Volumes, plotting, Shiny viewer | No | Yes |
| PACS / DICOMweb / FHIR / OMOP | No (use `dcmtk_cmd()` with `echoscu`, `findscu`, `storescu`, …) | Yes |
| Profile-based de-identification, SEG/RTSTRUCT, ML export | Basic (`dcm_anon()`, `dcm_subtract_date()`) | Yes |

**Use `dcmtk` when** you want exactly what DCMTK does (for example to
match a pipeline that already uses `dcmdump`/`dcmodify` in the shell),
you have JPEG-compressed images, you need a DCMTK flag no R function
exposes, you are on a locked-down machine without compilers but DCMTK
comes from IT or the OS, you want few dependencies, or you have existing
`dcmtk` code.

**Use `dicomtk` when** you need 3D volumes, visualization, networking,
DICOM-SEG/RT objects, or standards-profile de-identification in R, and
RLE or uncompressed data are enough.

Note: if both packages are attached, the one attached last masks the
shared names (`dcmdump()`, `dcm_anon()`, `read_dicom_header()`,
`have_dcmtk()`, …). Their arguments differ, so call them as
`dcmtk::dcm_anon()` or `dicomtk::dcm_anon()`.
