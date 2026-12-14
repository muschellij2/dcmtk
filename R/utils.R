# Quote existing file paths only when they contain characters the shell
# would mangle (e.g., spaces).  Plain paths and glob patterns (which do not
# exist as files) are returned unchanged, so commands that worked before
# are built exactly as before.
quote_if_needed = function(x) {
  if (is.null(x)) {
    return(x)
  }
  needs = file.exists(x) &
    grepl("[^A-Za-z0-9_./:+=,@%~-]", x) &
    !grepl("^['\"]", x)
  x[needs] = shQuote(x[needs])
  x
}

# Quote output paths (which may not exist yet) only if they contain
# characters the shell would mangle.
quote_out_if_needed = function(x) {
  needs = grepl("[^A-Za-z0-9_./:+=,@%~-]", x) & !grepl("^['\"]", x)
  x[needs] = shQuote(x[needs])
  x
}

# Shared body of the "one DICOM in, one file out" converters.
# Builds:  <cmd> <opts> <file> <outfile>
run_converter = function(cmd, file, opts, outfile, ...) {
  outfile = path.expand(outfile)
  file = shQuote(normalizePath(file, winslash = "/"))
  dcmtk_cmd(
    cmd = cmd,
    frontopts = opts,
    opts = quote_out_if_needed(outfile),
    file = file,
    ...)
  return(outfile)
}
