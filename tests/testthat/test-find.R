context("Finding a system-level DCMTK")

skip_if_no_dcmtk = function() {
  if (!have_dcmtk_cmd("dcmdump")) {
    skip("DCMTK not installed")
  }
}

# a fake executable with a name that is never on the PATH
fake_cmd = "dcmtkfaketool"
make_fake = function(dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f = file.path(dir, fake_cmd)
  writeLines(c("#!/bin/sh", "echo 'fake $dcmtk: fake v3.6.9 2024-12-11 $'"), f)
  Sys.chmod(f, "755")
  normalizePath(f, winslash = "/")
}

with_settings = function(code, option = NULL, env = c(DCMTK_HOME = "", DCMTK_PATH = "")) {
  old_opt = options(dcmtk.path = option)
  old_env = Sys.getenv(names(env), unset = NA)
  do.call(Sys.setenv, as.list(env))
  on.exit({
    options(old_opt)
    for (v in names(old_env)) {
      if (is.na(old_env[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, setNames(list(old_env[[v]]), v))
    }
  })
  force(code)
}

test_that("a missing command gives an empty path and an informative error", {
  with_settings({
    expect_equal(unname(dcmtk_cmd_path(fake_cmd)), "")
    expect_false(have_dcmtk_cmd(fake_cmd))
    # original message is kept, install instructions are appended
    expect_error(check_dcmtk_cmd(fake_cmd), "not found!")
    expect_error(check_dcmtk_cmd(fake_cmd), "brew install dcmtk|apt-get install dcmtk|choco install dcmtk")
  })
})

test_that("options(dcmtk.path) finds <dir>/bin/<cmd> and <dir>/<cmd>", {
  skip_on_os("windows")
  root = tempfile("dcmtk_opt")
  f = make_fake(file.path(root, "bin"))
  with_settings(option = root, {
    expect_equal(normalizePath(dcmtk_cmd_path(fake_cmd)), f)
    expect_equal(dcmtk:::dcmtk_locate(fake_cmd)$source, "option")
  })
  with_settings(option = file.path(root, "bin"), {
    expect_equal(normalizePath(dcmtk_cmd_path(fake_cmd)), f)
  })
})

test_that("DCMTK_HOME / DCMTK_PATH are used, after options(dcmtk.path)", {
  skip_on_os("windows")
  env_root = tempfile("dcmtk_env")
  f_env = make_fake(file.path(env_root, "bin"))
  with_settings(env = c(DCMTK_HOME = env_root, DCMTK_PATH = ""), {
    expect_equal(normalizePath(dcmtk_cmd_path(fake_cmd)), f_env)
    expect_equal(dcmtk:::dcmtk_locate(fake_cmd)$source, "env")
    expect_true(have_dcmtk_cmd(fake_cmd))
    expect_silent(check_dcmtk_cmd(fake_cmd))
  })
  path_dir = tempfile("dcmtk_path")
  f_path = make_fake(path_dir)
  with_settings(env = c(DCMTK_HOME = "", DCMTK_PATH = path_dir), {
    expect_equal(normalizePath(dcmtk_cmd_path(fake_cmd)), f_path)
  })
  opt_root = tempfile("dcmtk_opt2")
  f_opt = make_fake(file.path(opt_root, "bin"))
  with_settings(option = opt_root, env = c(DCMTK_HOME = env_root, DCMTK_PATH = ""), {
    expect_equal(normalizePath(dcmtk_cmd_path(fake_cmd)), f_opt)
  })
})

test_that("standard locations are platform specific", {
  mac = dcmtk:::dcmtk_standard_dirs("darwin")
  expect_true(all(c("/opt/homebrew/bin", "/usr/local/bin", "/opt/local/bin") %in% mac))
  lin = dcmtk:::dcmtk_standard_dirs("linux")
  expect_true("/usr/bin" %in% lin)
  win = dcmtk:::dcmtk_standard_dirs("windows")
  expect_true(any(grepl("chocolatey", win, ignore.case = TRUE)))
})

test_that("install instructions cover each platform", {
  all = dcmtk_install_instructions("all", quiet = TRUE)
  expect_true(any(grepl("brew install dcmtk", all)))
  expect_true(any(grepl("apt-get install dcmtk", all)))
  expect_true(any(grepl("choco install dcmtk", all)))
  expect_true(any(grepl("conda-forge", all)))
  expect_message(dcmtk_install_instructions("linux"), "apt-get")
  expect_false(any(grepl("choco", dcmtk_install_instructions("macos", quiet = TRUE))))
})

test_that("install_dcmtk() no longer downloads and reports availability", {
  expect_message(res <- install_dcmtk(), "no longer downloads")
  expect_identical(res, have_dcmtk())
  expect_message(res2 <- source_install_dcmtk(install_dir = tempdir()))
  expect_identical(res2, have_dcmtk())
})

test_that("sitrep returns a consistent structure", {
  res = dcmtk_sitrep(quiet = TRUE)
  expect_named(res, c("found", "bin_dir", "source", "version",
                      "dictionary", "commands"))
  expect_identical(res$found, have_dcmtk())
  expect_true(is.data.frame(res$commands))
  expect_message(dcmtk_sitrep(), "DCMTK")
})

test_that("quote_if_needed leaves plain paths and globs alone", {
  q = dcmtk:::quote_if_needed
  plain = tempfile(fileext = ".dcm")
  file.create(plain)
  plain = normalizePath(plain, winslash = "/")
  expect_identical(q(plain), plain)
  expect_identical(q("/no/such/dir with space/*.dcm"), "/no/such/dir with space/*.dcm")
  spaced = file.path(tempdir(), "a dir with space")
  dir.create(spaced, showWarnings = FALSE)
  f = file.path(spaced, "x.dcm")
  file.create(f)
  expect_identical(q(f), shQuote(f))
  expect_null(q(NULL))
})

test_that("with DCMTK installed: version, help, sitrep", {
  skip_if_no_dcmtk()
  v = dcmtk_version()
  expect_s3_class(v, "package_version")
  expect_true(v >= "3.5")
  expect_true(nzchar(dcmtk_bin_dir()))
  expect_true(have_dcmtk())
  h = suppressMessages(dcmtk_help("dcmdump"))
  expect_true(any(grepl("dcmdump", h)))
  expect_false(any(grepl("^dcmodify", h)))
  expect_true(dcmtk_sitrep(quiet = TRUE)$found)
})

test_that("with DCMTK installed: dcmdump_full, spaced paths, new wrappers", {
  skip_if_no_dcmtk()
  f = system.file("extdata", "example.dcm", package = "dcmtk")
  full = dcmdump_full(f, verbose = FALSE)
  expect_true(any(grepl("^# dcmdump", full)))

  spaced = file.path(tempdir(), "dir with space")
  dir.create(spaced, showWarnings = FALSE)
  sf = file.path(spaced, "my file.dcm")
  file.copy(f, sf, overwrite = TRUE)
  expect_equal(dcmdump(sf, verbose = FALSE), dcmdump(f, verbose = FALSE))
  # parse_hdr warns on example.dcm in every version; not tested here
  hdr = suppressWarnings(read_dicom_header(sf, verbose = FALSE))
  expect_true(nrow(hdr) > 0)
  expect_equal(dcmodify(sf, frontopts = "--erase-private", verbose = FALSE), 0)

  xml = dcm2xml(f, verbose = FALSE, outfile = file.path(spaced, "out file.xml"))
  expect_true(file.exists(xml))
  expect_silent(dcm2xml(f, verbose = FALSE))

  if (have_dcmtk_cmd("dcm2json")) {
    js = dcm2json(f, verbose = FALSE)
    expect_true(file.exists(js))
    expect_true(any(grepl("\\{", readLines(js, warn = FALSE))))
  }
  if (have_dcmtk_cmd("dcmcjpeg")) {
    cj = dcmcjpeg(f, verbose = FALSE)
    expect_true(file.exists(cj))
    dj = dcmdjpeg(cj, verbose = FALSE)
    expect_true(file.exists(dj))
  }
})
