#' Create a patched package that replaces a broken release with an older one
#'
#' @param pkg (character string) Name of a CRAN package.
#'
#' @param new (character string) The version to be replaced, e.g. a release
#' that fails to install.
#'
#' @param old (character string) The version whose source code to use instead.
#'
#' @param path (character string) Path to the package being checked.
#'
#' @return
#' (invisibly) The pathname of the patched package tarball.
#'
#' @details
#' The source code of version `old` is downloaded from CRAN, its version is
#' set to `{new}-0-0-{old}`, and it is added to the local package repository
#' `revdep/lib_patched/`, which [run()] uses.
#'
#' @examples
#' \dontrun{
#' ## textshaping 1.1.0 fails to install, but 1.0.5 works
#' revdep_patch("textshaping", new = "1.1.0", old = "1.0.5")
#' }
#'
#' @importFrom tools write_PACKAGES
#' @importFrom utils download.file tar untar
#' @export
revdep_patch <- function(pkg, new, old, path = ".") {
  stopifnot(is.character(pkg), length(pkg) == 1L, !is.na(pkg), nzchar(pkg))
  stopifnot(is.character(new), length(new) == 1L, !is.na(new))
  stopifnot(is.character(old), length(old) == 1L, !is.na(old))
  stopifnot(is.character(path), length(path) == 1L, utils::file_test("-d", path))
  ## Assert valid version strings
  void <- package_version(c(new, old))
  version <- sprintf("%s-0-0-%s", new, old)

  repos <- getOption("repos")["CRAN"]
  if (is.na(repos) || repos == "@CRAN@") repos <- "https://cloud.r-project.org"

  contrib <- file.path(path, "revdep", "lib_patched", "src", "contrib")
  dir.create(contrib, recursive = TRUE, showWarnings = FALSE)
  contrib <- normalizePath(contrib, mustWork = TRUE)

  workdir <- tempfile(pattern = "revdep_patch-")
  dir.create(workdir)
  on.exit(unlink(workdir, recursive = TRUE))

  ## The current release is in src/contrib/, older ones are in the archive
  filename <- sprintf("%s_%s.tar.gz", pkg, old)
  urls <- file.path(repos, "src", "contrib", c(filename, file.path("Archive", pkg, filename)))
  tarball <- file.path(workdir, filename)
  for (url in urls) {
    ok <- tryCatch({
      download.file(url, destfile = tarball, mode = "wb", quiet = TRUE) == 0L
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (ok) break
  }
  if (!ok) {
    stop(sprintf("Failed to download %s %s from any of: %s", pkg, old, paste(sQuote(urls), collapse = ", ")))
  }

  untar(tarball, exdir = workdir)

  file <- file.path(workdir, pkg, "DESCRIPTION")
  bfr <- readLines(file, warn = FALSE)
  idx <- grep("^Version:", bfr)
  stopifnot(length(idx) == 1L)
  bfr[idx] <- paste("Version:", version)
  writeLines(bfr, con = file, useBytes = TRUE)

  pathname <- file.path(contrib, sprintf("%s_%s.tar.gz", pkg, version))
  owd <- setwd(workdir)
  on.exit(setwd(owd), add = TRUE, after = FALSE)
  tar(pathname, files = pkg, compression = "gzip", tar = "internal")

  write_PACKAGES(contrib, type = "source")

  message(sprintf("Added %s", sQuote(pathname)))
  invisible(pathname)
}
