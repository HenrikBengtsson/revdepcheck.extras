#' Run reverse-package dependency checks from the command line (CLI)
#'
#' @param pkg Path to package or package name.  Default to the package
#' in the current working directory.
#'
#' @param \dots Not used.
#'
#' @param warn (integer) The warn level of \R option `warn` while running
#' checks.
#'
#' @param args (character string) The command-line arguments.
#'
#' @return
#' Nothing.
#' 
#' @section Usage:
#' ```
#' Rscript -e revdepcheck.extras::run --args <options>
#'
#' --help                Display this help page
#' --version             Display version
#'
#' List packages:
#' --list-children       List reverse package dependencies
#' --list-grandchildren  List second-generation reverse package dependencies
#' --list-todo           List packages "added" that will be checked next run
#'
#' Populate the 'crancache' database with installable package binaries:
#' --preinstall-todo     Pre-install all packages to be checked
#' --preinstall <pkgs>   Pre-install specified packages
#' --preinstall-children Install all reverse dependencies
#' --preinstall-grandchildren
#'                       Install all second-generation reverse dependencies
#' --preinstall-update   Install packages that have been updated since last run
#' --preinstall-error    Install packages that gave an "error" during checks
#' --preinstall-failure  Install packages that failed to be checked
#' --force               Force re-installation of select packages.
#'
#' Add and remove packages to be checked:
#' --reset               Full reset to restart checks from scratch
#' --todo-reset          Empty set of packages to be checked
#' --add <pkgs>          Add one or more packages to be checked
#' --add-broken          Add "broken" packages to be rechecked
#' --add-error           Add "errored" but not "failed" packages to be rechecked
#' --add-failure         Add "failed" but not "errored" packages to be rechecked
#' --add-children        Add first-generation reverse package dependencies
#' --add-grandchildren   Add second-generation reverse package dependencies
#' --add-all             Add first and second-generation dependencies
#' --add-updated         Add packages that have been updated since last run
#' --add-new             Add new packages that did not exist at last run
#' --rm <pkgs>           Remove one or more packages to be checked
#'
#' Miscellanous setup tweaks:
#' --init                Create an empty revdep data base
#' --use-tmpdir          Host revdep/{cache,checks,library} under $TMPDIR
#'
#' Show results:
#' --show-check <pkg>    Display 'old' and 'new' check results during checks
#' --list-error          List all packages that "errored"
#' --list-failure        List all packages that "failed"
#' --list-updated        List packages that have been updated since last run
#' --list-new            List new packages that did not exist at last run
#' ```
#'
#' @section Patched packages:
#' If folder \file{revdep/lib_patched/} exists, it is prepended to \R option
#' `repos` as a local package repository named `lib_patched`.
#' This can be used to install patched versions of hard-to-install packages,
#' or of packages that are broken on the current operating system.
#' The folder should be structured as a CRAN-like source repository, e.g.
#' ```
#' revdep/lib_patched/src/contrib/
#' +-- PACKAGES
#' +-- PACKAGES.gz
#' +-- PACKAGES.rds
#' +-- Rmpi_0.7-4.1.1.tar.gz
#' +-- textshaping_1.1.0-0-0-1.0.5.tar.gz
#' ```
#' The index files are created by calling
#' `tools::write_PACKAGES("revdep/lib_patched/src/contrib", type = "source")`.
#' It is an error if the folder exists but has no package index.
#'
#' A patched package must have a higher version than the one on CRAN or
#' Bioconductor. If the versions are the same, a copy of the latter that is
#' already in the **crancache** cache is installed instead.
#' We recommend the version format `{new}-0-0-{old}`, where `{new}` is the
#' version being replaced and `{old}` is the version that the code is based on.
#' For example, if \pkg{textshaping} 1.1.0 fails to install, but 1.0.5 works,
#' then use the 1.0.5 source code with version `1.1.0-0-0-1.0.5`.
#' This version is higher than 1.1.0, but lower than, say, 1.1.0.1 and 1.1.1,
#' which means that a newer release automatically takes over.
#' Note that reverse dependencies requiring `textshaping (>= 1.1.0)` will
#' accept this patched version, although it has the code of 1.0.5.
#' Use [revdep_patch()] to create such a patched package.
#'
#' @section Examples:
#' Here are some examples how to call this function from the command-line:
#' ```sh
#' Rscript -e revdepcheck.extras::run --args --help
#' Rscript -e revdepcheck.extras::run --args --version
#' Rscript -e revdepcheck.extras::run --args --reset
#' Rscript -e revdepcheck.extras::run --args --add some, pkg, another
#' Rscript -e revdepcheck.extras::run --args --list-todo
#' Rscript -e revdepcheck.extras::run --args --preinstall-children
#' Rscript -e revdepcheck.extras::run --args --preinstall-todo
#'
#' # Preinstall children in 8 concurrent blocks
#' NSLOTS=8 Rscript -e revdepcheck.extras::run --args --preinstall-children
#'
#' R_REVDEPCHECK_NUM_WORKERS=4 R_PARALLELLY_AVAILABLECORES_FALLBACK=2 R_REVDEPCHECK_TIMEOUT=120 Rscript -e revdepcheck.extras::run
#' TAR_SKIP_CLUSTERMQ=true xvfb-run Rscript -e revdepcheck.extras::run
#' ```
#' 
#' @importFrom utils help file_test packageVersion str
#' @importFrom revdepcheck revdep_check
#' @export
run <- function(pkg = ".", ..., warn = 1L, args = base::commandArgs(trailingOnly = TRUE)) {
  ## To please 'R CMD check'
  repo_version <- NULL

  stopifnot(is.character(pkg), length(pkg) == 1L, !is.na(pkg))
  
  stopifnot(length(warn) == 1L, is.numeric(warn), !is.na(warn), warn >= 0L)
  oopts <- options(warn = warn, useFancyQuotes = FALSE)
  on.exit(options(oopts))

  if ("--help" %in% args) {
    print(help("run", package = "revdepcheck.extras", help_type = "text"))
    return(invisible())
  } else if ("--version" %in% args) {
    cat(as.character(packageVersion(.packageName)), "\n", sep = "")
    return(invisible())
  }

  force <- FALSE
  if ("--force" %in% args) {
    force <- TRUE
  }

  ## Use patched package repository in revdep/lib_patched/?
  path <- file.path(pkg, "revdep", "lib_patched")
  if (file_test("-d", path)) {
    path <- normalizePath(path, mustWork = TRUE)
    contrib <- file.path(path, "src", "contrib")
    ## A repository without a package index produces warnings, which
    ## revdepcheck promotes to errors when installing packages
    if (!file_test("-f", file.path(contrib, "PACKAGES"))) {
      stop(sprintf("Folder %s has no package index. To create one, call tools::write_PACKAGES(\"%s\", type = \"source\")", sQuote(path), contrib))
    }
    url <- paste0("file://", path)
    repos <- getOption("repos")
    repos <- repos[!names(repos) %in% "lib_patched"]
    oopts_repos <- options(repos = c(lib_patched = url, repos))
    on.exit(options(oopts_repos), add = TRUE)
    message(sprintf("Using patched package repository: %s", sQuote(url)))
  }

  assert_repos()

  if ("--init" %in% args) {
    revdep_init(pkg)
  } else if ("--use-tmpdir" %in% args) {
    revdep_use_tmpdir(pkg)
  } else if ("--reset" %in% args) {
    revdep_reset(pkg)
  } else if ("--todo-reset" %in% args) {
    revdep_todo_reset(pkg)
    todo(pkg = pkg, print = TRUE)
  } else if ("--list-todo" %in% args) {
    todo(pkg = pkg, print = TRUE)
  } else if ("--add" %in% args) {
    revdep_init(pkg)
    pos <- which("--add" == args)
    if (pos == length(args)) stop("Missing value for option '--add'")
    pkgs <- parse_pkgs(args[seq(from = pos + 1L, to = length(args))])
    revdepcheck::revdep_add(pkg, packages = pkgs)
    todo(pkg = pkg, print = TRUE)
  } else if ("--rm" %in% args) {
    pos <- which("--rm" == args)
    revdep_init(pkg)
    if (pos == length(args)) stop("Missing value for option '--rm'")
    pkgs <- parse_pkgs(args[seq(from = pos + 1L, to = length(args))])
    revdepcheck::revdep_rm(pkg, packages = pkgs)
    todo(pkg = pkg, print = TRUE)
  } else if ("--add-broken" %in% args) {
    revdep_init(pkg)
    revdepcheck::revdep_add_broken(pkg)
    todo(pkg = pkg, print = TRUE)
  } else if ("--add-error" %in% args) {
    revdep_init(pkg)
    pkgs <- revdep_pkgs_with_status(pkg, "error")
    revdepcheck::revdep_add(pkg, packages = pkgs)
    todo(pkg = pkg, print = TRUE)
  } else if ("--add-failure" %in% args) {
    revdep_init(pkg)
    pkgs <- revdep_pkgs_with_status(pkg, "failure")
    revdepcheck::revdep_add(pkg, packages = pkgs)
    todo(pkg = pkg, print = TRUE)
  } else if ("--add-children" %in% args) {
    revdep_init(pkg)
    pkgs <- revdep_children(pkg)
    revdepcheck::revdep_add(pkg, packages = pkgs)
    todo(pkg = pkg, print = TRUE)
  } else if ("--add-grandchildren" %in% args) {
    revdep_init(pkg)
    pkgs <- revdep_grandchildren(pkg)
    revdepcheck::revdep_add(pkg, packages = pkgs)
    todo(pkg = pkg, print = TRUE)
  } else if ("--add-updated" %in% args) {
    revdep_init(pkg)
    pkgs <- revdep_readme_packages(file = file.path(pkg, "revdep", "README.md"))
    pkgs <- subset(pkgs, version < repo_version)$package
    if (length(pkgs) > 0) {
      revdepcheck::revdep_add(pkg, packages = pkgs)
      todo(pkg = pkg, print = TRUE)
    } else {
      cat("No packages have been updated since last run\n")
    }
  } else if ("--add-new" %in% args) {
    revdep_init(pkg)
    pkgs <- revdep_readme_packages(file = file.path(pkg, "revdep", "README.md"))
    children <- revdep_children(pkg)
    pkgs <- setdiff(children, pkgs$package)
    if (length(pkgs) > 0) {
      revdepcheck::revdep_add(pkg, packages = pkgs)
      todo(pkg = pkg, print = TRUE)
    } else {
      cat("No new packages found since last run\n")
    }
  } else if ("--add-all" %in% args) {
    revdep_init(pkg)
    pkgs <- revdep_children(pkg)
    cran_revdeps <- import_from("revdepcheck", "cran_revdeps")
    for (child in pkgs) {
      pkgs <- c(pkgs, cran_revdeps(child))
    }
    pkgs <- unique(pkgs)
    revdepcheck::revdep_add(pkg, packages = pkgs)
    todo(pkg = pkg, print = TRUE)
  } else if ("--show-check" %in% args) {
    pos <- which("--show-check" == args)
    if (pos == length(args)) stop("Missing value for option '--show-check'")
    pkgs <- parse_pkgs(args[seq(from = pos + 1L, to = length(args))])
    for (name in pkgs) {
      for (dir in c("old", "new")) {
        path <- file.path(pkg, "revdep", "checks", name, dir, sprintf("%s.Rcheck", name))
        if (!utils::file_test("-d", path)) next
        pathname <- file.path(path, "00check.log")
        if (!utils::file_test("-f", pathname)) next
        cat("-----------------------------------------------\n")
        cat(sprintf("%s (%s):\n", name, dir))
        cat(sprintf("Pathname: %s\n", pathname))
        cat("-----------------------------------------------\n")
        bfr <- readLines(pathname, warn = FALSE)
        tail <- tail(bfr, n = 50L)
        writeLines(tail)
      }
    }
  } else if ("--list-children" %in% args) {
    if (identical(pkg, ".")) pkg <- revdep_this_package()
    pkgs <- revdep_children(pkg)
    cat(sprintf("[n=%d] %s\n", length(pkgs), paste(pkgs, collapse = " ")))
  } else if ("--list-grandchildren" %in% args) {
    if (identical(pkg, ".")) pkg <- revdep_this_package()
    pkgs <- revdep_grandchildren(pkg)
    cat(sprintf("[n=%d] %s\n", length(pkgs), paste(pkgs, collapse = " ")))
  } else if ("--list-error" %in% args) {
    pkgs <- revdep_pkgs_with_status(pkg, "error")
    cat(sprintf("[n=%d] %s\n", length(pkgs), paste(pkgs, collapse = " ")))
  } else if ("--list-failure" %in% args) {
    pkgs <- revdep_pkgs_with_status(pkg, "failure")
    cat(sprintf("[n=%d] %s\n", length(pkgs), paste(pkgs, collapse = " ")))
  } else if ("--list-updated" %in% args) {
    pkgs <- revdep_readme_packages(file = file.path(pkg, "revdep", "README.md"))
    pkgs <- subset(pkgs, version < repo_version)$package
    if (length(pkgs) > 0) {
      cat(sprintf("[n=%d] %s\n", length(pkgs), paste(pkgs, collapse = " ")))
    } else {
      cat("No packages have been updated since last run\n")
    }
  } else if ("--list-new" %in% args) {
    pkgs <- revdep_readme_packages(file = file.path(pkg, "revdep", "README.md"))
    children <- revdep_children(pkg)
    pkgs <- setdiff(children, pkgs$package)
    if (length(pkgs) > 0) {
      cat(sprintf("[n=%d] %s\n", length(pkgs), paste(pkgs, collapse = " ")))
    } else {
      cat("No new packages found since last run\n")
    }
  } else if ("--preinstall-update" %in% args) {
    revdep_preinstall_update()
  } else if ("--preinstall-children" %in% args) {
    pkgs <- revdep_children(pkg)
    revdep_preinstall(pkgs, skip = !force)
  } else if ("--preinstall-grandchildren" %in% args) {
    if (identical(pkg, ".")) pkg <- revdep_this_package()
    pkgs <- revdep_grandchildren(pkg)
    revdep_preinstall(pkgs, skip = !force)
  } else if ("--preinstall-error" %in% args) {
    res <- revdepcheck::revdep_summary(pkg)
    revdep_preinstall(revdep_pkgs_with_status(pkg, "error"), skip = !force)
  } else if ("--preinstall-failure" %in% args) {
    res <- revdepcheck::revdep_summary(pkg)
    revdep_preinstall(revdep_pkgs_with_status(pkg, "failure"), skip = !force)
  } else if ("--preinstall-todo" %in% args) {
    pkgs <- todo(pkg = pkg, print = FALSE)
    revdep_preinstall(pkgs, skip = !force)
  } else if ("--preinstall" %in% args) {
    pos <- which("--preinstall" == args)
    if (pos == length(args)) stop("Missing value for option '--preinstall'")
    pkgs <- parse_pkgs(args[seq(from = pos + 1L, to = length(args))])
    revdep_preinstall(pkgs, skip = !force)
  } else {
    if (length(args) > 0L) {
      stop("Unknown command-line arguments: ",
           paste(sQuote(args), collapse = " "))
    }

    status <- import_from("revdepcheck", "status")
    status("SETUP")

    t0 <- Sys.time()
    message(sprintf("Start time: %s", format(t0)))

    ## Check vignettes by default
    ## Requires:
    ## https://github.com/HenrikBengtsson/revdepcheck/tree/feature/check_args
    if (!nzchar(Sys.getenv("R_REVDEPCHECK_CHECK_ARGS"))) {
      Sys.setenv(R_REVDEPCHECK_CHECK_ARGS = "--no-manual")
      ## Assert we're using a 'revdepcheck' version that supports this
      if (!exists("revdep_check_args", mode = "function", envir = getNamespace("revdepcheck"))) {
        stop(sprintf("Environment variable %s is not supported by revdepcheck %s, because it has no revdepcheck:::revdep_check_args(). Please reinstall with remotes::install_github(\"HenrikBengtsson/revdepcheck\", ref=\"feature/check_args\")", sQuote("R_REVDEPCHECK_CHECK_ARGS"), packageVersion("revdepcheck")))
      }
    }

    for (name in c("R_LIBS_USER", "R_LIBS", "R_LIBS_SITE", "R_REVDEPCHECK_TIMEOUT", "R_REVDEPCHECK_NUM_WORKERS", "CRANCACHE_DIR")) {
      message(sprintf("%s=%s", name, sQuote(Sys.getenv(name))))
    }

    check(pkg = pkg)
    t1 <- Sys.time()

    message(sprintf("Finish time: %s", format(t1)))
    message(sprintf("Total check time: %s", format(t1 - t0)))

    revdepcheck::revdep_report(pkg, all = TRUE)
  }
}
