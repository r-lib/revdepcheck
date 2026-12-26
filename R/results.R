#' Display revdep results
#'
#' Use this to see nicely formatted results of processed packages while
#' [revdep_check()] is running in another process. `revdep_summary()`
#' displays summary results for all complete checks. `revdep_details()`
#' shows you the details for one
#'
#' @export
#' @param pkg Path to package
#' @param revdep Name of revdep package.

revdep_details <- function(pkg = ".", revdep) {
  assert_that(is_string(revdep))

  structure(
    db_results(pkg, revdep)[[1]],
    class = "revdepcheck_details"
  )
}

#' @export

print.revdepcheck_results <- function(x, ...) {
  for (package in x) {
    print(summary(package))
  }
  invisible(x)
}

#' @export
#' @rdname revdep_details

revdep_summary <- function(pkg = ".") {
  structure(
    db_results(pkg, NULL),
    class = "revdepcheck_results"
  )
}

#' @export
#' @importFrom cli rule
#' @importFrom crayon cyan red bold

print.revdepcheck_details <- function(x, ...) {
  ## Header
  version <- x$versions[[1]] %||% x$version
  right <- if (is_string(version) && nzchar(version)) {
    cyan(x$package, version)
  } else {
    cyan(x$package)
  }
  cat_rule(
    left = cyan("Reverse dependency check"),
    right = right,
    line_col = "cyan",
    line = 2
  )

  ## First a summary
  cat_line()
  if (identical(x$status, "E") || is.null(x$cmp)) {
    cat_line("Status: ", bold(red("ERROR")))
    cat_line()
  } else {
    print(structure(x, class = "rcmdcheck_comparison"), header = FALSE)
  }

  ## Old version
  cat_rule(left = "Before")
  old <- if (
    !inherits(x$old, "rcmdcheck") &&
      is.list(x$old) &&
      length(x$old) == 1 &&
      inherits(x$old[[1]], "rcmdcheck")
  ) {
    x$old[[1]]
  } else {
    x$old
  }
  print_details_check(old)
  cat_line()

  ## New version
  cat_rule(left = "After")
  print_details_check(x$new)

  invisible(x)
}

print_details_check <- function(x) {
  if (inherits(x, "rcmdcheck")) {
    print(x, header = FALSE)
    print_install_out(x)
  } else if (is.null(x)) {
    cat_line(red("<No check results>"))
  } else if (inherits(x, "error")) {
    cat_line(red("<Error before the package check started>"))
    if (is_string(x$message) && nzchar(x$message)) {
      cat_line(x$message)
    }
  } else if (is.list(x)) {
    cat_line(red("<Error before the package check started>"))
    if (has_nonempty_text(x$errormsg)) {
      cat_line(paste(x$errormsg[!is.na(x$errormsg)], collapse = "\n"))
    }
    print_details_output("stdout", x$stdout)
    print_details_output("stderr", x$stderr)
  } else {
    cat_line(red("<Error before the package check started>"))
    if (has_nonempty_text(x)) {
      cat_line(paste(x[!is.na(x)], collapse = "\n"))
    }
  }
}

has_nonempty_text <- function(x) {
  is.character(x) && length(x) && any(nzchar(x, keepNA = TRUE), na.rm = TRUE)
}

print_details_output <- function(label, lines) {
  if (!has_nonempty_text(lines)) {
    return()
  }

  lines <- lines[!is.na(lines)]
  cat("\n", symbol$line, symbol$line, " ", label, ":\n", sep = "")
  cat(line_trunc(lines), sep = "\n")
}

#' @importFrom rcmdcheck check_details
#' @importFrom utils tail

print_install_out <- function(x) {
  details <- check_details(x)
  if (
    any(grepl(
      "Installation failed.*00install.out.*for details",
      details$errors
    ))
  ) {
    out <- strsplit(details$install_out, "\n")[[1]]
    cat("\n", symbol$line, symbol$line, sep = "")
    if (length(out) > 15) {
      cat(" 'install.out' contents (last 13 lines):\n")
      out <- c("...", tail(out, 13))
    } else {
      cat(" 'install.out' contents:\n")
    }
    cat(out, sep = "\n")
  }
}
