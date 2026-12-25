# Help links for function names in vignettes. Write a plain code span, such as
# `reproject()` or `pkg::fun()`: pkgdown links it on the website, and
# use_help_links() links it to R's help viewer in the installed vignette.

# Add help links to the code spans of a markdown string, leaving fenced code
# blocks and spans that are already link text unchanged. A span without a
# package is linked only if `package` exports the function.
add_help_links <- function(x, package = "imuMAP") {
  lines <- strsplit(paste(x, collapse = "\n"), "\n", fixed = TRUE)[[1]]
  fence <- grepl("^\\s*```", lines)
  prose <- which(!fence & cumsum(fence) %% 2 == 0)

  span <- "(?<![\\[`])`(?:[A-Za-z][A-Za-z0-9.]*::)?[A-Za-z][A-Za-z0-9._]*\\(\\)`"
  matches <- gregexpr(span, lines[prose], perl = TRUE)
  exports <- getNamespaceExports(package)
  regmatches(lines[prose], matches) <- lapply(
    regmatches(lines[prose], matches),
    function(spans) {
      name <- gsub("`|\\(\\)", "", spans)
      topic <- sub("^.*::", "", name)
      qualified <- grepl("::", name, fixed = TRUE)
      pkg <- ifelse(qualified, sub("::.*$", "", name), package)
      # CRAN rewrites these relative html/ paths to its reference manuals
      path <- ifelse(pkg == package, "../html/", sprintf("../../%s/html/", pkg))
      ifelse(
        qualified | topic %in% exports,
        sprintf("[%s](%s%s.html)", spans, path, topic),
        spans
      )
    }
  )
  paste(lines, collapse = "\n")
}

# Call once in a vignette's setup chunk. Does nothing under pkgdown, which
# links code spans itself.
use_help_links <- function(package = "imuMAP") {
  if (!identical(Sys.getenv("IN_PKGDOWN"), "true")) {
    knitr::knit_hooks$set(
      document = function(x) add_help_links(x, package)
    )
  }
  invisible(NULL)
}
