# Help links for function names in vignettes. rmarkdown's `highlight_downlit`
# output option (set in the vignette header) and pkgdown both use downlit, which
# links code spans such as `reproject()` and the calls in code chunks.

# Call once in a vignette's setup chunk, so that in the installed vignette the
# functions of `package` open in R's help viewer. Other packages' functions
# link to their websites. Does nothing under pkgdown, which sets its own links.
use_help_links <- function(package = "imuMAP") {
  # an index of help topics, which only an installed package has
  aliases <- system.file("help", "aliases.rds", package = package)
  if (!identical(Sys.getenv("IN_PKGDOWN"), "true") && nzchar(aliases)) {
    options(
      downlit.package = package,
      downlit.attached = package,
      downlit.topic_index = readRDS(aliases),
      # CRAN rewrites these relative paths to its reference manuals
      downlit.topic_path = "../html/"
    )
  }
  invisible(NULL)
}
