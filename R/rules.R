ERR_INVALID_RULE_KERNEL <- paste(
  "`kernel` must be made by gravity(), uniform() or exponential()"
)
ERR_KERNEL_AS_FILTER <- paste(
  "`filter` is a kernel; pass it by name, as in rule(kernel = uniform())"
)
ERR_RULE_AGE_BOTH_SIDES <- paste(
  "a rule may filter on age through 'source.' or 'target.' columns, not both:",
  "{filter}"
)
ERR_INVALID_RULES <- "argument `{arg}` must be made by allocation_rules()"
ERR_NOT_A_RULE <- "every argument of allocation_rules() must be made by rule()"
ERR_RULE_UNKNOWN_COLUMN <- "rule {rule} uses unknown column(s): {cols:all}"
ERR_RULE_UNPREFIXED <- paste(
  "rule {rule} must prefix columns with 'source.' or 'target.': {cols:all}"
)
ERR_RULE_UNKNOWN_NAME <- "rule {rule} uses unknown name(s): {cols:all}"
ERR_RULE_NOT_LOGICAL <- paste(
  "the filter of rule {rule} must give TRUE or FALSE for each source-target",
  "pair"
)

#' @title Define an Allocation Rule
#'
#' @description Says which source and target pairs a rule covers, and the
#'   kernel that shares a source's population among them.
#'
#' @param filter an expression that is `TRUE` for the source and target pairs
#'   the rule covers, naming columns as `source.<column>` and
#'   `target.<column>` (default: `TRUE`, every pair).
#' @param kernel an `imumap_kernel` object from [gravity()], [uniform()] or
#'   [exponential()] (default: `gravity()`).
#'
#' @details
#'   The columns are those of the geography layers (including `id`), plus
#'   `age_min` and `age_max` of the age band being allocated. These are the
#'   target's bands, which source and target share by this stage. A rule may
#'   use age through `source.` or `target.` columns, not both.
#'
#'   Other names are looked up where `rule()` was called, so a filter may use
#'   your own variables, as long as they do not share a name with a column. A
#'   pair for which the filter is `NA` is not covered.
#'
#' @return an `imumap_rule` object.
#'
#' @examples
#' rule(source.county == target.county, uniform())
#' rule(source.id == "s1" & target.id == "c1")
#' rule(kernel = uniform(max_distance = 30000))
#'
#' @export
rule <- function(filter = TRUE, kernel = imuMAP::gravity()) {
  expr <- if (missing(filter)) TRUE else substitute(filter)
  kernels <- c("gravity", "uniform", "exponential")
  stop_fmt_if(
    is.call(expr) && deparse(expr[[1]])[1] %in% kernels,
    ERR_KERNEL_AS_FILTER
  )
  stop_fmt_if(!inherits(kernel, "imumap_kernel"), ERR_INVALID_RULE_KERNEL)
  age <- grep("^(source|target)\\.age_(min|max)$", all.vars(expr), value = TRUE)
  stop_fmt_if(
    length(unique(sub("\\..*", "", age))) > 1,
    ERR_RULE_AGE_BOTH_SIDES,
    filter = deparse1(expr)
  )
  structure(
    list(filter = expr, env = parent.frame(), kernel = kernel),
    class = "imumap_rule"
  )
}

#' @title Order Allocation Rules
#'
#' @description Collects the rules [reproject()] applies, in order of priority.
#'
#' @param ... `imumap_rule` objects from [rule()], highest priority first. With
#'   none, a single `rule()` covers every pair with [gravity()].
#'
#' @details
#'   [reproject()] applies one rule at a time. Each source that the rule covers
#'   places all of its remaining population among the covered targets that
#'   still have room, in proportion to the kernel weight times that room.
#'   Sources are placed together, so their order does not matter. A source with
#'   no covered target that has room waits for a later rule.
#'
#'   Target populations are hard limits. A rule that asks more of a target than
#'   it has room for is an error, as is population left over after the last
#'   rule.
#'
#' @return an `imumap_rules` object, a list of `imumap_rule` objects.
#'
#' @examples
#' allocation_rules(
#'   rule(source.county == target.county, uniform()),
#'   rule(kernel = gravity())
#' )
#'
#' @export
allocation_rules <- function(...) {
  rules <- list(...)
  if (length(rules) == 0) {
    rules <- list(rule())
  }
  is_rule <- vapply(rules, inherits, logical(1), what = "imumap_rule")
  stop_fmt_if(!all(is_rule), ERR_NOT_A_RULE)
  structure(unname(rules), class = "imumap_rules")
}

#' @title Print Allocation Rules
#'
#' @description Prints each rule's filter and kernel.
#'
#' @param x an `imumap_rule` or `imumap_rules` object.
#' @param ... ignored.
#'
#' @return `x`, invisibly.
#' @export
print.imumap_rules <- function(x, ...) {
  cat("<imumap_rules>\n")
  for (i in seq_along(x)) {
    cat(i, ". ", format_rule(x[[i]]), "\n", sep = "")
  }
  invisible(x)
}

#' @rdname print.imumap_rules
#' @export
print.imumap_rule <- function(x, ...) {
  cat(format_rule(x), "\n", sep = "")
  invisible(x)
}

#' @title Format an Allocation Rule
#'
#' @description Writes a rule as the call that would make it.
#'
#' @param x an `imumap_rule` object.
#'
#' @return a string.
#' @keywords internal
#' @noRd
format_rule <- function(x) {
  paste0("rule(", deparse1(x$filter), ", ", format_kernel(x$kernel), ")")
}

#' @title Evaluate a Rule's Filter Over All Pairs
#'
#' @description Evaluates the filter for every source and target pair, after
#'   checking the names it uses.
#'
#' @param x an `imumap_rule` object.
#' @param source,target data frames of each side's columns, one row per
#'   location.
#' @param index integer, the rule's position, for messages.
#'
#' @return a logical source-by-target matrix.
#' @keywords internal
#' @noRd
eval_rule_filter <- function(x, source, target, index) {
  names_used <- all.vars(x$filter)
  prefixed <- grepl("^(source|target)\\.", names_used)
  columns <- c(
    paste0("source.", names(source), recycle0 = TRUE),
    paste0("target.", names(target), recycle0 = TRUE)
  )
  unknown <- setdiff(names_used[prefixed], columns)
  stop_fmt_if(
    length(unknown) > 0,
    ERR_RULE_UNKNOWN_COLUMN,
    rule = index,
    cols = unknown
  )
  bare <- names_used[!prefixed]
  unprefixed <- intersect(bare, c(names(source), names(target)))
  stop_fmt_if(
    length(unprefixed) > 0,
    ERR_RULE_UNPREFIXED,
    rule = index,
    cols = unprefixed
  )
  missing_names <- bare[!vapply(bare, exists, logical(1), envir = x$env)]
  stop_fmt_if(
    length(missing_names) > 0,
    ERR_RULE_UNKNOWN_NAME,
    rule = index,
    cols = missing_names
  )

  n_source <- nrow(source)
  n_target <- nrow(target)
  i <- rep(seq_len(n_source), times = n_target)
  j <- rep(seq_len(n_target), each = n_source)
  pairs <- lapply(stats::setNames(nm = names_used[prefixed]), function(v) {
    col <- sub("^(source|target)\\.", "", v)
    if (startsWith(v, "source.")) source[[col]][i] else target[[col]][j]
  })
  keep <- eval(x$filter, pairs, x$env)
  stop_fmt_if(
    !is.logical(keep) || !length(keep) %in% c(1, length(i)),
    ERR_RULE_NOT_LOGICAL,
    rule = index
  )
  keep <- rep_len(keep, length(i))
  keep[is.na(keep)] <- FALSE
  matrix(keep, n_source, n_target)
}
