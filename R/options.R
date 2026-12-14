#' @title Configure Allocation Rules
#'
#' @description Collects the rules that govern how [reproject()] spreads
#'   source coverage onto targets: the distance decay kernel, eligibility
#'   constraints (such as district boundaries or travel limits), optional
#'   sequential allocation tiers, and a global distance cutoff.
#'
#'   Without `tiers`, every source allocates in a single pass, weighted by
#'   distance decay and target population. With `tiers`, sources allocate in
#'   tier order, each tier against the target capacity the earlier tiers
#'   left.
#'
#' @param kernel_options an `imumap_kernel_options` object from
#'   [kernel_options()], or a named list of them whose names are regular
#'   expressions matched against source IDs (default:
#'   `kernel_options("gravity")`). Used for single-pass allocation; each tier
#'   carries its own kernel.
#' @param eligibility an `imumap_eligibility_rule` from [eligibility_rule()],
#'   an `imumap_eligibility_rules` set from [eligibility_rules()], a predicate
#'   function `f(source, target)` returning a logical source-by-target matrix,
#'   a logical source-by-target matrix, or `NULL` for no constraint
#'   (default: `NULL`).
#' @param tiers a list of `imumap_allocation_tier` objects from
#'   [allocation_tier()], in order of execution, or `NULL` for single-pass
#'   allocation (default: `NULL`).
#' @param max_distance numeric global distance cutoff in the canonical
#'   geography's CRS units; sources get no weight on targets farther away
#'   (default: `Inf`).
#' @param oversubscription character strategy for tiered allocation when a
#'   tier's demand exceeds a target's remaining capacity: `"clamp"` (truncate
#'   residual capacity at 0), `"proportional"` (scale down flows into
#'   saturated targets), or `"warn"` (default: `"clamp"`).
#' @param sparse logical; should weight matrices be stored as sparse
#'   `dgCMatrix` objects? (default: `TRUE`)
#'
#' @return an `imumap_options` object, a list of the validated arguments.
#'
#' @examples
#' # Single pass: power decay, public schools bounded by district
#' opts <- imumap_options(
#'   kernel_options = kernel_options("power", list(power = 2)),
#'   eligibility = eligibility_rule(
#'     source_filter = list(school_type = "Public"),
#'     match_cols = "district_id"
#'   ),
#'   max_distance = 40000
#' )
#'
#' # Tiered: public schools first, then private schools on residual capacity
#' opts <- imumap_options(
#'   tiers = list(
#'     allocation_tier("public", source_filter = list(school_type = "Public")),
#'     allocation_tier("private", source_filter = list(school_type = "Private"))
#'   )
#' )
#'
#' @export
imumap_options <- function(
  kernel_options = imuMAP::kernel_options("gravity"),
  eligibility = NULL,
  tiers = NULL,
  max_distance = Inf,
  oversubscription = c("clamp", "proportional", "warn"),
  sparse = TRUE
) {
  is_kernel <- function(k) inherits(k, "imumap_kernel_options")
  is_kernel_list <- is.list(kernel_options) &&
    !is.null(names(kernel_options)) &&
    all(vapply(kernel_options, is_kernel, logical(1)))
  stop_fmt_if(
    !is_kernel(kernel_options) && !is_kernel_list,
    ERR_INVALID_KERNEL_OPTIONS,
    arg = "kernel_options"
  )
  stop_fmt_if(
    !is.null(eligibility) &&
      !inherits(
        eligibility,
        c("imumap_eligibility_rule", "imumap_eligibility_rules")
      ) &&
      !is.function(eligibility) &&
      !(is.matrix(eligibility) && is.logical(eligibility)),
    ERR_INVALID_ELIGIBILITY,
    arg = "eligibility"
  )
  if (!is.null(tiers)) {
    stop_fmt_if(
      !is.list(tiers) ||
        length(tiers) == 0 ||
        inherits(tiers, "imumap_allocation_tier"),
      ERR_INVALID_TIER,
      arg = "tiers"
    )
    for (i in seq_along(tiers)) {
      stop_fmt_if(
        !inherits(tiers[[i]], "imumap_allocation_tier"),
        ERR_INVALID_TIER,
        arg = paste0("tiers[[", i, "]]")
      )
    }
  }
  stop_fmt_if(
    !is.numeric(max_distance) ||
      length(max_distance) != 1 ||
      is.na(max_distance) ||
      max_distance < 0,
    ERR_INVALID_MAX_DISTANCE
  )
  oversubscription <- match.arg(oversubscription)
  stop_fmt_if(
    !is.logical(sparse) || length(sparse) != 1 || is.na(sparse),
    ERR_INVALID_FLAG,
    arg = "sparse"
  )

  structure(
    list(
      kernel_options = kernel_options,
      eligibility = eligibility,
      tiers = tiers,
      max_distance = max_distance,
      oversubscription = oversubscription,
      sparse = sparse
    ),
    class = "imumap_options"
  )
}

#' @title Print Allocation Rules Summary
#'
#' @description Prints a concise summary of an `imumap_options` object.
#'
#' @param x an `imumap_options` object.
#' @param ... ignored.
#'
#' @return `x`, invisibly.
#' @export
print.imumap_options <- function(x, ...) {
  kernel <- if (inherits(x$kernel_options, "imumap_kernel_options")) {
    k <- x$kernel_options$kernel
    if (is.function(k)) "<custom function>" else k
  } else {
    paste0("<", length(x$kernel_options), " kernels by source ID>")
  }
  cat(
    "<imumap_options>\n",
    "Allocation:       ",
    if (is.null(x$tiers)) {
      "single pass"
    } else {
      paste(
        vapply(x$tiers, function(t) t$name, character(1)),
        collapse = " -> "
      )
    },
    "\n",
    "Kernel:           ",
    kernel,
    "\n",
    "Eligibility:      ",
    if (is.null(x$eligibility)) "<none>" else class(x$eligibility)[1],
    "\n",
    "Max distance:     ",
    x$max_distance,
    "\n",
    "Oversubscription: ",
    x$oversubscription,
    "\n",
    "Sparse matrices:  ",
    x$sparse,
    "\n",
    sep = ""
  )
  invisible(x)
}
