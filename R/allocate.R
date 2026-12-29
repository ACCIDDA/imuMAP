#' @title Allocate Source Coverage Across Targets
#'
#' @description Projects source-level coverage data (or Bayesian posterior
#'   draws) across target spatial units using pre-computed allocation weights.
#'   An internal step of [reproject()].
#'
#' @param coverage_data a [data.frame()] of source-level values with column
#'   `id` (matching `weights` source IDs) and either `population` (source size,
#'   e.g. school enrollment) and `coverage`, or a value column alongside
#'   `draws_col`. Each `id` should appear once.
#' @param weights an `imumap_weights` object from `calc_allocation_weights()`
#'   or `calc_iterative_weights()`.
#' @param draws_col string naming the posterior draws column, or `NULL` when
#'   `coverage_data` holds no draws.
#'
#' @return a [data.table::data.table()] of allocated values by target `id`.
#'   Without `draws_col`, it has columns:
#'   - `id`: target ID.
#'   - `allocated_population`: the source population allocated to the target.
#'   - `coverage`: the population-weighted average of the coverage allocated to
#'     the target, or `NA` where no source allocates to it.
#'
#' @importFrom stats setNames
#' @importFrom data.table as.data.table data.table rbindlist
#' @keywords internal
#' @noRd
allocate <- function(coverage_data, weights, draws_col = NULL) {
  stop_fmt_if(
    !inherits(weights, "imumap_weights"),
    ERR_INVALID_WEIGHTS,
    arg = "weights"
  )

  cov_dt <- data.table::as.data.table(coverage_data)

  stop_fmt_if(
    !"id" %in% names(cov_dt),
    ERR_MISSING_COLUMN,
    col = "id",
    name = "coverage_data"
  )

  cov_dt$id <- as.character(cov_dt$id)
  src_ids <- weights$source_ids
  tgt_ids <- weights$target_ids
  w_mat <- weights$weights

  # Align source IDs
  if (!is.null(draws_col) && draws_col %in% names(cov_dt)) {
    # Bayesian posterior draws handling
    val_col <- setdiff(names(cov_dt), c("id", draws_col))[1]
    draw_ids <- unique(cov_dt[[draws_col]])

    res_list <- vector("list", length(draw_ids))
    for (idx in seq_along(draw_ids)) {
      dr <- draw_ids[idx]
      sub_dt <- cov_dt[get(draws_col) == dr]
      src_vec <- setNames(sub_dt[[val_col]], sub_dt$id)[src_ids]
      src_vec[is.na(src_vec)] <- 0

      tgt_vals <- as.numeric(Matrix::crossprod(w_mat, src_vec))
      res_list[[idx]] <- data.table::data.table(
        id = tgt_ids,
        draw = dr,
        value = tgt_vals
      )
    }
    res_dt <- data.table::rbindlist(res_list)
    return(res_dt)
  }

  # Standard allocation: spread each source's population over its targets with
  # the weights, and give each target the population-weighted average of the
  # coverage it receives
  for (col in c("population", "coverage")) {
    stop_fmt_if(
      !col %in% names(cov_dt),
      ERR_MISSING_COLUMN,
      col = col,
      name = "coverage_data"
    )
  }

  pop_vec <- setNames(cov_dt$population, cov_dt$id)[src_ids]
  cov_vec <- setNames(cov_dt$coverage, cov_dt$id)[src_ids]
  pop_vec[is.na(pop_vec)] <- 0

  tgt_allocated <- as.numeric(Matrix::crossprod(w_mat, pop_vec))
  tgt_vax <- as.numeric(Matrix::crossprod(w_mat, cov_vec * pop_vec))
  tgt_cov <- ifelse(tgt_allocated > 0, tgt_vax / tgt_allocated, NA_real_)

  data.table::data.table(
    id = tgt_ids,
    allocated_population = tgt_allocated,
    coverage = tgt_cov
  )
}
