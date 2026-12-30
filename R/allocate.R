ERR_OVERSUBSCRIBED <- paste(
  "rule {rule} oversubscribes {count} target(s) in age band {band}: {detail:list}"
)

#' @title Allocate One Age Band Rule by Rule
#'
#' @description Applies the rules in order. Under each, every source with
#'   population left shares all of it among its eligible targets with room, in
#'   proportion to kernel weight times room. All sources are placed together.
#'
#' @param supply numeric source populations.
#' @param capacity numeric populations of the target pieces.
#' @param eligible list, per rule, of logical source-by-piece matrices.
#' @param distance numeric source-by-piece distance matrix.
#' @param rules an `imumap_rules` object.
#' @param unit character, the target ID of each piece.
#'
#' @return a list with elements:
#'   - `flows`: a [data.table::data.table()] with columns `source` and `piece`
#'     (indices), `rule` and `allocated_population`.
#'   - `remaining`: numeric, each source's population left over.
#'   - `oversubscribed`: `NULL`, or, when a rule asks more of a target than it
#'     has room for, a `data.table` with columns `rule`, `target_id`,
#'     `requested` and `room`; allocation stops at that rule.
#'
#' @keywords internal
#' @noRd
#' @autoglobal
allocate <- function(supply, capacity, eligible, distance, rules, unit) {
  room <- capacity
  remaining <- supply
  flows <- list(data.table::data.table(
    source = integer(),
    piece = integer(),
    rule = integer(),
    allocated_population = numeric()
  ))
  oversubscribed <- NULL

  for (r in seq_along(rules)) {
    weight <- kernel_weight(rules[[r]]$kernel, distance) * eligible[[r]]
    weight <- weight * rep(room, each = length(supply))
    total <- rowSums(weight)
    active <- remaining > 0 & total > 0
    if (!any(active)) {
      next
    }
    flow <- matrix(0, length(supply), length(capacity))
    flow[active, ] <- weight[active, , drop = FALSE] /
      total[active] *
      remaining[active]

    requested <- colSums(flow)
    # tolerance for floating point error
    over <- requested > room * (1 + 1e-8) + 1e-8
    if (any(over)) {
      oversubscribed <- data.table::data.table(
        rule = r,
        target_id = unit[over],
        requested = requested[over],
        room = room[over]
      )[,
        .(requested = sum(requested), room = sum(room)),
        by = .(
          rule,
          target_id
        )
      ]
      break
    }

    placed <- which(flow > 0, arr.ind = TRUE)
    flows <- c(
      flows,
      list(data.table::data.table(
        source = placed[, 1],
        piece = placed[, 2],
        rule = r,
        allocated_population = flow[placed]
      ))
    )
    room <- pmax(room - requested, 0)
    remaining[active] <- 0
  }

  list(
    flows = data.table::rbindlist(flows),
    remaining = remaining,
    oversubscribed = oversubscribed
  )
}
