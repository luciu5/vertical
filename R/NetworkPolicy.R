# Both fit types use the same physical flow at the two ends of a link.
# Initialize its quota anchor once, before any step changes ownership or prices.
.network_policy_init <- function(model, tariffPre = NULL, quotaPre = NULL) {
  .vertical_assert_model(model)
  if (.vertical_consolidated(model))
    stop("Consolidated retail pricing does not support trade-policy promotion.")
  n <- length(model@down@prices)
  tariff <- .vertical_policy_list(tariffPre, n, "tariff", "tariffPre")
  quota <- .vertical_policy_list(quotaPre, n, "quota", "quotaPre")
  if (any(tariff$up != 0) || any(tariff$down != 0) ||
      any(is.finite(quota$up)) || any(is.finite(quota$down))) {
    stop("promotion is policy neutral: tariffPre must be zero and quotaPre must be Inf; apply new policies through simulate()")
  }
  # Shares, including the second-score upstream-price adjustment, define
  # the single physical flow; calcQuantities(down) alone does not do so.
  size <- model@down@mktSize
  if (is.na(size)) size <- 1
  quantity <- calcShares(model, preMerger = TRUE) * size
  names(quantity) <- model@down@labels
  if (any(!is.finite(quantity)) || any(quantity < 0)) {
    stop("policy promotion requires finite non-negative fitted quantities")
  }
  .vertical_policy_check(model, tariff, quota, quantity)
  capacities <- lapply(quota, .vertical_policy_capacity, quantity = quantity)
  zeros <- lapply(quota, function(x) rep(0, length(x)))
  state <- list(baseline_quantity = quantity,
    cumulative_costs = list(up = rep(0, n), down = rep(0, n)),
    tariffPre = tariff, tariffPost = tariff, quotaPre = quota,
    quotaPost = quota, capacityPre = capacities, capacityPost = capacities,
    shadowPre = zeros, shadowPost = zeros,
    solver = list(status = "source baseline", strategy = "promotion; no solve"))
  attr(model, "vertical_trade_policy") <- state
  model
}

#' @rdname as_vertical_trade_fit
#' @export
setMethod("as_vertical_trade_fit", "SupplyChainFit",
  function(object, tariffPre = NULL, quotaPre = NULL, ...) {
    if (length(list(...))) stop("unsupported supply-chain policy promotion argument")
    if (is.null(object@model$kernel)) stop("Requires a calibrated two-tier bargaining network")
    model <- object@model$kernel
    if (!is.null(.vertical_policy_state(model)))
      stop("Supply-chain fit already supports policy. Change policy with simulate().")
    model <- .network_policy_init(model, tariffPre, quotaPre)
    object@model$chain$linked_only <- TRUE
    object@model$kernel <- model
    object@model$policy <- .vertical_policy_state(model)
    object@diagnostics$policy_promotion <- list(source = "SupplyChainFit",
      recalibrated = FALSE, demand_price_level = if (model@supplyDown == "2nd")
        "upstream" else "downstream")
    object
  })

# Update only active constraints after linked exits. Capacities always use the
# original physical quantities, including when a paused path is resumed.
.network_policy_step <- function(model, changes, subset, cumulative) {
  if (is.null(.vertical_policy_state(model))) {
    if (!is.null(changes$tariff) || !is.null(changes$quota))
      stop("Enable policy with as_vertical_trade_fit() or calibrate(..., trade = TRUE).")
    return(model)
  }
  .vertical_policy_update(model, changes, subset, cumulative)
}
