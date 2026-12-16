# Policy accounting and constrained equilibrium belong to vertical.  The
# antitrust Counterfactual classes remain the neutral scenario interface.

#' A policy-aware fitted vertical market
#' @slot upstream_policy Neutral upstream tariff, quota, capacity and originating
#'   fitted physical quantity.
#' @slot downstream_policy Neutral downstream tariff, quota, capacity and
#'   originating fitted physical quantity.
#' @exportClass VerticalTradeFit
setClass("VerticalTradeFit", contains = "VerticalFit",
  slots = c(upstream_policy = "list", downstream_policy = "list"))

#' Enable trade counterfactuals on a fitted vertical market
#'
#' Promotion copies the fitted model without calibration or an equilibrium
#' solve. Tariffs are fractions of gross purchaser prices, with seller
#' receipts `(1 - tariff) * price`. Convert a statutory rate `a` using
#' `a / (1 + a)`, so a 25 percent duty is entered as 0.20. Quotas are multiples of the originating
#' fitted physical quantity. Missing tiers default to zero tariffs and
#' infinite quotas. Policy changes use the antitrust Counterfactual API.
#' @param object A fitted `VerticalFit`.
#' @param tariffPre,quotaPre Optional named lists with `up` and `down`
#'   numeric vectors (scalars expand). Only zero tariffs and unconstrained
#'   quotas are accepted; apply new policy through `simulate()`.
#' @param counterfactual An antitrust `Counterfactual` containing supported
#'   ownership, costs, tariff and quota changes.
#' @param ownerPost A `Counterfactual` for the simulation method.
#' @param priceStart Optional list of finite `up` and `down` price vectors in
#'   fitted product order. Only active prices being solved use these starts.
#' @param mcDelta,subset,capacitiesPost,bargpowerPost,solver,isMax
#'   Legacy scenario arguments; supplying these with a policy counterfactual
#'   is rejected. Linked-product exit removes both tiers through the antitrust Counterfactual API.
#' @param last_result Last solved vertical policy model when resuming.
#' @param steps Non-empty list of antitrust `CounterfactualStep` objects.
#' @param cumulative_costs Cumulative tier-specific cost shocks. When omitted,
#'   direct resume retains the shocks stored on `last_result`.
#' @param ... Simulation accepts `policy_control`, a list with positive `tol`
#'   (default `1e-8`), `maxit` (`500`) and `max_active_sets` (`100`). Other
#'   converter or solver arguments are rejected.
#' @return `as_vertical_trade_fit()` returns a `VerticalTradeFit` with the
#'   fitted model, policy state and original quantity anchors. Simulation
#'   returns the solved vertical equilibrium for one step or a
#'   `CounterfactualPath` for several steps. `simulate_steps()` returns a list
#'   with `results` and `cumulative_costs`. Validation returns the supplied
#'   counterfactual invisibly.
#' @details Prices are gross purchaser payments; seller receipts are always
#'   `(1 - tariff) * price`, with the fitted physical cost primitives unchanged.
#'   Quota capacities are multiples of the originating fitted quantities and
#'   remain anchored there through sequences and resumes.
#'   Ownership updates use a list of tier vectors. A named vector changes
#'   only its named active products; an omitted tier keeps its owners.
#'   Use [vertical_path_prices()] for gross prices by tier across the path.
#'   Finite quotas require
#'   the full-chain Bertrand model. Tariffs and finite quotas on the same tier,
#'   two finite quota tiers on one product, and zero quotas on positive fitted
#'   output are rejected. Flat second-score auctions support upstream tariffs;
#'   only the full chain is supported for auctions. Wholesaler-only Bertrand
#'   policy bargaining uses realized downstream profit at fixed retail prices.
#'   Even a neutral policy can therefore differ from ordinary wholesaler-only
#'   bargaining, which uses implied markups. For auctions, downstream tariffs
#'   and finite quotas require an unimplemented allocation
#'   derivation and fail explicitly.
#' @seealso The runnable policy task in
#'   `vignette("vertical-tariffs-quotas", package = "vertical")`; the repository
#'   README links its source when rendered guides are not installed.
#' @examples
#' shares <- c(.15, .20)
#' markup <- 1 / (1 - shares)
#' wholesale <- c(1, 1.2) + markup
#' retail <- wholesale + c(.5, .6) + markup
#' fit <- calibrate("logit", prices = retail, shares = shares,
#'   margins = markup / retail, ownerPre = c("D1", "D2"),
#'   pricesUp = wholesale, marginsUp = markup / wholesale,
#'   ownerPreUp = c("U1", "U2"), insideSize = 35)
#' policy_fit <- as_vertical_trade_fit(fit)
#' result <- simulate(policy_fit, counterfactual(tariff = list(up = .02)))
#' calcPrices(result, preMerger = FALSE)
#' @export
setGeneric("as_vertical_trade_fit", function(object, ...)
  standardGeneric("as_vertical_trade_fit"))

.vertical_policy_vector <- function(value, n, kind, name) {
  default <- if (kind == "tariff") 0 else Inf
  if (is.null(value)) value <- rep(default, n)
  if (!is.numeric(value) || !is.null(dim(value)) ||
      !length(value) || !length(value) %in% c(1L, n)) {
    stop("'", name, "' must be a numeric scalar or length-k vector")
  }
  if (length(value) == 1L) value <- rep(value, n)
  value[is.na(value)] <- default
  if (kind == "tariff" && (any(!is.finite(value)) || any(value >= 1))) {
    stop("'", name, "' must be finite and less than 1")
  }
  if (kind == "quota" && any(value < 0)) {
    stop("'", name, "' must be non-negative, with Inf unconstrained")
  }
  value
}

.vertical_policy_list <- function(value, n, kind, name, current = NULL) {
  if (is.null(value)) {
    if (!is.null(current)) return(current)
    value <- list()
  }
  if (!is.list(value) || (length(value) &&
      (is.null(names(value)) || any(!names(value) %in% c("up", "down")) ||
       anyDuplicated(names(value))))) {
    stop("'", name, "' must be a named list with optional 'up' and 'down' tiers")
  }
  result <- list()
  for (tier in c("up", "down")) {
    if (is.null(value[[tier]]) && !is.null(current)) {
      result[[tier]] <- current[[tier]]
    } else {
      result[[tier]] <- .vertical_policy_vector(value[[tier]], n, kind,
        paste0(name, "$", tier))
    }
  }
  result
}

.vertical_policy_capacity <- function(quota, quantity) {
  # In particular, Inf * 0 must remain an unconstrained capacity.
  result <- ifelse(is.infinite(quota), Inf, quota * quantity)
  names(result) <- names(quantity)
  result
}

.vertical_policy_check <- function(model, tariff, quota, quantity,
                                   active = model@down@subset) {
  tariff <- lapply(tariff, function(x) x[active])
  quota <- lapply(quota, function(x) x[active])
  quantity <- quantity[active]
  for (tier in c("up", "down")) {
    if (any(tariff[[tier]] != 0) && any(is.finite(quota[[tier]]))) {
      stop("tariff and quota simultaneously on the same tier ('", tier,
        "') are not supported")
    }
  }
  if (any(is.finite(quota$up) & is.finite(quota$down))) {
    stop("only one finite quota tier per product is supported; tier rent allocation would be non-unique")
  }
  if (model@supplyDown == "2nd" && any(tariff$down != 0)) {
    stop("downstream tariffs for second-score vertical auctions are not supported: net-of-tax winner allocation is not derived; upstream tariffs remain supported")
  }
  finite <- is.finite(quota$up) | is.finite(quota$down)
  if (any(finite) && model@supplyDown == "2nd") {
    stop("finite quotas for second-score vertical auctions are not supported: constrained auction allocation is not derived")
  }
  if (any(finite) && model@chain_level != "full") {
    stop("finite vertical quotas require chain_level = 'full'")
  }
  if (any(finite & quantity > 0 & (quota$up == 0 | quota$down == 0))) {
    stop("a zero quota on positive Logit output has no finite-price equilibrium")
  }
  invisible(NULL)
}

.vertical_policy_state <- function(object) {
  if (methods::is(object, "VerticalFit")) object <- object@model
  attr(object, "vertical_trade_policy", exact = TRUE)
}

#' @rdname as_vertical_trade_fit
#' @export
setMethod("as_vertical_trade_fit", "VerticalFit",
  function(object, tariffPre = NULL, quotaPre = NULL, ...) {
    if (length(list(...))) stop("unsupported vertical policy promotion argument")
    if (methods::is(object, "VerticalTradeFit")) {
      stop("object is already a VerticalTradeFit; change policy with simulate()")
    }
    model <- object@model
    .vertical_assert_model(model)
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
    diagnostics <- object@diagnostics
    diagnostics$policy_promotion <- list(source = "VerticalFit",
      recalibrated = FALSE, demand_price_level = if (model@supplyDown == "2nd")
        "upstream" else "downstream")
    new("VerticalTradeFit", spec = object@spec, model = model,
      parameters = object@parameters, observed = object@observed,
      diagnostics = diagnostics,
      upstream_policy = list(tariffPre = tariff$up, quotaPre = quota$up,
        capacity = capacities$up, baseline_quantity = quantity),
      downstream_policy = list(tariffPre = tariff$down, quotaPre = quota$down,
        capacity = capacities$down, baseline_quantity = quantity))
  })

.vertical_policy_values <- function(object, preMerger) {
  state <- .vertical_policy_state(object)
  suffix <- if (preMerger) "Pre" else "Post"
  list(tariff = state[[paste0("tariff", suffix)]],
    quota = state[[paste0("quota", suffix)]],
    capacity = state[[paste0("capacity", suffix)]],
    shadow = state[[paste0("shadow", suffix)]],
    retention = lapply(state[[paste0("tariff", suffix)]], function(x) 1 - x))
}

.vertical_policy_margins <- function(object, preMerger = TRUE, level = FALSE) {
  values <- .vertical_policy_values(object, preMerger)
  pu <- if (preMerger) object@up@pricePre else object@up@pricePost
  pd <- if (preMerger) object@down@pricePre else object@down@pricePost
  cu <- if (preMerger) object@up@mcPre else object@up@mcPost
  cd <- if (preMerger) object@down@mcPre else object@down@mcPost
  up <- values$retention$up * pu - cu
  down <- values$retention$down * pd - pu - cd
  if (!level) { up <- up / pu; down <- down / pd }
  list(up = as.vector(up), down = as.vector(down))
}

.vertical_policy_demand <- function(object, preMerger) {
  active <- .vertical_active_subset(object, preMerger)
  s <- calcShares(object, preMerger)[active]
  alpha <- object@down@slopes$alpha
  nests <- if (methods::is(object@down, "LogitNests"))
    droplevels(object@down@nests[active])
  result <- .vertical_demand_terms(s, alpha, .vertical_nests(nests, object@down@slopes$sigma))
  result$active <- active
  result
}

.vertical_policy_promote <- function(model) {
  state <- .vertical_policy_state(model)
  if (is.null(state)) return(model)
  for (field in c("tariff", "quota", "capacity", "shadow")) {
    state[[paste0(field, "Pre")]] <- state[[paste0(field, "Post")]]
  }
  attr(model, "vertical_trade_policy") <- state
  model
}

.vertical_policy_update <- function(state, changes, subset, cumulative) {
  policy <- .vertical_policy_state(state)
  n <- length(subset)
  policy$tariffPost <- .vertical_policy_list(changes$tariff, n, "tariff", "tariff",
    policy$tariffPost)
  policy$quotaPost <- .vertical_policy_list(changes$quota, n, "quota", "quota",
    policy$quotaPost)
  .vertical_policy_check(state, policy$tariffPost, policy$quotaPost,
    policy$baseline_quantity, subset)
  policy$capacityPost <- lapply(policy$quotaPost, .vertical_policy_capacity,
    quantity = policy$baseline_quantity)
  policy$shadowPost <- lapply(policy$quotaPost, function(x) rep(0, n))
  policy$cumulative_costs <- cumulative
  attr(state, "vertical_trade_policy") <- policy
  state
}

#' @rdname as_vertical_trade_fit
#' @export
setMethod("validate_counterfactual", "VerticalTradeFit",
  function(object, counterfactual) {
    if (!methods::is(counterfactual, "Counterfactual"))
      stop("'counterfactual' must be a Counterfactual object")
    policy <- .vertical_policy_state(object)
    n <- length(object@model@down@prices)
    model <- object@model
    for (step in counterfactual@steps) {
      changes <- step@changes
      unsupported <- setdiff(names(changes), c("ownership", "costs", "tariff", "quota", "exit"))
      if (length(unsupported)) stop("vertical policy does not support counterfactual field(s): ",
        paste(unsupported, collapse = ", "))
      .vertical_resolve_owner(model, changes$ownership)
      model@down@subset <- .vertical_exit_subset(model, changes$exit)
      .vertical_validate_costs(model, changes$costs)
      policy$tariffPost <- .vertical_policy_list(changes$tariff, n, "tariff", "tariff",
        policy$tariffPost)
      policy$quotaPost <- .vertical_policy_list(changes$quota, n, "quota", "quota",
        policy$quotaPost)
      .vertical_policy_check(model, policy$tariffPost, policy$quotaPost,
        policy$baseline_quantity)
    }
    invisible(counterfactual)
  })

#' @rdname as_vertical_trade_fit
#' @export
setMethod("simulate", "VerticalTradeFit",
  function(object, ownerPost = NULL, mcDelta = NULL, subset = NULL,
           priceStart, capacitiesPost = NULL, bargpowerPost = NULL,
           solver = NULL, isMax = FALSE, ...) {
    if (!methods::is(ownerPost, "Counterfactual")) {
      stop("VerticalTradeFit simulation requires an antitrust Counterfactual")
    }
    .vertical_check_solver(solver, isMax)
    if (!is.null(mcDelta) || !is.null(subset) ||
        !is.null(capacitiesPost) || !is.null(bargpowerPost)) {
      stop("cannot combine a vertical policy Counterfactual with legacy scenario arguments")
    }
    dots <- list(...)
    if (!missing(priceStart)) dots["priceStart"] <- list(priceStart)
    .vertical_run_counterfactual(object, ownerPost, dots)
  })

#' @rdname as_vertical_trade_fit
#' @export
setMethod("simulate_steps", "VerticalTradeFit",
  function(object, last_result, steps, cumulative_costs = NULL, ...) {
    .vertical_assert_model(last_result)
    if (is.null(.vertical_policy_state(last_result)))
      stop("last_result does not contain vertical policy state")
    .vertical_resume(object, last_result, steps, cumulative_costs, list(...))
  })

#' Inspect vertical policy equilibrium diagnostics
#' @param object A `VerticalTradeFit` or a simulated vertical policy model.
#' @param preMerger Whether to inspect the pre-counterfactual state.
#' @return A list with `up` and `down` entries indexed by product and a
#'   `solver` summary. The tier entries contain tariff and seller retention,
#'   quota multiplier, capacity and physical quantity, slack, scarcity value
#'   per unit, complementarity and first-order residuals, and solver status.
#'   The solver summary reports convergence and, for a solved policy, maximum
#'   residuals under its numerical scaling. Slack is measured in physical units,
#'   shadow values in currency per unit and their product in currency.
#'   The solver divides the maximum absolute complementarity product by
#'   the larger of one and total market size. Use checkEquilibrium() to
#'   assess individual equations and bilateral participation at stored prices.
#' @examples
#' shares <- c(.15, .20)
#' markup <- 1 / (1 - shares)
#' wholesale <- c(1, 1.2) + markup
#' retail <- wholesale + c(.5, .6) + markup
#' fit <- calibrate("logit", prices = retail, shares = shares,
#'   margins = markup / retail, ownerPre = c("D1", "D2"),
#'   pricesUp = wholesale, marginsUp = markup / wholesale,
#'   ownerPreUp = c("U1", "U2"), insideSize = 35)
#' result <- simulate(as_vertical_trade_fit(fit),
#'   counterfactual(quota = list(down = c(.8, Inf))))
#' diagnostics <- vertical_policy_diagnostics(result)
#' diagnostics$down[c("capacity", "quantity", "shadow_value")]
#' @export
vertical_policy_diagnostics <- function(object, preMerger = FALSE) {
  if (methods::is(object, "VerticalFit")) object <- object@model
  state <- .vertical_policy_state(object)
  if (is.null(state)) stop("object does not contain vertical trade policy state")
  values <- .vertical_policy_values(object, preMerger)
  active <- .vertical_active_subset(object, preMerger)
  pu <- if (preMerger) object@up@pricePre else object@up@pricePost
  pd <- if (preMerger) object@down@pricePre else object@down@pricePost
  foc <- .vertical_foc(.vertical_market(object, preMerger), c(pu[active], pd[active]))
  size <- object@down@mktSize
  if (is.na(size)) size <- 1
  quantity <- calcShares(object, preMerger) * size
  result <- list()
  for (tier in c("up", "down")) {
    lambda <- values$shadow[[tier]]
    slack <- values$capacity[[tier]] - quantity
    complementarity <- rep(0, length(quantity))
    finite <- is.finite(values$capacity[[tier]])
    complementarity[finite] <- lambda[finite] * slack[finite]
    residual <- rep(NA_real_, length(quantity))
    residual[active] <- foc[[tier]]
    result[[tier]] <- list(tariff = values$tariff[[tier]],
      seller_retention = values$retention[[tier]], quota = values$quota[[tier]],
      capacity = values$capacity[[tier]], quantity = quantity,
      shadow_value = lambda, slack = slack,
      complementarity_residual = complementarity, foc_residual = residual,
      solver_status = state$solver$status)
  }
  result$solver <- state$solver
  result
}
