# Vertical simulation owns only the vertical ownership, cost, subset, and
# sequential-state transitions. Equilibrium calculations dispatch through
# antitrust generics and the vertical economic methods in this package.

.vertical_exit_subset <- function(model, exit = NULL) {
  n <- length(model@down@prices)
  active <- model@down@subset
  if (is.null(exit)) return(active)
  if (is.logical(exit)) {
    if (length(exit) != n || anyNA(exit)) stop("'exit' must be a length-k logical active-product vector without NAs")
    keep <- exit
  } else {
    if (is.character(exit)) {
      if (anyNA(exit) || any(!exit %in% model@down@labels))
        stop("character 'exit' values must match fitted product labels")
      exit <- match(exit, model@down@labels)
    }
    if (!is.numeric(exit) || anyNA(exit) || any(!is.finite(exit)) ||
        any(exit < 1 | exit > n | exit != as.integer(exit)))
      stop("'exit' must contain valid product indices or labels")
    keep <- rep(TRUE, n)
    keep[as.integer(exit)] <- FALSE
  }
  active <- active & keep
  if (!any(active)) stop("'exit' must retain at least one active linked product")
  active
}

.vertical_resolve_owner <- function(model, ownerPost) {
  current <- list(up = model@up@ownerPre, down = model@down@ownerPre)
  if (is.null(ownerPost)) return(current)
  tiers <- names(ownerPost)
  if (!is.list(ownerPost) || !length(tiers) || anyDuplicated(tiers) ||
      !all(tiers %in% names(current))) {
    stop("Vertical 'ownerPost' must be a named list of 'up' and/or 'down' ownership vectors.")
  }
  active <- .vertical_active_subset(model, preMerger = FALSE)
  for (tier in tiers) {
    owners <- ownerPost[[tier]]
    if (is.null(owners)) next
    if (!is.atomic(owners) || !is.null(dim(owners)) || anyNA(owners)) {
      stop("Vertical 'ownerPost' must supply ownership vectors without NAs.")
    }
    products <- names(owners)
    if (is.null(products)) {
      if (length(owners) != length(current[[tier]])) {
        stop("Unnamed vertical ownership vectors must match the fitted '", tier, "' market.")
      }
      current[[tier]] <- owners
      next
    }
    if (anyNA(products) || any(!nzchar(products)) || anyDuplicated(products)) {
      stop("Named vertical ownership updates require unique, non-empty product labels.")
    }
    labels <- methods::slot(model, tier)@labels
    if (anyDuplicated(labels)) {
      stop("Named vertical ownership updates require unique fitted product labels.")
    }
    index <- match(products, labels)
    if (anyNA(index)) {
      stop("Unknown product label(s) in vertical '", tier, "' ownership: ",
           paste(products[is.na(index)], collapse = ", "))
    }
    if (any(!active[index])) {
      stop("Named vertical ownership updates require active linked products: ",
           paste(products[!active[index]], collapse = ", "))
    }
    current[[tier]] <- as.vector(current[[tier]])
    current[[tier]][index] <- as.vector(owners)
  }
  current
}

.vertical_check_solver <- function(solver, isMax) {
  if (!is.null(solver)) stop("Custom 'solver' selection is unsupported for vertical bargaining.")
  if (!identical(isMax, FALSE))
    stop("'isMax' must be FALSE. checkEquilibrium() checks first-order conditions only.")
}

.vertical_price_start <- function(model, start) {
  n <- length(model@down@prices)
  if (!is.list(start) || length(start) != 2L ||
      !setequal(names(start), c("up", "down")) ||
      !all(vapply(start, function(x)
        is.numeric(x) && is.null(dim(x)) && length(x) == n && all(is.finite(x)),
        logical(1)))) {
    stop("'priceStart' requires a list of finite 'up' and 'down' vectors in fitted product order.")
  }
  start
}

.vertical_validate_costs <- function(model, mcDelta) {
  if (is.null(mcDelta)) {
    return(list(up = rep(0, length(model@up@prices)),
                down = rep(0, length(model@down@prices))))
  }
  if (!is.list(mcDelta) || !all(c("up", "down") %in% names(mcDelta)) ||
      !is.numeric(mcDelta$up) || !is.numeric(mcDelta$down) ||
      length(mcDelta$up) != length(model@up@prices) ||
      length(mcDelta$down) != length(model@down@prices) ||
      anyNA(mcDelta$up) || anyNA(mcDelta$down)) {
    stop("For vertical bargaining, 'mcDelta' must be a list with numeric 'up' and 'down' vectors matching the fitted markets and no NAs.")
  }
  mcDelta
}

.vertical_refresh_flags <- function(model) {
  classification <- .vertical_classify_model(model)
  model@isHorizontal <- classification$horizontal
  model@isUpstream <- classification$upstream_horizontal
  model
}

.vertical_simulate_model <- function(model, ownerPost = NULL, mcDelta = NULL,
                                     subset = NULL, dots = list()) {
  .vertical_assert_model(model)
  if ("retailer_objective" %in% names(dots))
    stop("Select retailer_objective in calibrate() or update() before simulation.")
  ownerPost <- .vertical_resolve_owner(model, ownerPost)
  mcDelta <- .vertical_validate_costs(model, mcDelta)
  if (any(mcDelta$up > 0, na.rm = TRUE) ||
      any(mcDelta$down > 0, na.rm = TRUE)) {
    warning("positive values of 'mcDelta' imply an INCREASE in marginal costs")
  }
  if (!is.null(subset) &&
      (!is.logical(subset) ||
       length(subset) != length(model@down@prices) ||
       anyNA(subset) || !any(subset))) {
    stop("'subset' must be a logical vector the same length as the fitted prices with at least one TRUE value.")
  }
  if (is.null(subset)) subset <- model@down@subset
  subset <- model@down@subset & subset
  if (!any(subset)) {
    stop("'subset' must retain at least one product already active in the fitted model.")
  }

  model@up@ownerPost <- ownerPost$up
  model@down@ownerPost <- ownerPost$down
  model@up@mcDelta <- mcDelta$up
  model@down@mcDelta <- mcDelta$down
  model@down@subset <- subset
  model@up@bargpowerPost <- .vertical_post_weights(
    model, ownerPost$up, ownerPost$down, subset)
  model <- .vertical_refresh_flags(model)
  model <- ownerToMatrix(model, preMerger = FALSE)

  costs <- calcMC(model, preMerger = FALSE)
  model@up@mcPost <- costs$up
  model@down@mcPost <- costs$down
  if (is.null(.vertical_policy_state(model))) {
    # Keep overrides local to the solve, including when a path is resumed.
    trial <- model
    if ("priceStart" %in% names(dots)) {
      start <- .vertical_price_start(model, dots[["priceStart"]])
      trial@up@priceStart <- start$up
      trial@down@priceStart <- start$down
      dots$priceStart <- NULL
    }
    prices <- do.call(calcPrices, c(list(trial, preMerger = FALSE), dots))
  } else {
    prices <- do.call(.vertical_policy_solve,
      c(list(model, preMerger = FALSE), dots))
    policy <- .vertical_policy_state(model)
    policy$shadowPost <- prices$shadow
    policy$solver <- prices$solver
    attr(model, "vertical_trade_policy") <- policy
  }
  model@up@pricePost <- prices$up
  model@down@pricePost <- prices$down
  .vertical_report_transfers(model)
}

.vertical_promote <- function(model) {
  .vertical_assert_model(model)
  attr(model, "vertical_pre_subset") <- model@down@subset
  if (model@supplyDown == "2nd") {
    # Antitrust applies the cumulative additive auction shock relative to
    # the outside option only in the post state. Preserve it for pre readers.
    d <- model@down
    reference <- if (is.na(d@normIndex)) d@priceOutside else d@mcDelta[d@normIndex]
    attr(model, "vertical_auction_shift") <- d@slopes$alpha * (d@mcDelta - reference)
  }
  model@up@ownerPre <- model@up@ownerPost
  model@down@ownerPre <- model@down@ownerPost
  model@up@bargpowerPre <- model@up@bargpowerPost
  model@down@pricePre <- model@down@pricePost
  model@up@pricePre <- model@up@pricePost
  model@down@mcPre <- model@down@mcPost
  model@up@mcPre <- model@up@mcPost
  model <- ownerToMatrix(model, preMerger = TRUE)
  .vertical_policy_promote(model)
}

.vertical_step_costs <- function(model, cumulative, change) {
  if (is.null(change)) return(cumulative)
  change <- .vertical_validate_costs(model, change)
  current_up <- if (is.null(cumulative)) NULL else cumulative$up
  current_down <- if (is.null(cumulative)) NULL else cumulative$down
  list(
    up = antitrust::compound_cost_shocks(model@up, current_up, change$up),
    down = antitrust::compound_cost_shocks(model@down, current_down, change$down)
  )
}

.vertical_solve_steps <- function(state, steps, cumulative = NULL, dots = list()) {
  results <- vector("list", length(steps))
  policy <- !is.null(.vertical_policy_state(state))
  for (i in seq_along(steps)) {
    changes <- steps[[i]]@changes
    cumulative <- .vertical_step_costs(state, cumulative, changes$costs)
    subset <- .vertical_exit_subset(state, changes$exit)
    if (policy) state <- .vertical_policy_update(state, changes, subset, cumulative)
    result <- .vertical_simulate_model(state, ownerPost = changes$ownership,
      mcDelta = cumulative, subset = subset, dots = dots)
    results[[i]] <- .vertical_attach_merger_metadata(result)
    if (i < length(steps)) state <- .vertical_promote(results[[i]])
  }
  list(results = results, cumulative_costs = cumulative)
}

.vertical_run_counterfactual <- function(object, scenario, dots) {
  validate_counterfactual(object, scenario)
  solved <- .vertical_solve_steps(object@model, scenario@steps, dots = dots)
  if (length(scenario@steps) > 1L) {
    return(new("CounterfactualPath", initial = object@model,
      steps = scenario@steps, results = solved$results,
      diagnostics = list(fit = object, cumulative_costs = solved$cumulative_costs)))
  }
  result <- solved$results[[1L]]
  attr(result, "counterfactual")$model_spec <- object@spec
  attr(result, "counterfactual")$fields <- scenario
  result
}

.vertical_resume <- function(object, last_result, steps, cumulative, dots) {
  if (!is.list(steps) || !length(steps) ||
      !all(vapply(steps, methods::is, logical(1), "CounterfactualStep")))
    stop("'steps' must be a non-empty list of CounterfactualStep objects")
  if (!identical(.vertical_objective(object@model), .vertical_objective(last_result)))
    stop("Cannot resume with a different retailer_objective.")
  object@model <- last_result
  validate_counterfactual(object, new("Counterfactual", steps = steps))
  state <- .vertical_promote(last_result)
  if (is.null(cumulative)) {
    policy <- .vertical_policy_state(last_result)
    cumulative <- if (!is.null(policy)) policy$cumulative_costs else
      list(up = last_result@up@mcDelta, down = last_result@down@mcDelta)
  }
  .vertical_solve_steps(state, steps, .vertical_validate_costs(state, cumulative), dots)
}

# Validate all steps before solving. Track exits and policy changes on the
# local copy so later steps see the same available products and restrictions.
.vertical_validate_steps <- function(object, counterfactual, policy = FALSE) {
  if (!methods::is(counterfactual, "Counterfactual"))
    stop("'counterfactual' must be a Counterfactual object")
  state <- object@model
  allowed <- c("ownership", "costs", "exit", if (policy) c("tariff", "quota"))
  for (step in counterfactual@steps) {
    changes <- step@changes
    unsupported <- setdiff(names(changes), allowed)
    if (length(unsupported)) {
      label <- if (policy) "vertical policy" else paste0("model '", object@spec$id, "'")
      stop(label, " does not support counterfactual field(s): ",
           paste(unsupported, collapse = ", "))
    }
    owners <- .vertical_resolve_owner(state, changes$ownership)
    state@down@subset <- .vertical_exit_subset(state, changes$exit)
    state@up@bargpowerPre <- .vertical_post_weights(
      state, owners$up, owners$down, state@down@subset)
    state@up@ownerPre <- owners$up
    state@down@ownerPre <- owners$down
    if (!is.null(changes$costs)) .vertical_validate_costs(state, changes$costs)
    if (policy)
      state <- .vertical_policy_update(state, changes, state@down@subset, NULL)
  }
  invisible(counterfactual)
}

#' Validate a vertical counterfactual
#'
#' Ownership, cost changes and cumulative linked-product exit have defined
#' vertical bargaining mechanics. A named ownership update addresses products
#' active at the start of its step. Other fields fail explicitly.
#' @param object A calibrated `VerticalFit`.
#' @param counterfactual A `Counterfactual` created by [counterfactual()].
#' @return The validated counterfactual, invisibly.
#' @export
setMethod("validate_counterfactual", "VerticalFit",
  function(object, counterfactual) {
    .vertical_validate_steps(object, counterfactual)
  }
)

#' Solve sequential vertical counterfactual steps
#'
#' @param object The originating `VerticalFit`.
#' @param last_result The final vertical equilibrium from the existing path.
#' @param steps A non-empty list of `CounterfactualStep` objects.
#' @param cumulative_costs Existing cumulative upstream and downstream cost
#'   shocks, when resuming a path. If omitted, the retained shocks from
#'   `last_result` carry forward.
#' @param ... Additional arguments passed to the vertical price solver.
#' @return A list containing solved results and cumulative cost shocks.
#' @export
setMethod("simulate_steps", "VerticalFit",
  function(object, last_result, steps, cumulative_costs = NULL, ...) {
    .vertical_assert_model(last_result)
    .vertical_resume(object, last_result, steps, cumulative_costs, list(...))
  }
)

#' Simulate a vertical counterfactual
#'
#' @param object A calibrated `VerticalFit`.
#' @param ownerPost A named list with `up` and/or `down` ownership vectors,
#'   or a `Counterfactual` with that list in its `ownership` field. An unnamed
#'   vector replaces one tier's ownership in fitted product order. A named
#'   vector changes only the named active products. An omitted tier retains
#'   its current ownership. Simultaneous same-tier consolidation and
#'   cross-tier integration are classified as a hybrid merger.
#' @param mcDelta A list of upstream and downstream cost changes with `up` and `down`
#'   vectors. In fitted simulations, `mcDelta` and counterfactual `costs` use
#'   proportional changes upstream and for Bertrand retailers. Second-score
#'   downstream changes are additive currency per unit. Product summaries
#'   report proportional shocks as percentages and additive shocks in levels.
#' @param subset A logical vector selecting products that remain active in the
#'   post-counterfactual state. It is intersected with the model's existing
#'   active-product mask. Exiting a linked product removes both tiers' prices.
#'   Inactive post-counterfactual products have `NA` prices,
#'   margins, and revenues. Standard and nested Logit report zero shares and
#'   quantities for them; second-score reports `NA` shares and quantities.
#' @param priceStart Optional list of finite `up` and `down` price vectors in
#'   fitted product order, including exited products. Each step uses the supplied
#'   starts for active prices being solved. Fixed prices are unchanged.
#' @param solver Must be `NULL`. The vertical model selects its solver.
#' @param isMax Must be `FALSE`. [checkEquilibrium()] checks first-order conditions only.
#' @param capacitiesPost,bargpowerPost Unsupported non-vertical scenario
#'   arguments that produce a deliberate error instead of being ignored.
#' @param ... Additional arguments passed to the vertical price solver.
#' @return A vertical equilibrium object for one step, or a
#'   `CounterfactualPath` for multiple steps.
#' @seealso [vertical_path_prices()] for tier-specific price trajectories.
#' @examples
#' shares <- c(.15, .20, .12, .18)
#' markup <- 1 / (1 - shares)
#' prices_up <- c(1, 1.2, .9, 1.1) + markup
#' prices_down <- prices_up + c(.5, .6, .4, .55) + markup
#' owners_up <- c("U1", "U2", "U3", "U4")
#' owners_down <- c("D1", "D2", "D3", "D4")
#'
#' fit <- vertical::calibrate(
#'   "logit", conduct = "vertical_bargaining",
#'   prices = prices_down, shares = shares, margins = markup / prices_down,
#'   ownerPre = owners_down, pricesUp = prices_up,
#'   marginsUp = markup / prices_up, ownerPreUp = owners_up,
#'   insideSize = 65, labels = c("one", "two", "three", "four")
#' )
#'
#' result <- vertical::simulate(
#'   fit,
#'   ownerPost = list(
#'     up = c("U1", "U1", "U3", "U4"),
#'     down = c("U1", "U1", "D3", "D4")
#'   )
#' )
#' vertical::merger_type(result)
#' vertical::calcPrices(result, preMerger = FALSE)
#' @export
setMethod("simulate", "VerticalFit",
  function(object, ownerPost = NULL, mcDelta = NULL, subset = NULL,
           priceStart, capacitiesPost = NULL, bargpowerPost = NULL,
           solver = NULL, isMax = FALSE, ...) {
    .vertical_check_solver(solver, isMax)
    dots <- list(...)
    if (!missing(priceStart)) dots["priceStart"] <- list(priceStart)
    if (methods::is(ownerPost, "Counterfactual")) {
      conflicts <- c(
        if (!is.null(mcDelta)) "mcDelta",
        if (!is.null(subset)) "subset",
        if (!is.null(capacitiesPost)) "capacitiesPost",
        if (!is.null(bargpowerPost)) "bargpowerPost"
      )
      if (length(conflicts)) {
        stop("cannot combine a Counterfactual with legacy scenario argument(s): ",
             paste(conflicts, collapse = ", "))
      }
      return(.vertical_run_counterfactual(object, ownerPost, dots))
    }
    if (!is.null(capacitiesPost)) {
      stop("'capacitiesPost' is not supported for vertical bargaining fits.")
    }
    if (!is.null(bargpowerPost)) {
      stop("'bargpowerPost' is not supported for vertical bargaining fits.")
    }
    if (is.null(ownerPost)) stop("'ownerPost' must be supplied for simulate().")
    result <- .vertical_simulate_model(object@model, ownerPost, mcDelta, subset,
                                       dots = dots)
    attr(result, "counterfactual") <- list(
      model_spec = object@spec,
      fields = counterfactual(ownership = ownerPost, costs = mcDelta)
    )
    result <- .vertical_attach_merger_metadata(result)
    result
  }
)
