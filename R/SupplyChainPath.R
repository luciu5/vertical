# A specification contains starting prices. A fit retains the solved state.
# Each step has its own before/after pair, including the active graph.
setClass("SupplyChainPath", contains = "CounterfactualPath")
setClass("SupplyChainFit", contains = "StructuralFit")
setClass("SupplyChainResult", slots = c(pre = "list", post = "list",
                                                fit = "SupplyChainFit", step = "CounterfactualStep"))

.sc_rebuild <- function(x) {
  if (isTRUE(x$linked_only))
    stop("Use the fitted network to preserve its demand, tier and policy equations")
  .sc_graph_build(x$markets, x$products, x$categories, x$edges, previous = x)
}

specify_model.SupplyChainDAG <- function(spec, ...) {
  if (isTRUE(spec$estimate)) stop("Use calibrate_model() with observations first")
  baseline <- .sc_solve(.sc_rebuild(spec), ...)
  new("SupplyChainFit", spec = list(id = "supply_chain"), model = baseline,
      parameters = list(control = list(...)), diagnostics = baseline$diagnostics)
}

# With fixed observed quotes, flows and quantity derivatives are invariant to
# physical marginal costs. Each observed owner FOC is linear in those costs.
calibrate_model.SupplyChainDAG <- function(spec, observations = NULL, ...,
                                           recover = NULL, constrain = "global") {
  if (isTRUE(spec$estimate)) {
    if (!is.null(recover)) stop("Cost selection is only available for posted prices")
    chain <- supply_chain(spec$markets, spec$products, spec$categories, spec$edges,
                          estimate = TRUE)
    if (!is.null(spec$variant))
      return(.sc_calibrate_bargaining(chain, observations, constrain, variant = spec$variant, ...))
    return(.sc_calibrate_bargaining(chain, observations, constrain, ...))
  }
  if (!missing(constrain)) stop("Pooling requires bargaining calibration")
  # Preserve positional cost selection for posted-price networks.
  if (is.character(observations) && is.null(recover)) recover <- observations
  else if (!is.null(observations)) stop("Build the bargaining network with estimate = TRUE")
  chain <- .sc_rebuild(spec)
  if (any(chain$edges$conduct == "bargain" & chain$edges$id %in% chain$used))
    stop("Bargaining calibration requires estimate = TRUE and observations")
  p <- chain$products
  idx <- .sc_ids(recover, p$id, "recover")
  game <- .sc_game(chain, screen = TRUE)
  if (any(idx %in% game$auction))
    stop("Supply physical costs for auction products. Winning probabilities depend on those costs.")
  trial <- game$evaluate()
  exposure <- t(trial$dq[idx, , drop = FALSE]) *
    outer(game$owner, p$owner[idx], "==")
  if (nrow(exposure) < ncol(exposure) || qr(exposure)$rank < ncol(exposure))
    stop("Unidentified costs for requested products")
  correction <- qr.solve(exposure, trial$gradient)
  chain$products$cost[idx] <- p$cost[idx] + correction
  if (any(chain$products$cost < -1e-9)) stop("Negative implied physical cost")
  chain$products$cost <- pmax(0, chain$products$cost)
  if (max(abs(.sc_evaluate(chain)$residual)) > 1e-7)
    stop("Observed prices inconsistent with the requested cost inversion")
  fit <- specify_model(chain, ...)
  if (!isTRUE(all.equal(trial$prices, fit@model$prices, tolerance = 1e-6)))
    stop("Solver did not recover observed prices")
  fit@observed <- list(prices = trial$prices, recover = recover)
  fit
}

.sc_ids <- function(ids, available, what) {
  if (!is.character(ids) || !length(ids) || anyNA(ids) || any(!nzchar(ids)) ||
      anyDuplicated(ids) || !all(ids %in% available))
    stop("Expected unique known IDs for ", what)
  match(ids, available)
}

chain_state <- function(object, pre = FALSE) {
  if (is(object, "CounterfactualPath"))
    object <- if (pre) object@diagnostics$fit else antitrust::final_result(object)
  if (is(object, "SupplyChainFit")) return(object@model)
  if (!is(object, "SupplyChainResult")) stop("Expected a supply-chain fit, result or path")
  if (pre) object@pre else object@post
}

# Extend the CounterfactualStep payload locally without changing other models.
chain_change <- function(connect = NULL, disconnect = NULL, restore = NULL,
                         add_markets = NULL, add_products = NULL, add_categories = NULL,
                         drop_categories = NULL, valuation = NULL, label = NULL) {
  changes <- Filter(Negate(is.null), list(connect = connect, disconnect = disconnect,
    restore = restore, add_markets = add_markets, add_products = add_products,
    add_categories = add_categories, drop_categories = drop_categories,
    valuation = valuation))
  if (!length(changes)) stop("Supply a network edit")
  cf <- counterfactual(label = label)
  cf@steps[[1L]]@changes <- changes
  cf
}

.sc_validate_changes <- function(counterfactual, policy = NULL) {
  if (!is(counterfactual, "Counterfactual")) stop("Expected a Counterfactual")
  # A resumed proposal may address a product added after the originating fit.
  # Resolve IDs against the actual previous state at application time.
  allowed <- c("ownership", "costs", "tariff", "exit", "connect", "disconnect",
               "restore", "add_markets", "add_products", "add_categories",
               "drop_categories", "valuation")
  if (!is.null(policy)) allowed <- c(allowed, "quota")
  for (step in counterfactual@steps) {
    bad <- setdiff(names(step@changes), allowed)
    if (length(bad)) stop("Unsupported supply-chain fields: ", paste(bad, collapse = ", "))
  }
  invisible(counterfactual)
}

setMethod("validate_counterfactual", "SupplyChainFit", function(object, counterfactual) {
  .sc_validate_changes(counterfactual, object@model$policy)
})

.sc_apply <- function(chain, changes, preview = FALSE, layout = NULL) {
  original <- chain
  p <- chain$products
  e <- chain$edges
  if (!is.null(changes$ownership)) p <- .network_owner_change(p, changes$ownership)
  for (field in intersect(c("costs", "exit"), names(changes))) {
    value <- changes[[field]]
    ids <- if (field == "exit") value else names(value)
    i <- .sc_ids(ids, p$id, field)
    if (!all(chain$products$active[i])) stop("Inactive product in ", field)
    if (field == "costs") {
      m <- chain$markets
      additive <- !is.na(p$delta[i]) & p$market[i] %in% m$id[m$supply %in% "auction2nd"]
      if (!is.numeric(value) || any(!is.finite(value)) || any(value[!additive] < -1))
        stop("Invalid proportional cost change")
      p$cost[i] <- ifelse(additive, p$cost[i] + value, p$cost[i] * (1 + value))
    } else p$active[i] <- FALSE
  }
  # A fitted network already has validated endpoints and contracts. Reuse
  # their indices only for shocks to numerical primitives. Non-live edges
  # go through the full validator, as they are absent from the pricing game.
  if (!preview && !is.null(layout) && length(changes) &&
      all(names(changes) %in% c("costs", "tariff")) &&
      all(names(changes$tariff) %in% chain$used)) {
    if (any(!is.finite(p$cost))) stop("Invalid product cost")
    if (!is.null(changes$tariff)) {
      t <- changes$tariff
      i <- .sc_ids(names(t), e$id, "tariff")
      if (!is.numeric(t)) stop("Tariffs must be numeric")
      e$tariff[i] <- t
      if (any(!is.finite(t) | t < 0 | t >= 1) ||
          any(!is.finite(.sc_graph_price(e))))
        stop("Invalid edge price, tariff or duty")
    }
    chain$products <- p
    chain$edges <- e
    attr(chain, "pricing_layout") <- layout
    return(chain)
  }
  # Transfers are not inferred from an accounting identity. Moving a link
  # inside the firm needs an explicit valuation. Preserve external controls
  # for subsequent separation, including shared quotes.
  history <- chain$external
  internal <- p$owner[match(e$input,p$id)] == p$owner[match(e$output,p$id)]
  values <- changes$valuation
  if (!is.null(values)) {
    i <- .sc_ids(names(values), e$id, "valuation")
    if (!is.numeric(values) || !all(internal[i])) stop("Valuations require internal links")
    for (k in i) {
      if (e$conduct[k] != "internal") {
        if (!e$conduct[k] %in% c("posted", "bargain")) stop("Only posted or negotiated links can be integrated")
        history[[e$id[k]]] <- e[k, c("control", "price", "conduct")]
        e$conduct[k] <- "internal"
        e$control[k] <- paste0("internal:", e$id[k])
      }
    }
    e$price[i] <- values
  }
  for (k in which(!internal & e$conduct == "internal")) {
    old <- history[[e$id[k]]]
    if (is.null(old)) next  # Validated against live links after network edits.
    j <- match(old$control, e$control)
    e$price[k] <- if (is.na(j)) old$price else e$price[j]
    e$control[k] <- old$control
    e$conduct[k] <- old$conduct
    history[[e$id[k]]] <- NULL
  }
  chain$products <- p
  chain$edges <- e
  edit <- changes[intersect(names(changes), names(formals(.sc_edit))[-1L])]
  next_chain <- do.call(.sc_edit, c(list(chain, reference_chain = original,
                                         check_contracts = !preview), edit))
  if (!is.null(changes$tariff)) {
    t <- changes$tariff
    i <- .sc_ids(names(t), next_chain$edges$id, "tariff")
    if (!is.numeric(t)) stop("Tariffs must be numeric")
    next_chain$edges$tariff[i] <- t
    next_chain <- .sc_edit(next_chain, check_contracts = !preview)
  }
  next_chain$external <- history[intersect(names(history), next_chain$edges$id)]
  next_chain
}

setMethod("simulate_steps", "SupplyChainFit", function(object, last_result, steps, ...) {
  validate_counterfactual(object, new("Counterfactual", steps = steps))
  state <- chain_state(last_result)
  results <- vector("list", length(steps))
  for (i in seq_along(steps)) {
    step <- steps[[i]]
    post <- tryCatch({
      if (!is.null(state$kernel)) {
        .network_step(state, step@changes, list(...), object@parameters$control)
      } else {
        chain <- .sc_apply(state$chain, step@changes, layout = state$layout)
        starts <- state$starts
        if (!is.null(step@changes$drop_categories) && !is.null(starts)) {
          # A deleted control ID can be reassigned to an entirely new
          # contract later. Only disconnected contracts remain restorable.
          old <- state$chain$edges
          history <- state$chain$external
          controls <- old$control
          if (length(history)) {
            # An internal edge's saved external quote can still have
            # other customers, including other internalized edges.
            controls[match(names(history), old$id)] <-
              vapply(history, function(edge) edge$control, character(1))
          }
          gone <- !old$id %in% chain$edges$id
          retired <- c(paste0("posted:", setdiff(controls[gone], controls[!gone])),
                       paste0("bargain:", old$id[gone]))
          keep <- !names(starts$initial) %in% retired
          starts <- lapply(starts, \(v) v[keep])
        }
        do.call(.sc_solve, c(list(chain, .starts = starts), object@parameters$control))
      }
    }, error = function(err) {
      stop("Supply-chain step ", i, " ", attr(step, "label"), ": ",
           conditionMessage(err), call. = FALSE)
    })
    results[[i]] <- new("SupplyChainResult", pre = state, post = post, fit = object, step = step)
    state <- post
  }
  list(results = results)
})

setMethod("simulate", "SupplyChainFit", function(object, ownerPost, ...) {
  if (is.list(ownerPost) && !is.null(object@model$kernel))
    ownerPost <- counterfactual(ownership = ownerPost)
  if (length(list(...)) && is.null(object@model$kernel)) stop("Supply a single counterfactual proposal")
  validate_counterfactual(object, ownerPost)
  solved <- simulate_steps(object, object, ownerPost@steps, ...)
  if (length(solved$results) == 1L) return(solved$results[[1L]])
  new("SupplyChainPath", initial = object, steps = ownerPost@steps,
      results = solved$results, diagnostics = list(fit = object))
})

setMethod("simulate", "SupplyChainResult", function(object, ownerPost, ...) {
  path <- new("SupplyChainPath", initial = object@fit, steps = list(object@step),
              results = list(object), diagnostics = list(fit = object@fit))
  simulate(path, ownerPost, ...)
})

setMethod("comparison_data", "SupplyChainResult", function(object, request) {
  if (!is.null(object@post$kernel)) {
    result <- comparison_data(object@post$kernel, request)
    if (!is.null(result$welfare))
      result$initial_welfare <- sum(object@post$surplus) - sum(object@fit@model$surplus)
    return(result)
  }
  # The final basket excludes intermediate transfers. Profits and duties
  # for the whole network are available separately from chain_state().
  state <- function(z) {
    p <- z$chain$products
    f <- which(!is.na(p$delta))
    antitrust::comparison_state(p$id[f], p$price[f], z$final[f],
      profit = z$product_profits[f], market = p$market[f],
      active = p$id[f] %in% z$chain$live)
  }
  markets <- union(names(object@pre$surplus), names(object@post$surplus))
  welfare <- if (length(markets) == 1L)
    sum(object@post$surplus) - sum(object@pre$surplus)
  initial <- object@fit@model$surplus
  initial_welfare <- if (length(union(names(initial), names(object@post$surplus))) == 1L)
    sum(object@post$surplus) - sum(initial)
  list(pre = state(object@pre), post = state(object@post), welfare = welfare,
       initial_welfare = initial_welfare)
})

setMethod("show", "SupplyChainFit", function(object) {
  cat("SupplyChainFit with", length(object@model$chain$live), "live products and",
      length(object@model$chain$used), "active input links\n")
})
setMethod("show", "SupplyChainResult", function(object) {
  cat("SupplyChainResult prices\n")
  print(object@post$prices)
})
