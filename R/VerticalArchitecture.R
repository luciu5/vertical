#' A fitted vertical structural model
#'
#' `VerticalFit` stores vertical calibration metadata while retaining the
#' legacy vertical S4 equilibrium object in its `model` slot.  Demand systems,
#' ownership primitives, and generic economic methods remain owned by
#' `antitrust`.
#'
#' Baseline prices, costs and margins retain the upstream and downstream
#' tiers of the linked model. Shares, quantities and elasticities describe
#' its downstream market. Read these results directly on the fit. For a
#' post-merger state or a price or welfare change, call simulate() first.
#' @aliases calcPrices,VerticalFit-method calcMargins,VerticalFit-method calcMC,VerticalFit-method calcShares,VerticalFit-method calcQuantities,VerticalFit-method calcRevenues,VerticalFit-method calcProducerSurplus,VerticalFit-method elast,VerticalFit-method diversion,VerticalFit-method calcPriceDelta,VerticalFit-method CV,VerticalFit-method
#' @export
#' @exportClass VerticalFit
setClass(
  "VerticalFit",
  contains = "StructuralFit",
  prototype = prototype(
    spec = list(), parameters = list(), observed = list(), diagnostics = list()
  )
)

.vertical_validate_chain <- function(supply, chain) {
  if (supply == "2nd" && chain != "full")
    stop("second-score auctions require chain_level = 'full'")
}

.vertical_objective <- function(model) {
  value <- attr(model, "vertical_retailer_objective", exact = TRUE)
  if (is.null(value)) "divisional" else value
}

.vertical_consolidated <- function(model) {
  identical(.vertical_objective(model), "consolidated")
}

.vertical_assert_model <- function(model) {
  if (!methods::is(model, "VertBargBertLogit")) {
    stop("vertical model must inherit from 'VertBargBertLogit'")
  }
  .vertical_validate_chain(model@supplyDown, model@chain_level)
  if (.vertical_consolidated(model) && (model@chain_level != "retailer" ||
      model@supplyDown != "bertrand" || !is.null(.vertical_policy_state(model))))
    stop("Consolidated pricing requires ordinary Bertrand with chain_level = 'retailer'.")
  invisible(model)
}

.vertical_active_subset <- function(object, preMerger = TRUE) {
  subset <- object@down@subset
  n_products <- length(object@down@shares)
  if (!is.logical(subset) || length(subset) != n_products ||
      anyNA(subset) || !any(subset)) {
    stop("vertical model contains an invalid active-product subset")
  }
  if (preMerger) {
    previous <- attr(object, "vertical_pre_subset", exact = TRUE)
    if (is.null(previous)) rep(TRUE, n_products) else previous
  } else subset
}

.vertical_conditions <- function(expr) {
  warnings <- character()
  messages <- character()
  value <- withCallingHandlers(
    tryCatch(expr, error = function(e) {
      structure(list(message = conditionMessage(e)), class = "vertical_error")
    }),
    warning = function(w) {
      message_text <- conditionMessage(w)
      warnings <<- c(warnings, message_text)
      if (grepl("'ownerPost' and 'ownerPre' are the same", message_text,
                fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    },
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  list(value = value, warnings = unique(warnings), messages = unique(messages))
}

.vertical_parameters <- function(model) {
  .vertical_assert_model(model)
  pre_costs <- calcMC(model, preMerger = TRUE)
  list(
    down = model@down@slopes,
    bargpowerPre = model@up@bargpowerPre,
    bargpowerPost = model@up@bargpowerPost,
    mcUpPre = pre_costs$up,
    mcDownPre = pre_costs$down
  )
}

.vertical_observed <- function(prices, shares, margins, ownerPre, dots) {
  extras <- dots[intersect(names(dots), c(
    "pricesUp", "marginsUp", "ownerPreUp", "nests", "insideSize",
    "priceOutside", "labels", "supplyDown", "constrain", "chain_level",
    "subset", "normIndex", "priceStartDown", "priceStartUp",
    "control.slopes", "control.equ"
  ))]
  c(list(prices = prices, shares = shares, margins = margins,
         ownerPre = ownerPre), extras)
}

.vertical_validate_nests <- function(nests, n) {
  if (length(nests) != n || !is.atomic(nests) || !is.null(dim(nests)) ||
      anyNA(nests) || any(!nzchar(trimws(as.character(nests)))))
    stop("'nests' must be supplied with one nonmissing nest label per product.")
}

.vertical_calibration_args <- function(spec, prices, shares, margins,
                                       ownerPre, dots) {
  nests <- dots$nests
  if (is.null(nests)) nests <- rep(NA_character_, length(prices))
  supply_down <- if (identical(spec$variant, "auction2nd")) "2nd" else "bertrand"
  if (!is.null(dots$supplyDown)) {
    requested_supply <- match.arg(dots$supplyDown, c("bertrand", "2nd"))
    if (!identical(requested_supply, supply_down)) {
      stop("'supplyDown' conflicts with the selected vertical bargaining variant.")
    }
  }
  if (identical(spec$demand, "logit_nests"))
    .vertical_validate_nests(nests, length(prices))
  if (identical(spec$demand, "logit") && !all(is.na(nests))) {
    stop("'nests' is only supported for nested vertical bargaining calibration.")
  }
  args <- list(
    supplyDown = supply_down,
    sharesDown = shares,
    pricesDown = prices,
    marginsDown = margins,
    ownerPreDown = ownerPre,
    ownerPostDown = ownerPre,
    nests = nests,
    pricesUp = dots$pricesUp,
    marginsUp = dots$marginsUp,
    ownerPreUp = dots$ownerPreUp,
    ownerPostUp = dots$ownerPreUp,
    mcDeltaDown = rep(0, length(prices)),
    mcDeltaUp = rep(0, length(dots$pricesUp)),
    insideSize = if (is.null(dots$insideSize)) NA_real_ else dots$insideSize,
    priceOutside = if (is.null(dots$priceOutside)) 0 else dots$priceOutside
  )
  optional <- c(
    "diversions", "normIndex", "priceStartDown", "priceStartUp",
    "isMax", "constrain", "chain_level", "control.slopes", "control.equ",
    "labels", "sigma", "nest_constraint", "supplier_missing", "retailer_objective"
  )
  unsupported <- setdiff(names(dots), c(optional, "supplyDown", "nests",
    "pricesUp", "marginsUp", "ownerPreUp", "insideSize", "priceOutside"))
  if (length(unsupported))
    stop("Unknown vertical calibration argument(s): ", paste(unsupported, collapse = ", "))
  c(args, dots[intersect(names(dots), optional)])
}

#' Calibrate a vertical bargaining model
#'
#' @param demand A demand-system name, a `vertical_model_spec` or a [supply_chain()] graph.
#' @param conduct The vertical conduct name; omitted when `demand` is a model
#'   specification. For a graph, pass the observations table here or as
#'   `observations` in `...`. See [network_bargaining].
#' @param prices,shares,margins Observed retail prices, unit shares (win probabilities
#'   for second-score auctions) and proportional retail margins net of
#'   wholesale purchases. Divide supplier margins by wholesale prices.
#'   Use the same product order at both tiers and the same owner ID across
#'   tiers only for common control.
#' @param ownerPre Pre-counterfactual downstream ownership.
#' @param quantities Must be `NULL`. Vertical calibration uses shares.
#' @param variant The vertical model variant, either `"standard"` or
#'   `"auction2nd"`. Second-score auctions require `chain_level = "full"`.
#' @inheritParams vertical.barg
#' @param ... Upstream observations and model options passed to
#'   [vertical.barg()]. `pricesUp`, `marginsUp`, and `ownerPreUp` are required.
#'   Use unique names. Unknown options and empirical `diversions` are rejected.
#'   For nested Logit pass `nests`. See [vertical.barg()] for
#'   identification requirements. Read the fitted scales from
#'   `fit@parameters$down$sigma` and the mode from `fit@diagnostics$nesting`.
#'   When estimating scales, `fit@diagnostics$nesting_identification` reports
#'   the initial scales and the singular values and condition number of the
#'   fitted retail markup Jacobian in log inverse price sensitivity and log
#'   scales. Larger condition numbers suggest weaker separation of parameters.
#'   `summary(fit)$diagnostics$bargaining` gives the original pool,
#'   negotiated status, informative equations, support, fitted retailer weight
#'   and binding limit for each product. Internal links have no bargaining
#'   equation. A binding weight remains a valid constrained estimate.
#'   Observed and recovered margins are in currency units. Supplier and
#'   retailer gains use the calibration inputs per lost unit. The residual
#'   subtracts retailer gain times (1 - weight) / weight from supplier gain.
#'   Compare this discrepancy with the separate equilibrium check at fitted costs.
#'   With missing negotiated margins, `fit@diagnostics$sparse` records
#'   observed and fitted unit markups, scaled residuals, Jacobian rank and
#'   conditioning, and binding bounds. Local identification does not imply
#'   global uniqueness. Equilibrium checks assess a separate property.
#' @return A graph returns a `SupplyChainFit`. Other models return a
#'   `VerticalFit` retaining the selected model, observed inputs,
#'   calibrated parameters and equilibrium model. Baseline readers such as
#'   [calcMC()] return results directly from the fit. For a merger or policy
#'   scenario, pass the fit to [antitrust::simulate()].
#' @seealso The linked-market task in
#'   `vignette("linked-supply-chain-merger", package = "vertical")`; the
#'   repository README links its source when rendered guides are not installed.
#' @examples
#' shares <- c(.15, .20)
#' markup <- 1 / (1 - shares)
#' wholesale <- c(1, 1.2) + markup
#' retail <- wholesale + c(.5, .6) + markup
#' fit <- calibrate("logit", prices = retail, shares = shares,
#'   margins = markup / retail, ownerPre = c("D1", "D2"),
#'   pricesUp = wholesale, marginsUp = markup / wholesale,
#'   ownerPreUp = c("U1", "U2"), insideSize = 35)
#' calcMC(fit)
#' @export
calibrate <- function(demand, conduct = NULL, prices, shares = NULL,
                      margins = NULL, ownerPre, quantities = NULL,
                      variant = "standard", ..., sigma = NULL,
                      nest_constraint = TRUE, supplier_missing = c("error", "identify"),
                      retailer_objective = c("divisional", "consolidated")) {
  if (inherits(demand, "SupplyChainDAG")) {
    if (!missing(prices) || !missing(shares) || !missing(margins) ||
        !missing(ownerPre) || !missing(quantities))
      stop("Supply network prices and ownership on the graph and margins and shares in observations")
    args <- list(...)
    if (!missing(conduct)) {
      if ("observations" %in% names(args)) stop("Supply observations once")
      args$observations <- conduct
    }
    if (!missing(variant)) {
      if (!isTRUE(demand$estimate)) stop("Bargaining variants require estimate = TRUE")
      if (!is.null(demand$variant) && !identical(variant, demand$variant))
        stop("Variant conflicts with the network specification")
      demand$variant <- variant
    }
    if (!missing(sigma)) args$sigma <- sigma
    if (!missing(nest_constraint)) args$nest_constraint <- nest_constraint
    if (!missing(supplier_missing)) args$supplier_missing <- match.arg(supplier_missing)
    if (!missing(retailer_objective)) args$retailer_objective <- match.arg(retailer_objective)
    return(do.call(calibrate_model, c(list(spec = demand), args)))
  }
  dots <- list(...)
  if (!is.null(quantities)) stop("Vertical calibration uses 'shares', not 'quantities'.")
  if (length(dots) && (is.null(names(dots)) || any(!nzchar(names(dots))) ||
                       anyDuplicated(names(dots))))
    stop("Supply unique, nonempty names for vertical calibration options.")
  if (!missing(retailer_objective)) dots$retailer_objective <- match.arg(retailer_objective)
  if (!missing(supplier_missing)) dots$supplier_missing <- match.arg(supplier_missing)
  if (!missing(sigma)) dots["sigma"] <- list(sigma)
  if (!missing(nest_constraint)) dots$nest_constraint <- nest_constraint
  if (inherits(demand, "vertical_model_spec")) {
    if (!is.null(conduct)) {
      stop("'conduct' must be omitted when 'demand' is a model specification")
    }
    spec <- demand
  } else {
    if (is.null(conduct)) conduct <- "vertical_bargaining"
    spec <- model_spec(demand, conduct, variant)
  }
  entry <- .vertical_registry[[spec$id]]
  if (is.null(entry)) stop("unsupported vertical model specification '", spec$id, "'")
  if (!isTRUE(entry$calibrate)) stop("calibration is not supported for '", spec$id, "'")
  if (is.null(shares) || is.null(margins)) {
    stop("'shares' and 'margins' must be supplied for vertical bargaining calibration.")
  }
  required_up <- c("pricesUp", "marginsUp", "ownerPreUp")
  missing_up <- required_up[vapply(required_up, function(x) is.null(dots[[x]]), logical(1))]
  if (length(missing_up)) {
    stop("'", missing_up[[1L]], "' must be supplied for vertical bargaining calibration.")
  }
  forbidden <- intersect(names(dots), c(
    "ownerPost", "mcDelta", "subset", "pricePost", "mcPre", "mcPost",
    "ownerPostUp", "ownerPostDown", "mcDeltaUp", "mcDeltaDown",
    "bargpowerPost", "capacitiesPost"
  ))
  if (length(forbidden)) {
    stop("'", forbidden[[1L]], "' is a vertical simulation scenario; supply it to simulate().")
  }

  args <- .vertical_calibration_args(spec, prices, shares, margins, ownerPre, dots)
  captured <- .vertical_conditions(do.call(.network_kernel, args))
  if (inherits(captured$value, "vertical_error")) stop(captured$value$message)
  model <- captured$value

  ## Cost-state initialization belongs to the fit lifecycle, after the shared
  ## two-tier solver has completed its calibration and equilibrium solve.
  ## In particular, this preserves the historical second-score calibration.
  model@up <- antitrust::initialize_cost_state(model@up)
  model@down <- antitrust::initialize_cost_state(model@down)
  attr(model, "vertical_cost_state_initialized") <- TRUE

  bargaining <- attr(model, "vertical_bargaining", exact = TRUE)
  bargaining$fitted_up <- model@up@pricePre - model@up@mcPre
  bargaining$fitted_down <- model@down@pricePre - model@up@pricePre - model@down@mcPre
  calibration_args <- c(
    list(
      demand = spec$demand, conduct = spec$conduct, prices = prices,
      shares = shares, margins = margins, ownerPre = ownerPre,
      variant = spec$variant
    ), dots
  )
  new(
    "VerticalFit",
    spec = spec,
    model = model,
    parameters = .vertical_parameters(model),
    observed = .vertical_observed(prices, shares, margins, ownerPre, dots),
    diagnostics = list(
      status = "completed", source = "calibrated", route = "vertical",
      retailer_objective = if (model@chain_level == "retailer") .vertical_objective(model),
      bargaining = bargaining,
      sparse = attr(model, "vertical_sparse", exact = TRUE),
      nesting = attr(model@down, "vertical_nesting")$mode,
      nesting_identification = attr(model@down, "vertical_identification"),
      model_class = class(model)[[1L]], calibration_args = calibration_args,
      calibration_call = match.call(), warnings = captured$warnings,
      messages = captured$messages
    )
  )
}

#' Specify a vertical model from supplied structural parameters
#'
#' The registered vertical entries intentionally have `specify = FALSE`.
#' @param ... Arguments for a supplied-parameter specification.
#' @return Signals an error because supplied-parameter specification is
#'   unavailable. Use [calibrate()] with observed prices, shares and margins.
#' @seealso [supportedModels()]
#' @export
specify <- function(...) {
  stop("specify() is not supported for registered vertical bargaining models.")
}

#' Update a vertical calibration
#'
#' @param object A `VerticalFit` returned by [calibrate()].
#' @param ... Named observed-data or calibration-option replacements.
#' @param evaluate If `FALSE`, return the unevaluated calibration call.
#' @return A recalibrated `VerticalFit`, or a call when `evaluate = FALSE`.
#' @export
update.VerticalFit <- function(object, ..., evaluate = TRUE) {
  if (!methods::is(object, "VerticalFit")) {
    stop("'object' must be a VerticalFit returned by calibrate().")
  }
  call_args <- object@diagnostics$calibration_args
  if (!is.list(call_args) || is.null(names(call_args))) {
    stop("this fit does not retain a calibration call; update() requires a fit created by calibrate()")
  }
  changes <- list(...)
  if (length(changes)) {
    if (is.null(names(changes)) || any(!nzchar(names(changes)))) {
      stop("update() arguments must be named calibration arguments")
    }
    specification_changes <- intersect(
      names(changes), c("demand", "conduct", "variant")
    )
    if (length(specification_changes)) {
      stop("update() reruns the same demand, conduct, and variant calibration; vertical respecification is not supported")
    }
    if (anyDuplicated(names(changes))) stop("update() requires unique argument names")
    call_args[names(changes)] <- changes
  }
  if (!isTRUE(evaluate)) {
    return(as.call(c(list(quote(vertical::calibrate)), call_args)))
  }
  do.call(calibrate, call_args)
}

#' Display a vertical fit through its legacy economic model
#' @param object A `VerticalFit`.
#' @return The fit, invisibly. Displays its underlying model's market summary.
#' @export
setMethod("show", "VerticalFit", function(object) {
  show(object@model)
  invisible(object)
})

#' Summarize a vertical fit without recomputing equilibrium state
#' @param object A `VerticalFit`.
#' @param ... Reserved for summary-method compatibility.
#' @return A list containing the model specification, economic model class,
#'   and diagnostics.
#' @export
setMethod("summary", "VerticalFit", function(object, ...) {
  list(
    spec = object@spec,
    model_class = class(object@model)[[1L]],
    diagnostics = object@diagnostics
  )
})

#' Calculate diagnostics for a vertical fit
#' @param object A `VerticalFit`.
#' @param ... Arguments passed to the vertical model's diagnostics method.
#' @return For an ordinary fit, a data frame with one row per product and
#'   percentage discrepancies for tier prices, tier margins, downstream
#'   shares and market elasticity. An unavailable observed target gives
#'   a missing discrepancy. For a policy fit, returns the tier and solver
#'   lists documented by [vertical_policy_diagnostics()].
#' @export
setMethod("calcDiagnostics", "VerticalFit", function(object, ...) {
  calcDiagnostics(object@model, ...)
})

.vertical_baseline_reader <- function(reader) {
  force(reader)
  function(object, preMerger = TRUE, ...) {
    if (!identical(preMerger, TRUE)) {
      stop("VerticalFit represents a baseline. Use simulate(fit, counterfactual(...)) to inspect a merger or policy scenario.", call. = FALSE)
    }
    reader(object@model, preMerger = TRUE, ...)
  }
}
setMethod("calcPrices", "VerticalFit", .vertical_baseline_reader(calcPrices))
setMethod("calcMargins", "VerticalFit", .vertical_baseline_reader(calcMargins))
setMethod("calcMC", "VerticalFit", .vertical_baseline_reader(calcMC))
setMethod("calcShares", "VerticalFit", .vertical_baseline_reader(calcShares))
setMethod("calcQuantities", "VerticalFit", .vertical_baseline_reader(calcQuantities))
setMethod("calcRevenues", "VerticalFit", .vertical_baseline_reader(calcRevenues))
setMethod("calcProducerSurplus", "VerticalFit", .vertical_baseline_reader(calcProducerSurplus))
setMethod("elast", "VerticalFit", .vertical_baseline_reader(elast))
setMethod("diversion", "VerticalFit", .vertical_baseline_reader(diversion))

.vertical_needs_scenario <- function(object, ...) {
  stop("VerticalFit represents a baseline. Use simulate(fit, counterfactual(...)) to inspect a merger or policy scenario.", call. = FALSE)
}
setMethod("calcPriceDelta", "VerticalFit", .vertical_needs_scenario)
setMethod("CV", "VerticalFit", .vertical_needs_scenario)
