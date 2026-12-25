# Compile a validated one-input-per-product market into negotiation order.
# Product rows need not be ordered by market or by the edge they belong to.
.network_estimate <- function(chain, obs, constrain, options = list()) {
  e <- chain$edges
  p <- chain$products
  up <- match(e$input, p$id)
  down <- match(e$output, p$id)
  market <- match(p$market[down[1L]], chain$markets$id)
  if ("normIndex" %in% names(options) &&
      !isTRUE(is.na(options$normIndex) == chain$markets$outside[market]))
    stop("normIndex must be missing (NA) exactly when the market has an outside option")
  nests <- obs[["nests"]]
  if (!is.null(nests)) .vertical_validate_nests(nests, nrow(e))
  product_nests <- p$nest[down]
  if (any(!is.na(product_nests))) {
    if (!is.null(nests) && any(as.character(nests) != product_nests))
      stop("Product nest and observed nests disagree")
    nests <- product_nests
  }
  demand <- chain$markets$demand[market]
  if (is.na(demand)) demand <- if (is.null(nests)) "logit" else "logit_nests"
  if (demand == "logit_nests" && is.null(nests))
    stop("Nested demand requires a nest label for each product")
  if (demand == "logit" && !is.null(nests))
    stop("Observed nests conflict with logit market demand")

  supply <- chain$markets$supply[market]
  variant <- options$variant
  if (is.null(variant)) variant <- if (supply %in% "auction2nd") "auction2nd" else "standard"
  spec <- model_spec(demand, variant = variant)
  if (!is.na(supply) && (supply == "auction2nd") != (spec$variant == "auction2nd"))
    stop("Market supply and calibration variant disagree")

  if (any(!is.na(p$sigma[down]))) {
    if (!is.null(options$sigma)) stop("Supply sigma on products or in calibration, only once")
    first <- !duplicated(nests)
    options$sigma <- stats::setNames(p$sigma[down][first], as.character(nests[first]))
  }
  options$variant <- NULL
  args <- list(
    supplyDown = if (spec$variant == "auction2nd") "2nd" else "bertrand",
    sharesDown = obs$shares, pricesDown = p$price[down], marginsDown = obs$margins,
    ownerPreDown = p$owner[down], ownerPostDown = p$owner[down],
    pricesUp = e$price, marginsUp = obs$marginsUp,
    ownerPreUp = p$owner[up], ownerPostUp = p$owner[up],
    # An explicit outside option can have a very small positive share.
    .shareInside = sum(obs$shares),
    insideSize = chain$markets$size[market] * sum(obs$shares),
    labels = e$id, constrain = constrain
  )
  if (!is.null(nests)) args$nests <- nests
  model <- do.call(.network_kernel, c(args, options))
  # Initialize additive auction shocks only after solving baseline payments.
  model@up <- antitrust::initialize_cost_state(model@up)
  model@down <- antitrust::initialize_cost_state(model@down)
  attr(model, "vertical_cost_state_initialized") <- TRUE
  model
}

# The linked two-tier equations apply to both historical vector inputs and
# edge-indexed networks. Neither entry point needs a fit from the other.
.network_kernel <- function(
    supplyDown = c("bertrand", "2nd"),
    sharesDown, pricesDown, marginsDown,
    ownerPreDown, ownerPostDown,
    nests = rep(NA, length(pricesDown)),
    diversions = NULL,
    mcDeltaDown = rep(0, length(pricesDown)),
    pricesUp, marginsUp,
    ownerPreUp, ownerPostUp,
    mcDeltaUp = rep(0, length(pricesUp)),
    normIndex = ifelse(.shareInside == 1, 1, NA),
    subset = rep(TRUE, length(pricesDown)),
    insideSize = NA_real_, priceOutside = 0,
    priceStartDown = pricesDown, priceStartUp = pricesUp,
    isMax = FALSE,
    constrain = c("global", "pair", "wholesaler", "retailer"),
    chain_level = c("full", "wholesaler", "retailer"),
    control.slopes, control.equ,
    labels = paste0("Prod", 1:length(pricesUp)), ...,
    sigma = NULL, nest_constraint = TRUE, supplier_missing = c("error", "identify"),
    retailer_objective = c("divisional", "consolidated"),
    .shareInside = ifelse(isTRUE(all.equal(sum(sharesDown), 1,
      check.names = FALSE)), 1, sum(sharesDown))
) {
  if (...length()) stop("Unsupported two-tier argument(s): ", paste(...names(), collapse = ", "))
  trapWarning <- function(expr) {
    withCallingHandlers(
      expr,
      warning = function(w) {
        if (grepl("'ownerPost' and 'ownerPre' are the same",
          conditionMessage(w), perl = TRUE)) {
          invokeRestart("muffleWarning")
        }
      }
    )
  }

  if (!missing(diversions)) stop("Empirical 'diversions' are unsupported. Vertical models derive link losses from demand.")
  .vertical_check_solver(NULL, isMax)
  supplyDown <- match.arg(supplyDown)
  constrain <- match.arg(constrain)
  chain_level <- match.arg(chain_level)
  supplier_missing <- match.arg(supplier_missing)
  retailer_objective <- match.arg(retailer_objective)
  if (retailer_objective == "consolidated" &&
      (chain_level != "retailer" || supplyDown != "bertrand"))
    stop("Consolidated pricing requires ordinary Bertrand with chain_level = 'retailer'.")
  .vertical_validate_chain(supplyDown, chain_level)

  classification <- .vertical_classify_ownership(
    owner_pre_up = ownerPreUp, owner_post_up = ownerPostUp,
    owner_pre_down = ownerPreDown, owner_post_down = ownerPostDown
  )
  isHorizontal <- classification$horizontal
  isUpstream <- classification$upstream_horizontal

  if (retailer_objective == "consolidated" &&
      any(ownerPreUp == ownerPreDown & !is.na(marginsUp) & marginsUp != 0))
    stop("Consolidated pricing requires baseline internal transfers at physical cost. ",
         "Use NA for their supplier margins only if this assumption holds.")
  if (supplyDown == "2nd") marginsDown <- marginsDown * pricesDown

  if (!missing(nests) && !is.null(nests) && !all(is.na(nests)))
    .vertical_validate_nests(nests, length(pricesDown))
  if (missing(nests) || is.null(nests) || all(is.na(nests))) {
    if (!is.null(sigma) || !missing(nest_constraint))
      stop("Nesting arguments require nested Bertrand demand.")
    if (supplyDown == "bertrand") {
      downClass <- "Logit"
      resclass <- "VertBargBertLogit"
    } else {
      downClass <- "Auction2ndLogit"
      resclass <- "VertBarg2ndLogit"
    }
  } else {
    nests <- factor(nests, levels = unique(nests))
    if (supplyDown == "bertrand") {
      resclass <- "VertBargBertLogitNests"
      downClass <- "LogitNests"
    } else {
      stop("Vertical Supply Chain with Nested Logit and 2nd score auction has not yet been implemented.")
    }
  }

  diversions <- tcrossprod(1 / (1 - sharesDown), sharesDown)
  diag(diversions) <- -1

  trapWarning(up <- new(
    "Bargaining", prices = pricesUp, shares = sharesDown,
    subset = subset, margins = marginsUp,
    ownerPre = ownerPreUp, ownerPost = ownerPostUp,
    mcDelta = mcDeltaUp, priceStart = priceStartUp, labels = labels
  ))

  if (any(is.na(nests))) {
    trapWarning(down <- new(
      downClass, prices = pricesDown, shares = sharesDown,
      margins = marginsDown, normIndex = normIndex,
      ownerPre = ownerPreDown, ownerPost = ownerPostDown,
      insideSize = insideSize, mcDelta = mcDeltaDown,
      subset = subset, diversion = diversions,
      weights = rep(1, length(sharesDown)), priceOutside = priceOutside,
      priceStart = priceStartDown,
      shareInside = .shareInside,
      labels = labels
    ))
  } else {
    trapWarning(down <- new(
      downClass, prices = pricesDown, shares = sharesDown,
      margins = marginsDown, normIndex = normIndex,
      ownerPre = ownerPreDown, ownerPost = ownerPostDown,
      insideSize = insideSize, mcDelta = mcDeltaDown,
      nests = nests, constraint = TRUE, subset = subset,
      weights = rep(1, length(sharesDown)),
      shareInside = .shareInside,
      priceOutside = priceOutside, priceStart = priceStartDown,
      labels = labels
    ))
  }

  if (methods::is(down, "LogitNests")) {
    spec <- .vertical_nesting(nests, sigma, nest_constraint)
    attr(down, "vertical_nesting") <- spec
    down@constraint <- if (spec$mode == "supplied")
      length(unique(spec$scales[spec$multiple])) == 1L else nest_constraint
  }
  if (!missing(control.slopes)) down@control.slopes <- control.slopes
  if (!missing(control.equ)) down@control.equ <- control.equ

  result <- new(
    resclass, up = up, down = down, constrain = constrain,
    chain_level = chain_level, supplyDown = supplyDown,
    isHorizontal = isHorizontal, isUpstream = isUpstream
  )

  attr(result, "vertical_retailer_objective") <- retailer_objective
  attr(result, "vertical_supplier_missing") <- supplier_missing
  unchanged <- identical(ownerPreUp, ownerPostUp) &&
    identical(ownerPreDown, ownerPostDown) && all(subset) &&
    all(mcDeltaUp == 0) && all(mcDeltaDown == 0)
  .vertical_initialize_equilibrium(calcSlopes(result), unchanged)
}

.vertical_initialize_equilibrium <- function(result, unchanged) {
  # Infer both physical costs once, before initializing antitrust cost state.
  costs <- calcMC(result, TRUE)
  result@down@mcPre <- costs$down
  result@up@mcPre <- costs$up
  result@down@mcPost <- costs$down * (1 + result@down@mcDelta)
  result@up@mcPost <- costs$up * (1 + result@up@mcDelta)
  pre <- calcPrices(result, TRUE)
  .vertical_verify_sparse(result, pre, costs)
  result@down@pricePre <- pre$down
  result@up@pricePre <- pre$up

  # Auctions can change outside-price normalization. Partial Bertrand
  # objectives can change their markup convention, so verify before reuse.
  reuse <- unchanged && result@supplyDown == "bertrand"
  if (reuse && result@chain_level != "full") {
    result@down@pricePost <- pre$down
    result@up@pricePost <- pre$up
    m <- calcMargins(result, FALSE, level = TRUE)
    gap <- if (result@chain_level == "retailer")
      pre$down - pre$up - costs$down - m$down else pre$up - costs$up - m$up
    tol <- .vertical_solver_controls(result@down@control.equ)$tolerance
    reuse <- isTRUE(max(abs(gap)) <= tol)
  }
  post <- if (reuse) pre else calcPrices(result, FALSE)
  result@down@pricePost <- post$down
  result@up@pricePost <- post$up
  .vertical_report_transfers(result)
}
