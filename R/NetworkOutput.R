# Report the retained two-tier equilibrium. General networks need not have
# a unique upstream/downstream pairing and expose product data in chain_state.
.network_model <- function(object) {
  if (is(object, "SupplyChainFit") || is(object, "SupplyChainResult")) {
    model <- chain_state(object)$kernel
    if (is.null(model)) stop("Two-tier report unavailable for this network. Use chain_state().")
    return(model)
  }
  object
}

# Keep the paired-model convention when no network view is requested.
.network_view <- function(object, dots) {
  is.null(chain_state(object)$kernel) || is.character(dots[["market"]]) ||
    !is.null(dots[["edge"]]) || any(c("net", "aggregate") %in% names(dots))
}

.network_reader <- function(what, baseline = FALSE) {
  force(what)
  force(baseline)
  reader <- getGeneric(what)
  function(object, preMerger = TRUE, ...) {
    if (!is.logical(preMerger) || length(preMerger) != 1L || is.na(preMerger))
      stop("preMerger must be TRUE or FALSE")
    if (baseline && !preMerger) stop("Simulate a scenario before reading post prices")
    dots <- list(...)
    if (!.network_view(object, dots))
      return(reader(.network_model(object), preMerger = preMerger, ...))
    state <- chain_state(object, pre = preMerger)
    if (what %in% c("elast", "diversion", "hhi")) {
      if (what == "elast" && is.logical(dots[["market"]])) {
        dots$aggregate <- dots$market
        dots$market <- NULL
      }
      return(do.call(.network_analysis, c(list(state, what), dots)))
    }
    if (what == "calcMargins" && length(dots) && !nzchar(c(names(dots), "")[1L]) &&
        is.logical(dots[[1L]])) names(dots)[1L] <- "level"
    do.call(.network_report, c(list(state, what), dots))
  }
}

for (.reader in c("calcMC", "calcMargins", "calcPrices", "calcQuantities",
                  "calcRevenues", "calcShares", "calcProducerSurplus",
                  "diversion", "elast", "hhi")) {
  setMethod(.reader, "SupplyChainFit", .network_reader(.reader, TRUE))
  setMethod(.reader, "SupplyChainResult", .network_reader(.reader))
}
rm(.reader)

setMethod("calcPriceDelta", "SupplyChainResult", function(object, levels = FALSE,
    market = FALSE, party = FALSE, isMax = FALSE, index = c("paasche", "laspeyres"), ...) {
  if (!.network_view(object, c(list(market = market), list(...))))
    return(calcPriceDelta(.network_model(object), levels, market, party, isMax, index, ...))
  if (!identical(isMax, FALSE)) stop("Price changes use stored prices only")
  .network_delta(object, levels, market, party, match.arg(index), ...)
})

setMethod("CV", "SupplyChainResult", function(object, ...) {
  sum(object@pre$surplus) - sum(object@post$surplus)
})

setMethod("summary", "SupplyChainResult", function(object, ...) {
  if (.network_view(object, list(...))) return(.network_summary(object, ...))
  summary(.network_model(object), ...)
})
setMethod("summary", "SupplyChainFit", function(object, ...) {
  if (.network_view(object, list(...))) return(.network_summary(object, ...))
  list(spec = object@spec, diagnostics = object@diagnostics)
})

setMethod("checkEquilibrium", "SupplyChainFit", function(object,
    level = c("basic", "full"), tolerance = 1e-6) {
  if (is.null(object@model$kernel)) return(.network_checks(object, level, tolerance))
  .vertical_checks(.network_model(object), TRUE, match.arg(level), tolerance)
})
setMethod("checkEquilibrium", "SupplyChainResult", function(object,
    level = c("basic", "full"), tolerance = 1e-6) {
  if (is.null(object@post$kernel)) return(.network_checks(object, level, tolerance))
  checkEquilibrium(.network_model(object), match.arg(level), tolerance)
})
setMethod("getParms", "SupplyChainFit", function(object, ...)
  getParms(.network_model(object), ...))
setMethod("getParms", "SupplyChainResult", function(object, ...)
  getParms(.network_model(object), ...))
setMethod("getNestsParms", "SupplyChainFit", function(object, ...)
  getNestsParms(.network_model(object), ...))
setMethod("getNestsParms", "SupplyChainResult", function(object, ...)
  getNestsParms(.network_model(object), ...))
for (.class in c("SupplyChainFit", "SupplyChainResult")) {
  setMethod("calcDiagnostics", .class, function(object, ...) {
    if (.network_view(object, list(...))) return(.network_diagnostics(object, ...))
    calcDiagnostics(.network_model(object), ...)
  })
  setMethod("HypoMonTest", .class, function(object, prodIndex = NULL, ssnip = .05,
      hmg = c("2023", "2010"), ..., market = NULL, edge = NULL) {
    if (!is.null(chain_state(object)$kernel) && is.null(market) && is.null(edge))
      return(HypoMonTest(.network_model(object), prodIndex, ssnip, hmg, ...))
    parties <- if (is(object, "SupplyChainResult")) .network_merger(object)$parties
    .network_analysis(chain_state(object, TRUE), "HypoMonTest", market, edge,
                      prodIndex = prodIndex, ssnip = ssnip, hmg = hmg, parties = parties, ...)
  })
}
rm(.class)

update.SupplyChainFit <- function(object, ..., evaluate = TRUE) {
  input <- object@observed
  if (is.null(input$graph)) stop("Requires a calibrated two-tier graph")
  args <- c(list(demand = input$graph, observations = input$observations,
                 constrain = input$constrain), object@parameters$options,
            object@parameters$control)
  if (!is.null(object@model$policy)) args$trade <- TRUE
  changes <- list(...)
  if (length(changes) && (is.null(names(changes)) || any(!nzchar(names(changes))) ||
      anyDuplicated(names(changes)))) stop("Supply unique named updates")
  if (any(c("demand", "variant", "conduct") %in% names(changes)))
    stop("Use calibrate() to change the model specification")
  fields <- intersect(names(changes), c("shares", "margins", "marginsUp", "nests"))
  if (length(fields) && "observations" %in% names(changes))
    stop("Supply either observations or individual columns")
  for (key in fields) {
    if (length(changes[[key]]) != nrow(args$observations))
      stop("Supply one ", key, " value per edge")
    args$observations[[key]] <- changes[[key]]
  }
  other <- setdiff(names(changes), fields)
  args[other] <- changes[other]
  if (!evaluate) return(as.call(c(list(quote(vertical::calibrate)), args)))
  do.call(calibrate, args)
}
