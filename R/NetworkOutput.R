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

.network_reader <- function(reader, baseline = FALSE) {
  force(reader)
  force(baseline)
  function(object, preMerger = TRUE, ...) {
    if (baseline && !isTRUE(preMerger)) stop("Simulate a scenario before reading post prices")
    reader(.network_model(object), preMerger = preMerger, ...)
  }
}

for (.reader in c("calcMC", "calcMargins", "calcPrices", "calcQuantities",
                  "calcRevenues", "calcShares", "calcProducerSurplus",
                  "diversion", "elast", "hhi")) {
  setMethod(.reader, "SupplyChainFit", .network_reader(getGeneric(.reader), TRUE))
  setMethod(.reader, "SupplyChainResult", .network_reader(getGeneric(.reader)))
}
rm(.reader)

setMethod("calcPriceDelta", "SupplyChainResult", function(object, levels = FALSE,
    market = FALSE, party = FALSE, isMax = FALSE, index = c("paasche", "laspeyres"), ...)
  calcPriceDelta(.network_model(object), levels, market, party, isMax, index, ...))

setMethod("CV", "SupplyChainResult", function(object, ...) {
  sum(object@pre$surplus) - sum(object@post$surplus)
})

setMethod("summary", "SupplyChainResult", function(object, ...)
  summary(.network_model(object), ...))
setMethod("summary", "SupplyChainFit", function(object, ...)
  list(spec = object@spec, diagnostics = object@diagnostics))

setMethod("checkEquilibrium", "SupplyChainFit", function(object,
    level = c("basic", "full"), tolerance = 1e-6)
  .vertical_checks(.network_model(object), TRUE, match.arg(level), tolerance))
setMethod("checkEquilibrium", "SupplyChainResult", function(object,
    level = c("basic", "full"), tolerance = 1e-6)
  checkEquilibrium(.network_model(object), match.arg(level), tolerance))
setMethod("getParms", "SupplyChainFit", function(object, ...)
  getParms(.network_model(object), ...))
setMethod("getParms", "SupplyChainResult", function(object, ...)
  getParms(.network_model(object), ...))
setMethod("getNestsParms", "SupplyChainFit", function(object, ...)
  getNestsParms(.network_model(object), ...))
setMethod("getNestsParms", "SupplyChainResult", function(object, ...)
  getNestsParms(.network_model(object), ...))
setMethod("calcDiagnostics", "SupplyChainFit", function(object, ...)
  calcDiagnostics(.network_model(object), ...))
setMethod("calcDiagnostics", "SupplyChainResult", function(object, ...)
  calcDiagnostics(.network_model(object), ...))
setMethod("HypoMonTest", "SupplyChainResult", function(object, ...)
  HypoMonTest(.network_model(object), ...))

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
