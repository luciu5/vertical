#' Construct and simulate a vertical bargaining model
#'
#' Calibrates downstream Logit or Nested Logit demand and upstream bargaining
#' power from observed prices, shares, and margins. It then solves the
#' post-counterfactual Nash-in-Nash supply-chain equilibrium with downstream
#' Bertrand pricing or a second-score auction. The `chain_level` option can
#' hold one tier's observed prices fixed while solving the other tier.
#'
#' @param supplyDown Downstream conduct: `"bertrand"` or `"2nd"`.
#' @param sharesDown Unit shares for Bertrand pricing or win probabilities
#'   for second-score competition. Any remainder is the outside option.
#' @param pricesDown Downstream prices.
#' @param marginsDown Retailer operating profit per unit after wholesale purchases,
#'   divided by the retail price. Enter proportions for both games. The
#'   second-score constructor converts them to currency units internally.
#' @param ownerPreDown,ownerPostDown Downstream ownership vectors. Post-merger
#'   ownership may combine horizontal consolidation with vertical integration.
#' @param nests For nested Bertrand, supply one nonmissing group label
#'   per product. Singleton nests have scale one.
#' @param sigma Supply one unnamed scale in (0, 1] or a numeric vector named
#'   by nest, including every non-singleton nest. One gives flat Logit.
#'   Smaller values strengthen within-nest substitution at a given price slope.
#'   The default `NULL` calibrates the scale. Supply `sigma = 0.1` to reproduce
#'   the earlier fixed-scale specification.
#' @param nest_constraint With `sigma = NULL`, estimate one scale across
#'   non-singleton nests (`TRUE`) or one per non-singleton nest (`FALSE`).
#'   The separate `constrain` argument pools bargaining weights.
#' @param diversions Unsupported. Link losses are computed from modeled demand.
#' @param mcDeltaDown Downstream proportional cost changes in this direct
#'   constructor. In contrast, fitted second-score simulations take downstream
#'   cost changes in currency per unit.
#' @param pricesUp Upstream prices.
#' @param marginsUp Supplier operating profit per unit divided by its wholesale
#'   price. Align both tiers in the same product order. Supply finite margins
#'   for all pre-merger negotiated links. An internal transfer may have
#'   an unobserved margin (`NA`), treated as zero.
#' @param supplier_missing The default `"error"` requires observed negotiated
#'   supplier margins. For Bertrand models, `"identify"` permits `NA` on
#'   negotiated links only if the observed margins and bargaining equations
#'   have a locally identified, numerically consistent solution. Use
#'   [calibrate()] to retain the original observations and diagnostics.
#' @param ownerPreUp,ownerPostUp Upstream ownership vectors. Simultaneous
#'   upstream/downstream ownership changes are supported.
#' @param mcDeltaUp Upstream proportional cost changes.
#' @param normIndex Normalized downstream product index.
#' @param subset A logical vector selecting products that remain active in the
#'   post-counterfactual state. The pre-counterfactual state always keeps all
#'   products active. Inactive post-counterfactual products have `NA` prices,
#'   margins, and revenues. Standard and nested Logit report zero shares and
#'   quantities for them; second-score reports `NA` shares and quantities.
#' @param insideSize Total inside units sold or awards won across the linked products.
#' @param priceOutside Outside-good price.
#' @param priceStartDown,priceStartUp Price solver starting values.
#' @param isMax Must be `FALSE`. [checkEquilibrium()] checks first-order conditions only.
#' @param constrain How to pool retailer bargaining weights across contracts.
#'   Use "global" for one common weight (default), "pair" for each
#'   supplier-retailer pair, "wholesaler" by supplier, or "retailer" by
#'   retailer. Separate weights require enough independent margin information.
#'   The calibration pool of each link stays fixed across ownership changes.
#'   An internal transfer suppresses bargaining. Separation restores the
#'   original pool weight when supported by negotiated observations.
#'   A new negotiation without such evidence requires recalibration using
#'   an informative pool. Fixed wholesale prices and exits are exempt.
#' @param chain_level Equilibrium level: `"full"`, `"wholesaler"`, or
#'   `"retailer"`. Full solves both tiers jointly. Wholesaler fixes retail prices
#'   and retailer fixes wholesale prices in the Bertrand game. Second-score
#'   auctions require `chain_level = "full"`. Ordinary wholesaler-only
#'   bargaining uses implied downstream markups. A policy simulation uses
#'   realized downstream profit at fixed retail prices, so the two can
#'   differ even at zero tariffs and unrestricted quotas.
#' @param retailer_objective At fixed wholesale prices the default
#'   `"divisional"` treats internal wholesale transfers as retail costs.
#'   With `"consolidated"`, internal transfers cancel and the integrated
#'   retailer prices against the physical costs of both tiers. Both rules
#'   include upstream profits on sales to other retailers. Consolidated
#'   pricing requires ordinary Bertrand with `chain_level = "retailer"`
#'   and excludes trade-policy promotion. Baseline internal transfers must
#'   be at physical cost. Use `NA` for their supplier margins. [checkEquilibrium()] tests the
#'   selected equations and does not establish optimality or calibration fit.
#' @param control.slopes,control.equ Optimizer controls.
#' @param labels Product labels.
#' @param ... Reserved. Additional arguments are rejected.
#' @details Nested calibration inverts shares at each candidate scale.
#'   It jointly minimizes squared retail markup and bargaining residuals
#'   in currency units, profiling bargaining weights within their bounds.
#'   With complete supplier margins, the Jacobian of
#'   observed retail markup predictions with respect to demand parameters
#'   must have full column rank at the solution. If the initial scale of
#'   0.5 gives deficient rank, calibration tries alternative starting scales.
#'   This local check cannot establish strong or global identification.
#'   If a retailer controls an entire nest, its markup may contain no
#'   information about substitution within that nest. Supply external
#'   scales when the margins are insufficient. Calibration stops at a
#'   numerical lower limit of 1e-6. Use `control.slopes$maxit` to change
#'   the nested optimizer's iteration limit.
#'
#'   Full-chain Bertrand pricing solves the bargaining and retail
#'   equations directly and verifies the resulting dollar margins. The
#'   margin equations also support partial chains and serve as a fallback
#'   for singular systems. If no solver returns a verified candidate,
#'   pricing stops and reports the attempted methods and residuals.
#' @return A `VertBargBertLogit`, `VertBargBertLogitNests`, or
#'   `VertBarg2ndLogit` object containing both tiers and their baseline and
#'   simulated states. Use [calibrate()] to retain a fit for several scenarios.
#' @examples
#' shares <- c(.15, .20)
#' markup <- 1 / (1 - shares)
#' wholesale <- c(1, 1.2) + markup
#' retail <- wholesale + c(.5, .6) + markup
#' result <- vertical.barg(sharesDown = shares, pricesDown = retail,
#'   marginsDown = markup / retail, ownerPreDown = c("D1", "D2"),
#'   ownerPostDown = c("D1", "D1"), pricesUp = wholesale,
#'   marginsUp = markup / wholesale, ownerPreUp = c("U1", "U2"),
#'   ownerPostUp = c("U1", "U2"), chain_level = "retailer")
#' calcPrices(result, preMerger = FALSE)$down
#' @author Charles Taragin
#' @references \insertRef{sheuTaragin2021}{vertical}
#' @export
vertical.barg <- function(
    supplyDown = c("bertrand", "2nd"),
    sharesDown, pricesDown, marginsDown,
    ownerPreDown, ownerPostDown,
    nests = rep(NA, length(pricesDown)),
    diversions = NULL,
    mcDeltaDown = rep(0, length(pricesDown)),
    pricesUp, marginsUp,
    ownerPreUp, ownerPostUp,
    mcDeltaUp = rep(0, length(pricesUp)),
    normIndex = ifelse(isTRUE(all.equal(sum(sharesDown), 1,
      check.names = FALSE)), 1, NA),
    subset = rep(TRUE, length(pricesDown)),
    insideSize = NA_real_, priceOutside = 0,
    priceStartDown = pricesDown, priceStartUp = pricesUp,
    isMax = FALSE,
    constrain = c("global", "pair", "wholesaler", "retailer"),
    chain_level = c("full", "wholesaler", "retailer"),
    control.slopes, control.equ,
    labels = paste0("Prod", 1:length(pricesUp)), ...,
    sigma = NULL, nest_constraint = TRUE, supplier_missing = c("error", "identify"),
    retailer_objective = c("divisional", "consolidated")
) {
  if (...length()) stop("Unsupported vertical.barg() argument(s): ", paste(...names(), collapse = ", "))
  # Forward only supplied arguments. In particular, the kernel distinguishes
  # omitted nesting and solver controls from explicitly supplied values.
  call <- match.call()
  call[[1L]] <- .network_kernel
  eval.parent(call)
}
