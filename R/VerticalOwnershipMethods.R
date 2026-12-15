#' Economic measures for vertical equilibrium models
#'
#' Methods for the legacy vertical equilibrium objects reuse antitrust-owned
#' generics while applying vertical ownership, bargaining, pricing, output,
#' and welfare economics.
#'
#' @name vertical-methods
#' @param object A vertical equilibrium object or fitted vertical model.
#' @param preMerger Whether to evaluate the pre-counterfactual state.
#' @param level Whether to return margin levels rather than shares of price.
#' @param market Whether to aggregate results. Summary HHI changes hold
#'   baseline inside shares fixed, using revenue by default. For separate
#'   equilibrium HHI values use hhi() at each tier and date. Its default
#'   weights are physical quantities. Market elasticity measures the response
#'   of inside sales to a proportional change in retail prices for nested Logit.
#' @param revenue Whether shares or output should be revenue weighted.
#' @param insideonly Whether HHI should condition on the inside market.
#' @param tier HHI market tier: `"auto"`, `"upstream"`, or `"downstream"`.
#'   Hybrid and both-tier horizontal transactions return both tier values when
#'   `"auto"` is used.
#' @param labels Product labels used in diagnostics.
#' @param prodIndex Products included in a hypothetical-monopolist test.
#' @param ssnip The candidate SSNIP.
#' @param hmg Horizontal Merger Guidelines vintage.
#' @param levels Whether changes are returned in levels.
#' @param party Aggregate over continuing links involved in new common
#'   control at either tier. An empty basket returns NA.
#' @param isMax Retained for compatibility. Price changes read stored values.
#' @param index Price baskets use post quantities for "paasche" (default)
#'   or pre quantities for "laspeyres". Both price the same continuing products
#'   at each tier. Level changes are weighted mean differences. Proportional
#'   changes divide by the weighted baseline price.
#' @param parameters Whether a summary should print calibrated parameters.
#' @param insideOnly Whether a summary should condition on inside products.
#' @param digits Number of digits to display.
#' @param ... Additional arguments passed to the applicable antitrust generic
#'   or equilibrium solver.
#' @return Prices, margins, costs, and producer surplus give tier lists with
#'   `up` and `down` entries. Quantities, revenues and shares describe one
#'   downstream market. Elasticities and diversion describe downstream demand.
#'   `hhi()` returns one concentration measure or a named vector by tier.
#'   `CV()` returns downstream consumer compensation under the model's price
#'   and market-size conventions. See the shared functions page for links to
#'   the full antitrust generic references.
#' @seealso \link[=vertical-reexports]{Shared antitrust functions in a vertical workflow}
NULL

#' @rdname vertical-methods
#' @export
setMethod(
  f = "ownerToMatrix",
  signature = "VertBargBertLogit",
  definition = function(object, preMerger = TRUE) {
    up <- object@up
    down <- object@down

    if (preMerger) {
      thisUpOwner <- up@ownerPre
      thisDownOwner <- down@ownerPre
      bargParm <- up@bargpowerPre
    } else {
      thisUpOwner <- up@ownerPost
      thisDownOwner <- down@ownerPost
      bargParm <- up@bargpowerPost
    }

    thisUpOwnerMat <- ownerToMatrix(up, preMerger = preMerger)
    thisDownOwnerMat <- ownerToMatrix(down, preMerger = preMerger)
    nprods <- nrow(thisDownOwnerMat)

    if (!is.matrix(thisUpOwner) && !is.matrix(thisDownOwner)) {
      vertFirms <- intersect(thisUpOwner, thisDownOwner)
      thisDownOwnerMatVertical <- matrix(0, nrow = nprods, ncol = nprods)

      for (v in vertFirms) {
        vertrows <- thisUpOwner != v & thisDownOwner == v
        thisUpOwnerMat[vertrows, thisUpOwner == v] <-
          -(1 - bargParm[vertrows]) / bargParm[vertrows]
      }

      # An integrated product has no bargaining disagreement payoff.
      for (n in which(thisUpOwner == thisDownOwner)) {
        thisUpOwnerMat[n, -n] <- thisUpOwnerMat[-n, n] <- 0
      }

      ownerDownLambda <- thisDownOwnerMat * (1 - bargParm) / bargParm
      for (v in vertFirms) {
        vertrows <- thisUpOwner == v & thisDownOwner != v
        thisDownOwnerMatVertical[thisDownOwner == v, vertrows] <- 1
        ownerDownLambda[vertrows, thisDownOwner == v] <- -1
      }

      if (preMerger) {
        object@ownerDownPre <- thisDownOwnerMatVertical
        object@ownerDownLambdaPre <- ownerDownLambda
        object@ownerUpLambdaPre <- thisUpOwnerMat
      } else {
        object@ownerDownPost <- thisDownOwnerMatVertical
        object@ownerDownLambdaPost <- ownerDownLambda
        object@ownerUpLambdaPost <- thisUpOwnerMat
      }
    }

    object
  }
)
