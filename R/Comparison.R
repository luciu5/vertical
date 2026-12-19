#' @importFrom antitrust compare comparison_data
#' @export compare
NULL

#' @export
setMethod("comparison_data", "VertBargBertLogit", function(object, request) {
    if (!class(object)[1L] %in% c("VertBargBertLogit", "VertBargBertLogitNests",
                                 "VertBarg2ndLogit", "VertBarg2ndLogitNests"))
        stop("Unsupported vertical result")
    policy <- .vertical_policy_state(object)
    scaled <- is.finite(object@down@mktSize)
    state <- function(pre) {
        active <- .vertical_active_subset(object, pre)
        q <- if (scaled) calcQuantities(object, pre)
        ps <- if (scaled) calcProducerSurplus(object, pre)
        w <- if (scaled) q else calcShares(object, pre, revenue = FALSE)
        tariff <- if (pre) policy$tariffPre else policy$tariffPost
        tier <- function(model, name) {
            p <- if (pre) model@pricePre else model@pricePost
            receipts <- if (scaled && !is.null(tariff)) tariff[[name]] * p * q
            antitrust::comparison_state(object@down@labels, p, q, ps[[name]],
                receipts, active = active, tier = name, weight = w)
        }
        rbind(tier(object@up, "up"), tier(object@down, "down"))
    }
    welfare <- if (scaled && request$market && "consumer_welfare" %in% request$outcomes)
        -CV(object)
    list(pre = state(TRUE), post = state(FALSE), welfare = welfare)
})
