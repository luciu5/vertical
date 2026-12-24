#' Republic and Santek waste services in Chattanooga
#'
#' Republic acquired Santek, a rival in waste collection and disposal. A
#' collector can use its own landfill or negotiate a fee to use another
#' firm's facility. Each row pairs a collector with a disposal supplier.
#'
#' The example simulates the merger of the collection and disposal
#' businesses before any divestitures. It converts dollar margins to
#' fractions and excludes internal transfers from bargaining. The data
#' include only one collection margin. Each input share is a pair's volume
#' divided by total volume across the nine observed collector-disposal pairs.
#' This assigns all baseline volume to those pairs.
#'
#' Each average uses the volume shares from the corresponding equilibrium,
#' so changes reflect shifts in volume as well as prices. Compare the
#' results with the paper's simulations in Section 4.2. The data do not
#' show the volume divested at each facility.
#'
#' On July 1, 2021, a federal court entered a final judgment requiring
#' divestitures, including collection and disposal assets in the Chattanooga
#' area.
#' \href{https://www.justice.gov/atr/case/us-and-state-alabama-v-republic-services-inc-and-santek-waste-services-llc}{DOJ case}.
#'
#' @format Nine rows. \code{disposal} and \code{collection} identify firms.
#' WasteConn denotes Waste Connections. \code{volume} is thousands of tons.
#' \code{disposalPrice}, \code{collectionPrice}, \code{disposalMargin} and
#' \code{collectionMargin} are dollars per ton. Zero disposal margins denote
#' internal supply. Missing collection margins are \code{NA}.
#' @source \insertCite{loudermilk2023;textual}{vertical}, Table 2, section 4.2 and Appendix B.
#' @references \insertAllCited{}
#' @seealso \code{\link{calibrate}}, \code{\link{simulate}}
#' @examples
#' d <- republicSantek
#' combine <- function(x) ifelse(x == "Santek", "Republic", x)
#' base <- with(d, vertical::calibrate("logit",
#'   shares = volume / sum(volume), prices = collectionPrice,
#'   margins = collectionMargin / collectionPrice,
#'   ownerPre = collection,
#'   pricesUp = disposalPrice, ownerPreUp = disposal,
#'   constrain = "wholesaler",
#'   marginsUp = ifelse(disposal == collection, NA, disposalMargin / disposalPrice)))
#' merger <- vertical::counterfactual(ownership = list(
#'   up = combine(d$disposal), down = combine(d$collection)))
#' fit <- vertical::simulate(base, merger)
#' average <- function(pre) {
#'   weights <- calcShares(fit, preMerger = pre)
#'   vapply(calcPrices(fit, preMerger = pre), stats::weighted.mean,
#'          numeric(1), w = weights)
#' }
#' cbind(changePct = 100 * (average(FALSE) / average(TRUE) - 1),
#'       paperPct = c(up = -2.8, down = 12))
"republicSantek"

#' Tempur Sealy, Mattress Firm and raising rivals' costs
#'
#' Mattress manufacturer Tempur Sealy acquired Mattress Firm, a retailer.
#' If Tempur Sealy raises the wholesale price it charges a rival retailer,
#' some shoppers may switch to Mattress Firm. The example measures this
#' incentive to raise rivals' costs (RRC) while both manufacturers continue
#' to supply both retailers.
#'
#' The court denied a preliminary injunction on January 31, 2025. The
#' FTC dismissed its complaint on April 11, 2025.
#' \href{https://www.ftc.gov/legal-library/browse/cases-proceedings/231-0016-tempur-sealy-international-inc-mattress-firm-group-inc-matter}{FTC case}.
#'
#' Third-party mattresses sold at Mattress Firm accounted for 8.8 percent
#' of US unit sales at or above 2,000 dollars. That share measures sales at
#' risk if Mattress Firm drops those products. The FTC expert modeled five
#' scenarios for suppliers' access to Mattress Firm. The court questioned
#' that model. The RRC example below examines a separate question about
#' wholesale prices.
#'
#' The example groups private labels with Tempur Sealy, combines rival
#' suppliers and treats all other stores as one competing retailer. It
#' varies Tempur Sealy's assumed share of sales at that retailer and
#' reports the wholesale and retail price changes for its mattresses there.
#'
#' The public exhibits do not identify prices, margins or bargaining
#' weights for each supplier and retailer pair. The example assumes a 20
#' percent outside share, retail and wholesale prices of 3,000 and 1,500
#' dollars, a 30 percent supplier margin and a Logit price coefficient of
#' -0.002. Multiproduct Bertrand pricing determines retail margins.
#' A retailer-only sensitivity at fixed wholesale prices charges Mattress
#' Firm the internal transfer and includes TS profits on sales to Other.
#' This divisional incentive can change the sign of the retail response.
#' To cancel the transfer while holding external contracts fixed, use
#' \code{chain_level = "retailer", retailer_objective = "consolidated"}.
#'
#' @format A list with two elements. \code{shares} gives fractions of US
#' unit sales priced at least 2000 dollars. \code{combined} includes
#' Tempur Sealy and private labels at Mattress Firm, \code{thirdParty}
#' covers its other suppliers and \code{otherRetailers} covers all other
#' outlets. \code{benchmarks} gives the FTC expert's five foreclosure
#' scenarios (SSB denotes Serta Simmons Bedding), average retail price
#' changes in percent (\code{priceLow}, \code{priceHigh}) and annual
#' consumer harm in millions of dollars (\code{harmLow}, \code{harmHigh}).
#' @source U.S. District Court for the Southern District of Texas (2025), FTC v. Tempur Sealy, No. 4:24-cv-02508, Document 515, p. 80
#' (PDX5, slide 46) and pp. 92-93 (Exhibits 5976 and 5977),
#' \url{https://www.govinfo.gov/content/pkg/USCOURTS-txsd-4_24-cv-02508/pdf/USCOURTS-txsd-4_24-cv-02508-1.pdf}.
#' Related theory: \insertCite{bisceglia2026;textual}{vertical}.
#' @references \insertAllCited{}
#' @seealso \code{\link{calibrate}}, \code{\link{simulate}}, \code{\link{calcPriceDelta}}
#' @examples
#' # Published access scenarios. Below, access is maintained and wholesale prices adjust after integration.
#' tempurSealy$benchmarks
#' rrc <- function(otherMix) {
#'   # The exhibits supply the group shares. The outside share and rival mix are assumed.
#'   x <- tempurSealy$shares
#'   s <- 0.8 * c(x[1:2], x[3] * c(otherMix, 1 - otherMix))
#'   supplier <- rep(c("TS", "Rival"), 2)
#'   retailer <- rep(c("MF", "Other"), each = 2)
#'   # 500 is -1 / (-0.002). The denominator uses the share of all products sold by the retailer.
#'   markup <- 500 / (1 - stats::ave(s, retailer, FUN = sum))
#'   base <- vertical::calibrate("logit",
#'     shares = s, prices = rep(3000, 4), margins = markup / 3000,
#'     pricesUp = rep(1500, 4), marginsUp = rep(0.30, 4),
#'     ownerPreUp = supplier,
#'     ownerPre = retailer,
#'     constrain = "wholesaler")
#'   merger <- vertical::counterfactual(ownership = list(
#'     down = ifelse(retailer == "MF", "TS", retailer)))
#'   fit <- vertical::simulate(base, merger)
#'   # Track the same TS product at the independent retailer in both states.
#'   j <- supplier == "TS" & retailer == "Other"
#'   change <- calcPriceDelta(fit)
#'   100 * c(wholesale = change$up[j], retail = change$down[j])
#' }
#' mix <- c(0.25, 0.40, 0.55)
#' data.frame(mix, t(vapply(mix, rrc, numeric(2))))
"tempurSealy"
