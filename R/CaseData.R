#' Republic and Santek waste services in Chattanooga
#'
#' Republic acquired Santek. Both companies collected waste and operated
#' disposal facilities. A collector can use its own landfill or negotiate a
#' disposal fee with another firm. Each row links one collector to one
#' disposal supplier.
#'
#' The example simulates common ownership at both levels before any remedy.
#' It converts dollar margins to fractions and excludes internal transfers
#' from bargaining. Only one collection margin is available. Each mean uses
#' that equilibrium's volume shares, so changes include shifts in volume.
#' Compare the reconstruction to the paper's simulated effects in section
#' 4.2. Facility-level divestiture volumes are unavailable.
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
#' @source Loudermilk, Sheu and Taragin (2023), Beyond Horizontal and
#' Vertical: The Welfare Effects of Complex Integration, FEDS 2023-005,
#' Table 2, section 4.2 and Appendix B, \doi{10.17016/FEDS.2023.005}.
#' @seealso \code{\link{vertical.barg}}
#' @examples
#' d <- republicSantek
#' combine <- function(x) ifelse(x == "Santek", "Republic", x)
#' fit <- with(d, vertical::vertical.barg(
#'   sharesDown = volume / sum(volume), pricesDown = collectionPrice,
#'   marginsDown = collectionMargin / collectionPrice,
#'   ownerPreDown = collection, ownerPostDown = combine(collection),
#'   pricesUp = disposalPrice, ownerPreUp = disposal,
#'   ownerPostUp = combine(disposal), constrain = "wholesaler",
#'   marginsUp = ifelse(disposal == collection, NA, disposalMargin / disposalPrice)))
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
#' Mattress manufacturer Tempur Sealy acquired retailer Mattress Firm.
#' A supplier that owns a retailer can recapture some lost sales when
#' it raises the wholesale price paid by another retailer. The example
#' measures this raising rivals' costs (RRC) incentive while every
#' manufacturer continues to supply both retailers.
#'
#' The court denied a preliminary injunction on January 31, 2025. The
#' FTC dismissed its complaint on April 11, 2025.
#' \href{https://www.ftc.gov/legal-library/browse/cases-proceedings/231-0016-tempur-sealy-international-inc-mattress-firm-group-inc-matter}{FTC case}.
#'
#' The 8.8 percent figure measures third-party sales exposed to removal
#' from Mattress Firm. It does not measure an increase in wholesale costs.
#' The FTC expert's scenarios describe retail outcomes under alternative
#' assumptions about access to Mattress Firm. The court questioned the
#' model. These estimates are separate from the illustrative RRC exercise.
#'
#' The example groups private labels with Tempur Sealy, pools rival
#' suppliers and treats all other outlets as one competing retailer.
#' The split at those outlets is assumed. Other assumptions are a 20
#' percent outside share, dollar prices of 3000 retail and 1500 wholesale,
#' a 30 percent supplier margin and a Logit price coefficient of -0.002.
#' Retail margins follow from multiproduct Bertrand pricing. Read the
#' results as sensitivity to the assumed sales mix. The public exhibits
#' do not identify link-specific prices, margins or bargaining weights.
#'
#' @format A list with two elements. \code{shares} gives fractions of US
#' unit sales priced at least 2000 dollars. \code{combined} includes
#' Tempur Sealy and private labels at Mattress Firm, \code{thirdParty}
#' covers its other suppliers and \code{otherRetailers} covers all other
#' outlets. \code{benchmarks} gives the FTC expert's five foreclosure
#' scenarios (SSB denotes Serta Simmons Bedding), average retail price
#' changes in percent (\code{priceLow}, \code{priceHigh}) and annual
#' consumer harm in millions of dollars (\code{harmLow}, \code{harmHigh}).
#' @source FTC v. Tempur Sealy, No. 4:24-cv-02508, Document 515, p. 80
#' (PDX5, slide 46) and pp. 92-93 (Exhibits 5976 and 5977),
#' \url{https://www.govinfo.gov/content/pkg/USCOURTS-txsd-4_24-cv-02508/pdf/USCOURTS-txsd-4_24-cv-02508-1.pdf}.
#' Related theory: Bisceglia, Israel, Piccolo and Ramezzana (2026),
#' RPM and Vertical Integration With Upstream Competition and
#' Noncontractible Efforts, \doi{10.1111/joie.70026}.
#' @seealso \code{\link{vertical.barg}}, \code{\link{calcPriceDelta}}
#' @examples
#' tempurSealy$benchmarks
#' rrc <- function(otherMix) {
#'   x <- tempurSealy$shares
#'   s <- 0.8 * c(x[1:2], x[3] * c(otherMix, 1 - otherMix))
#'   supplier <- rep(c("TS", "Rival"), 2)
#'   retailer <- rep(c("MF", "Other"), each = 2)
#'   markup <- 500 / (1 - stats::ave(s, retailer, FUN = sum))
#'   fit <- vertical::vertical.barg(
#'     sharesDown = s, pricesDown = rep(3000, 4), marginsDown = markup / 3000,
#'     pricesUp = rep(1500, 4), marginsUp = rep(0.30, 4),
#'     ownerPreUp = supplier, ownerPostUp = supplier,
#'     ownerPreDown = retailer, ownerPostDown = ifelse(retailer == "MF", "TS", retailer),
#'     constrain = "wholesaler")
#'   # Track the same TS product at the independent retailer in both states.
#'   j <- supplier == "TS" & retailer == "Other"
#'   change <- calcPriceDelta(fit)
#'   100 * c(wholesale = change$up[j], retail = change$down[j])
#' }
#' mix <- c(0.25, 0.40, 0.55)
#' data.frame(mix, t(vapply(mix, rrc, numeric(2))))
"tempurSealy"
