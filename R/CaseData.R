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
