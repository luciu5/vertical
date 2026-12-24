\name{compare}
\alias{compare}
\alias{comparison_data,VertBargBertLogit-method}
\title{Compare solved predictions}
\description{Use \code{\link[antitrust]{compare}} for side-by-side final predictions
from named results or changes from the initial state of one path.}
\usage{
compare(..., outcomes = c("price", "quantity", "profit", "consumer_welfare",
  "government_revenue"), market = TRUE, reference = c("auto", "initial",
  "previous", "final"), tier = NULL, scenario = NULL,
  index = c("paasche", "laspeyres"), from = NULL, to = NULL)
}
\arguments{
\item{...}{A solved result or path, named results, or a named list.}
\item{outcomes}{Any subset of the defaults, or product-level \code{"margin"}.}
\item{market}{Aggregate within market and tier. FALSE keeps products.}
\item{reference}{Use final predictions, changes from each object's initial state,
or changes from the preceding step. Auto selects final for multiple objects and initial otherwise.}
\item{tier}{Optional tier identifier.}
\item{scenario}{One label or a named character vector indexed by input names.}
\item{index}{For changes, weight both prices by target or reference quantities respectively.}
\item{from,to}{Optional reference and target integers or unique step labels instead of reference. Zero is initial.}
}
\details{Both tiers are reported separately. Use tier = "down" for final sales or tier = "up" for wholesale transactions. Do not sum linked quantities. Welfare appears only downstream.
Use \code{market = FALSE} for individual products. For within-object changes
supply \code{reference = "initial"} or \code{reference = "previous"}.
See \code{\link[antitrust]{compare}} for arguments and the result schema.}
\examples{
shares <- c(.15, .20, .12, .18)
markup <- 1 / (1 - shares)
prices_up <- c(1, 1.2, .9, 1.1) + markup
prices_down <- prices_up + c(.5, .6, .4, .55) + markup
owners_up <- c("U1", "U2", "U3", "U4")
owners_down <- c("D1", "D2", "D3", "D4")

fit <- vertical::calibrate(
  "logit", conduct = "vertical_bargaining",
  prices = prices_down, shares = shares, margins = markup / prices_down,
  ownerPre = owners_down, pricesUp = prices_up,
  marginsUp = markup / prices_up, ownerPreUp = owners_up,
  insideSize = 65, labels = c("one", "two", "three", "four")
)
horizontal <- vertical::simulate(fit, vertical::counterfactual(
  ownership = list(down = c(two = "D1"))))
result <- vertical::simulate(fit, vertical::counterfactual(
  ownership = list(up = c(two = "U1"), down = c(one = "U1", two = "U1"))))
vertical::compare(retailer = horizontal, hybrid = result, tier = "down",
                  outcomes = "price", reference = "initial")
}
