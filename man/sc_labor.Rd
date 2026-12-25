\name{sc_labor}
\alias{sc_labor}
\title{Labor and product disagreement terms at fixed trial values}
\usage{
sc_labor(jobs, focal, displacement = 0)
}
\arguments{
\item{jobs}{One data frame row per establishment. Character columns
\code{id}, \code{owner}, \code{labor_market} and \code{product_market}
describe membership. Numeric columns \code{labor_share}, \code{product_share},
\code{wage} and \code{margin} give employment and output shares within
their respective markets, pay per worker and profit margin per unit.}
\item{focal}{An establishment ID.}
\item{displacement}{Probability between zero and one that a displaced
worker cannot take another listed job.}
}
\description{
Computes two effects of common ownership when the focal establishment
shuts down. Prices, wages and shares are held fixed. This benchmark
does not solve a wage bargain or a price equilibrium.
}
\details{
In each market, divide each other establishment's share by one minus
the focal share. Weight product diversion by unit margin and labor
diversion by wage times one minus displacement. Apply the ownership mask
after division. This preserves the original denominator when jobs under
common ownership are removed from the worker's fallback. Any separate
outside wage component is excluded from all terms.
}
\value{A list with product margin recaptured by the same owner per lost
unit (\code{product_recapture}), the wage contribution excluded per
worker because of common ownership (\code{worker_loss}), and the
remaining contribution from jobs at other owners
(\code{worker_alternatives}).}
\examples{
jobs <- data.frame(id = c("A", "B"), owner = "X", labor_market = "L1",
                   product_market = "P1", labor_share = c(.25, .15),
                   product_share = c(.2, .3), wage = c(15, 20),
                   margin = c(3, 4))
sc_labor(jobs, "A", displacement = .12)
}
