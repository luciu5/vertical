\name{sc_cournot}
\alias{sc_cournot}
\title{Conditional Cournot competition for one input category}
\usage{
sc_cournot(cat, edges, Y, cost)
}
\arguments{
\item{cat}{One category row as in \code{\link{supply_chain}}. The model
must be \code{"ces"} or \code{"logit"}.}
\item{edges}{Active edge rows for that category. Exactly one source has
\code{conduct = "outside"} and a positive net \code{price}. All others
have \code{conduct = "cournot"}. Their prices are solved here.}
\item{Y}{Positive total category requirement, including the physical
coefficient times buyer output.}
\item{cost}{Positive constant unit costs in strategic row order, excluding
the outside row. A named vector is matched by strategic edge ID.}
}
\description{
Solves a fixed-requirement quantity game with independent single-product
suppliers and an outside source that fills the residual at a fixed price.
The caller must ensure independence, since the edge table has no owner map.
}
\details{
Each seller varies its quantity holding rival quantities and buyer output
fixed. Let \eqn{t} denote its share divided by the outside share, using
expenditure for CES and units for Logit. As its quantity rises, its
delivered price \eqn{d} falls and \eqn{t} rises. Marginal receipts before
the duty and tariff adjustment are \eqn{d(k-1-t)/k} for CES elasticity
\eqn{k} and \eqn{d-(1+t)/k} for Logit slope \eqn{k}. Each crosses
\eqn{cost/(1-tariff)+duty} once from above. The outside price pins down
each share ratio as a function of its own delivered price. The solver
finds those roots and verifies clearing and marginal profits by inversion.

Only interior solutions with positive net prices and positive outside
residual are supported. A numerical failure does not establish nonexistence.
The calculation excludes downstream strategic responses, common ownership,
shared supply and homogeneous goods.
}
\value{A list containing delivered prices \code{d} and net \code{price}
by edge ID, strategic physical quantities \code{x}, physical outside
quantity \code{outside}, and \code{diagnostics} with net marginal profits
\code{foc}, reciprocal condition number of the inverse demand Jacobian
\code{rcond}, and the maximum relative price or marginal profit error
\code{max_relative_error}.}
\examples{
g <- data.frame(product = "car", category = "paint", model = "ces",
                elasticity = 3)
e <- data.frame(id = c("local", "import"), input = c("A", "B"),
                output = "car", category = "paint", weight = 1,
                conduct = c("cournot", "outside"), price = c(NA, 2))
sc_cournot(g, e, Y = 5, cost = c(local = 1))
}
