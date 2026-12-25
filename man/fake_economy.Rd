\name{fake_economy}
\alias{fake_economy}
\title{Generate a production network from direct input requirements}
\description{
Generate synthetic firms, products and circular input links from a
matrix of industry-level requirements.
}
\usage{
fake_economy(requirements, industries = NULL,
             n_firms = 3L, n_products = 1L, max_inputs = Inf,
             own_industry = TRUE, ownerPre = NULL, seed = NULL)
}
\arguments{
\item{requirements}{Square, finite, nonnegative numeric matrix, optionally
a sparse \code{Matrix}. Rows identify suppliers and columns identify buyers.
Use the same set of unique industry IDs for both dimensions. Entry
\eqn{(i,j)} gives units of input from industry \eqn{i} per unit of output
in industry \eqn{j}. Zeros omit a link.}
\item{industries}{Unique industry IDs in the desired order. By default
use all industries in row order.}
\item{n_firms}{Positive number of firms per industry. Supply one count or
one per selected industry, optionally named by industry code.}
\item{n_products}{Positive product counts per firm. Supply a scalar, one
count per industry or a list of counts by firm within each industry as
in \code{\link{fake_network}}.}
\item{max_inputs}{Keep up to this many largest positive supplier industries
per buyer after filtering. Ties are ordered by supplier code.
Use \code{Inf} for all eligible inputs. Each industry link expands into all
pairs of seller and buyer products. Large dense networks can be expensive.}
\item{own_industry}{Allow inputs from the buyer's industry, including
self-use. These inputs count toward \code{max_inputs}.}
\item{ownerPre}{List of firm IDs by industry, or one owner per product.
Repeat IDs across industries for common ownership. See \code{\link{fake_network}}.}
\item{seed}{Optional positive integer for reproducible market draws.}
}
\details{
Filtering never redistributes omitted purchases.

The model treats each retained supplier industry as a required category
with Logit sourcing and the retained coefficient as its requirement.
With reference quotes of one, supplying firms have equal expenditure
shares, split equally among their products. The reference cost index is
one. Integrated transfers are fixed at one. Independent suppliers post a
common quote per product, except a sole supplier has a fixed outside quote.

Each industry also sells to synthetic Logit consumers with market size
1000, price sensitivity 5 and an outside option. Shares are drawn as in
\code{fake_network}. If retained purchases sum to \eqn{b<1}, initial unit
cost is \eqn{\max(0.8,(1+b)/2)}. For \eqn{b\ge 1} it is \eqn{b+0.1}.
The remainder after subtracting purchases is physical cost. Retail prices
use the initial firm-share markup. For competing suppliers with positive
initial margins, sourcing sensitivity targets that supplier industry's
reference margin before ownership and network feedback. Otherwise it is 5.

These assumptions generate starting values. Use \code{\link{chain_flows}}
to evaluate conditional production at those prices. Use
\code{specify_model} on a small network for simultaneous pricing.
Large strategic solves require derivative calculations and deviation checks.
Existence and convergence are not guaranteed. The model does not estimate
firm behavior, industry output levels or macroeconomic equilibrium.
}
\value{
\code{fake_economy} returns a circular-enabled
\code{\link{supply_chain}} specification with \code{seed} and
\code{economy}. The latter stores the initial filters,
market table and supplier-to-buyer links. In the table, \code{full_bill}
includes all positive source coefficients, \code{bill} includes only
retained inputs and \code{unit_cost} is the synthetic reference cost.
These fields describe the initial draw throughout subsequent shocks.
}
\examples{
ids <- c("grain", "food")
A <- matrix(c(.10, .06, .20, .08), 2, dimnames = list(ids, ids))
net <- fake_economy(A, n_firms = 2, seed = 11)
net$economy$links
chain_flows(net)$quantities
fit <- specify_model(net)
post <- simulate(fit, counterfactual(costs = c("grain_P1" = .10)))
chain_state(post)$flows
}
\seealso{\code{\link{fake_network}}, \code{\link{supply_chain}}}
