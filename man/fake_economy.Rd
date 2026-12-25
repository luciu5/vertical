\name{fake_economy}
\alias{fake_economy}
\alias{bea_industries}
\title{Generate synthetic production networks using US industry purchases}
\description{
Select industries and generate firms, products and circular input links.
The source is the 2017 US Bureau of Economic Analysis (BEA) make and use
tables after redefinitions in producers' prices. The package includes
the derived data. No API key or download is required.
}
\usage{
bea_industries(aggregation = c("summary", "detail"))

fake_economy(aggregation = c("summary", "detail"), industries = NULL,
             n_firms = 3L, n_products = 1L, max_inputs = 3L,
             own_industry = TRUE, ownerPre = NULL, seed = NULL)
}
\arguments{
\item{aggregation}{Use 71 summary industries or 402 detailed industries.}
\item{industries}{Character vector of unique codes from \code{bea_industries()}
in the desired order. The default uses the entire classification.}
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
Each retained coefficient is an estimated purchase per dollar of buyer
industry output. For each commodity, positive intermediate use is allocated
across industries according to their shares of commodity production.
The allocation includes comparable imports. It excludes used goods, scrap,
noncomparable imports and rest-of-world adjustments. Links are neither
observed bilateral contracts nor official BEA industry requirements.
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
\code{bea_industries} returns a data frame of character \code{id} and
\code{label}. \code{fake_economy} returns a circular-enabled
\code{\link{supply_chain}} specification with \code{seed} and
\code{economy}. The latter stores the initial year, aggregation, filters,
market table and supplier-to-buyer links. In the table, \code{full_bill}
includes all positive source coefficients, \code{bill} includes only
retained inputs and \code{unit_cost} is the synthetic reference cost.
These fields describe the initial draw throughout subsequent shocks.
}
\source{
\href{https://www.bea.gov/industry/input-output-accounts-data}{BEA input-output accounts},
via \href{https://github.com/USEPA/useeior/tree/083e41eb53073574b3fde2fe98a3f729dc8fafc8/data}{EPA's useeior data}.
See the \href{https://github.com/oligopod/vertical/blob/research/production-networks/data-raw/bea.md}{construction notes}.
}
\examples{
head(bea_industries())
x <- fake_economy(industries = c("111CA", "311FT"), n_firms = 2, seed = 11)
x$economy$links
chain_flows(x)$quantities
fit <- specify_model(x)
post <- simulate(fit, counterfactual(costs = c("111CA_P1" = .10)))
chain_state(post)$flows
}
\seealso{\code{\link{fake_network}}, \code{\link{supply_chain}}}
