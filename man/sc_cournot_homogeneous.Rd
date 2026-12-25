\name{sc_cournot_homogeneous}
\alias{sc_cournot_homogeneous}
\title{Conditional homogeneous Cournot with increasing outside supply}
\usage{
sc_cournot_homogeneous(Y, cost, intercept, slope)
}
\arguments{
\item{Y}{Fixed positive total input requirement in physical units.}
\item{cost}{Vector of nonnegative constant unit costs, one per independent
strategic supplier. Optional supplier names must be unique.}
\item{intercept}{Nonnegative intercept of inverse outside supply.}
\item{slope}{Positive slope of inverse outside supply, in price per unit.}
}
\description{
Solves a one-buyer quantity game for a homogeneous input with no duties
or tariffs. Outside suppliers sell the residual quantity \eqn{x_0} at
the common price \eqn{d = intercept + slope \times x_0}.
}
\details{
Each supplier holds rivals' quantities fixed. Its profit is a strictly
concave quadratic with derivative \eqn{d-c_i-slope \times x_i}.
The function solves all first order conditions together with market
clearing. Feasible deviations must leave a positive residual.
If the interior solution implies nonpositive outside supply or any
nonpositive strategic quantity, the function stops. It does not specify
rationing, excess supply or a price after outside supply vanishes.
}
\value{A list containing the common price \code{d}, strategic quantities
\code{x}, residual supply \code{outside}, price \code{derivative} with
respect to any strategic quantity, and strategic \code{profits}.}
\examples{
sc_cournot_homogeneous(Y = 16, cost = c(A = 2, B = 3),
                       intercept = 2, slope = 0.5)
}
\seealso{\code{\link{sc_cournot}} for differentiated inputs.}
