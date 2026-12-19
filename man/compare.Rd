\name{compare}
\alias{compare}
\alias{comparison_data,VertBargBertLogit-method}
\title{Compare solved predictions}
\description{Use \code{\link[antitrust]{compare}} for side-by-side final predictions
from named results or changes from the initial state of one path.}
\details{Both tiers are reported separately. Use tier = "down" for final sales or tier = "up" for wholesale transactions. Do not sum linked quantities. Welfare appears only downstream.
Use \code{market = FALSE} for individual products. For within-object changes
supply \code{reference = "initial"} or \code{reference = "previous"}.
See \code{\link[antitrust]{compare}} for arguments and the result schema.}
