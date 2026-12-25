# Read codes as text even when a subset contains only numeric identifiers.
bea_industries <- function(aggregation = c("summary", "detail")) {
  aggregation <- match.arg(aggregation)
  file <- system.file("extdata", "bea-industries.csv", package = "vertical", mustWork = TRUE)
  x <- utils::read.csv(file, colClasses = "character", fileEncoding = "UTF-8")
  x <- x[x$aggregation == aggregation, c("code", "name")]
  names(x) <- c("id", "label")
  rownames(x) <- NULL
  x
}

.bea_inputs <- function(aggregation) {
  markets <- bea_industries(aggregation)
  file <- system.file("extdata", paste0("bea-", aggregation, ".csv.gz"),
                      package = "vertical", mustWork = TRUE)
  links <- utils::read.csv(file, colClasses = c("character", "character", "numeric"))
  links <- links[c("supplier", "buyer", "coefficient")]
  names(links) <- c("input", "output", "coefficient")
  list(markets = markets, links = links)
}
