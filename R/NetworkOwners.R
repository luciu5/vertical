# Firm IDs are global across markets. Only the names of the vector identify
# products, so retain them for matching before coercing labels to strings.
.network_owner_labels <- function(x, field) {
  if (!is.null(dim(x)) || !(is.character(x) || is.factor(x) || is.numeric(x)) ||
      anyNA(x) || (is.numeric(x) && any(!is.finite(x))))
    stop(field, " requires a vector of nonmissing strings or finite numeric owner IDs")
  labels <- as.character(x)
  if (anyNA(labels) || any(!nzchar(trimws(labels))))
    stop(field, " requires nonempty owner IDs")
  labels
}

.network_owner_rows <- function(products, x, field, sparse = FALSE) {
  if ((!sparse || is.null(names(x))) && length(x) != nrow(products))
    stop(field, " requires one owner per product", if (sparse) " or named changes")
  if (is.null(names(x))) return(seq_len(nrow(products)))
  .sc_ids(names(x), products[["id"]], field)
}

.network_owners <- function(products, ownerPre = NULL) {
  if (!is.data.frame(products)) stop("Invalid product table")
  existing <- products[["owner"]]
  if (!is.null(existing))
    products$owner <- .network_owner_labels(existing, "products$owner")
  if (is.null(ownerPre)) return(products)

  owners <- .network_owner_labels(ownerPre, "ownerPre")
  rows <- .network_owner_rows(products, ownerPre, "ownerPre")
  if (!is.null(existing) && any(products$owner[rows] != owners))
    stop("ownerPre conflicts with products$owner")
  products$owner <- owners[order(rows)]
  products
}

.network_owner_change <- function(products, ownership) {
  owners <- .network_owner_labels(ownership, "ownership")
  rows <- .network_owner_rows(products, ownership, "ownership", sparse = TRUE)
  if (any(!products$active[rows])) stop("Inactive product in ownership")
  products$owner[rows] <- owners
  products
}
