# Align invoices across topology changes. Missing quotes never enter an index.
.network_panel <- function(states, market = NULL, edge = NULL, tier = NULL) {
  sales <- lapply(states, .network_sales)
  all <- do.call(rbind, sales)
  if (!is.null(market)) .sc_ids(market, unique(all$market), "market")
  label <- function(s) paste0(ifelse(is.na(s$edge), "product:", "edge:"), s$id)
  rows <- all[!duplicated(label(all)), ]
  if (!is.null(market)) rows <- rows[rows$market %in% market, ]
  if (!is.null(edge)) {
    rows <- rows[!is.na(rows$edge), ]
    rows <- rows[.sc_ids(edge, rows$id, "edge"), ]
  } else if (!is.null(tier)) rows <- rows[is.na(rows$edge) == (tier == "down"), ]
  key <- label(rows)
  align <- function(field) {
    x <- do.call(cbind, lapply(sales, function(s) s[[field]][match(key, label(s))]))
    rownames(x) <- if (anyDuplicated(rows$id)) key else rows$id
    x
  }
  list(price = align("price"), quantity = align("quantity"), rows = rows)
}

.network_delta <- function(object, levels, market, party, index, edge = NULL,
                           aggregate = FALSE) {
  for (flag in list(levels, party, aggregate))
    if (!is.logical(flag) || length(flag) != 1L || is.na(flag))
      stop("Supply logical price index flags")
  total <- isTRUE(market) || party || aggregate
  if (identical(market, FALSE) || isTRUE(market)) market <- NULL
  panel <- .network_panel(.network_stages(object), market, edge)
  p <- panel$price
  q <- panel$quantity[, if (index == "paasche") 2L else 1L]
  use <- if (party) panel$rows$product %in% .network_merger(object)$parties else
    rep(TRUE, nrow(p))
  delta <- function(i) {
    before <- p[i, 1L]
    after <- p[i, 2L]
    if (total) {
      keep <- is.finite(before) & is.finite(after) & use[i] & q[i] > 0
      if (!any(keep)) return(NA_real_)
      before <- stats::weighted.mean(before[keep], q[i][keep])
      after <- stats::weighted.mean(after[keep], q[i][keep])
    }
    if (levels) after - before else (after - before) / ifelse(before > 0, before, NA_real_)
  }
  if (!is.null(edge)) return(delta(seq_len(nrow(p))))
  ids <- if (is.null(market)) object@post$chain$markets$id else market
  result <- lapply(stats::setNames(ids, ids), function(m) delta(which(panel$rows$market == m)))
  if (!is.null(market) && length(ids) == 1L) result[[1L]] else result
}

setMethod("calcPrices", "SupplyChainPath", function(object, ...)
  vertical_path_prices(object, ...))

setMethod("summary", "SupplyChainPath", function(object) {
  result <- callNextMethod()
  result$n_active <- vapply(object@results, function(r) {
    p <- r@post$chain$products
    sum(!is.na(p$delta) & p$id %in% r@post$chain$live)
  }, integer(1))
  result
})

setMethod("simulate", "SupplyChainPath", function(object, ownerPost = NULL, ...) {
  new("SupplyChainPath", callNextMethod())
})
