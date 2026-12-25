.fake_by_market <- function(x, ids, field) {
  if (!is.null(dim(x))) stop(field, " must be a vector or list")
  if (!is.null(names(x))) {
    if (anyDuplicated(names(x)) || !setequal(names(x), ids))
      stop(field, " names must match the market IDs exactly")
    return(unname(x[ids]))
  }
  if (!is.list(x) && length(x) == 1L) return(rep(x, length(ids)))
  if (length(x) != length(ids)) stop(field, " requires one entry per market")
  x
}

.fake_counts <- function(x, field) {
  if (!is.numeric(x) || !is.null(dim(x)) || !length(x) ||
      any(!is.finite(x) | x < 1 | x != floor(x) | x > .Machine$integer.max))
    stop(field, " must contain positive integers")
  as.integer(x)
}

# Batch generators use consecutive seeds. Sample a separate series for each
# network so adjacent draws do not share all but one of their markets.
.fake_market_seeds <- function(seed, n) {
  old <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (is.null(old)) rm(".Random.seed", envir = .GlobalEnv)
    else assign(".Random.seed", old, envir = .GlobalEnv)
  })
  set.seed(seed)
  sample.int(2147483646L, n)
}

.fake_products <- function(ids, firms, counts, ownerPre, seed) {
  seeds <- .fake_market_seeds(seed, length(ids))
  if (is.list(ownerPre)) ownerPre <- .fake_by_market(ownerPre, ids, "ownerPre")
  rows <- lapply(seq_along(ids), function(i) {
    n <- firms[i]
    k <- .fake_counts(counts[[i]], "n_products")
    if (!length(k) %in% c(1L, n))
      stop("n_products requires one count or one per firm in ", ids[i])
    total <- if (length(k) == 1L) n * as.double(k) else sum(k)
    if (total >= .Machine$integer.max)
      stop("Too many products in ", ids[i])
    owners <- if (is.list(ownerPre)) .network_owner_labels(ownerPre[[i]], "ownerPre")
              else paste0(ids[i], "_F", seq_len(n))
    if (length(owners) != n || anyDuplicated(owners))
      stop("ownerPre requires one distinct ID per firm in ", ids[i])
    # The reference product anchors final demand but is not a network firm.
    draw <- antitrust::fake_market(
      n_firms = n, n_products = k, cost_rule = "uniform", cost_range = c(.5, .65),
      dirichlet_alpha = rep(5, total),
      outside_beta = c(4, 8), seed = seeds[i])
    d <- draw$products[!draw$products$reference_product, ]
    data.frame(id = paste0(ids[i], "_P", d$product_id), market = ids[i],
               owner = owners[d$firm_id], cost = d$cost, share = d$product_share)
  })
  p <- do.call(rbind, rows)
  if (!is.null(ownerPre) && !is.list(ownerPre)) {
    p$owner <- NULL
    p <- .network_owners(p, ownerPre)
    for (i in seq_along(ids)) {
      actual <- table(p$owner[p$market == ids[i]])
      expected <- rep_len(counts[[i]], firms[i])
      if (length(actual) != firms[i] || any(sort(as.numeric(actual)) != sort(expected)))
        stop("ownerPre conflicts with n_firms or n_products in ", ids[i])
    }
  }
  p
}

fake_network <- function(markets = NULL, n_firms = 3L, n_products = 1L,
                         ownerPre = NULL, seed = NULL) {
  if (is.null(markets))
    markets <- igraph::graph_from_edgelist(matrix(c("inputs", "retail"), ncol = 2))
  if (!inherits(markets, "igraph")) stop("markets must be a directed igraph")
  if (!igraph::vcount(markets)) stop("Supply at least one market")
  v <- igraph::vertex_attr(markets)
  if (anyNA(v[["outside"]])) {
    outside <- v[["outside"]]
    outside[is.na(outside)] <- TRUE
    markets <- igraph::set_vertex_attr(markets, "outside", value = outside)
  }
  m <- .network_graph_markets(markets)
  if (!igraph::is_simple(markets)) stop("Supply only one arc per market pair")
  final <- igraph::degree(markets, mode = "out") == 0
  if (any(!final & (!is.na(m$size) | !is.na(m$alpha))))
    stop("Only sink markets may supply size and alpha")
  m$size[final & is.na(m$size)] <- 1000
  m$alpha[final & is.na(m$alpha)] <- 1
  if (missing(n_firms) && !is.null(v[["n_firms"]])) n_firms <- v[["n_firms"]]
  if (missing(n_products) && !is.null(v[["n_products"]])) n_products <- v[["n_products"]]
  firms <- .fake_counts(.fake_by_market(n_firms, m$id, "n_firms"), "n_firms")
  if (nrow(m) == 1L && is.null(names(n_products)) && !is.list(n_products))
    n_products <- list(n_products)
  counts <- .fake_by_market(n_products, m$id, "n_products")
  if (any(final & !m$outside & firms == 1L))
    stop("Single-firm final markets require an outside option")
  if (is.null(seed)) seed <- sample.int(2147483646L, 1L)
  seed <- .fake_counts(seed, "seed")
  if (length(seed) != 1L || seed > 2147483646L)
    stop("seed must be a single integer between 1 and 2147483646")
  p <- .fake_products(m$id, firms, counts, ownerPre, seed)

  # Work forward so each starting quote covers its own purchased inputs.
  p$delta <- p$price <- p$sigma <- NA_real_
  p$nest <- NA_character_
  unit <- p$cost
  categories <- links <- list()
  elasticity <- 5
  parents <- igraph::degree(markets, mode = "in")
  for (i in as.integer(igraph::topo_sort(markets, mode = "out"))) {
    a <- which(p$market == m$id[i])
    s <- p$share[a]
    firm_share <- stats::ave(s, p$owner[a], FUN = sum)
    within <- s / firm_share
    if (final[i]) {
      outside <- 1 - sum(s)
      if (!m$outside[i]) firm_share <- firm_share / sum(s)
      price <- unit[a]
      if (!m$supply[i] %in% "auction2nd") {
        price <- price + 1 / (m$alpha[i] * (1 - firm_share))
        p$price[a] <- price
      }
      p$delta[a] <- log(s / outside) + m$alpha[i] * price
      if (m$demand[i] %in% "logit_nests") {
        p$nest[a] <- p$owner[a]
        p$sigma[a] <- .7
        p$delta[a] <- p$delta[a] - (1 - p$sigma[a]) * log(within)
      }
      next
    }

    # Equal CES expenditure shares across firms keep the initial markups
    # finite even when one firm offers many more products than the others.
    bargain <- m$supply[i] %in% "bargain"
    conduct <- if (bargain) "bargain" else if (firms[i] == 1L) "outside" else "posted"
    markup <- if (firms[i] == 1L) .2 else 1 / (elasticity * (1 - 1 / firms[i]))
    quote <- unit[a] / (1 - markup)
    weight <- within * quote^(elasticity - 1)
    weight <- weight / sum(weight)
    for (j in as.integer(igraph::neighbors(markets, i, mode = "out"))) {
      b <- which(p$market == m$id[j])
      requirement <- .3 / unname(parents[j])
      k <- length(links) + 1L
      categories[[k]] <- data.frame(product = p$id[b], category = m$id[i],
        model = "ces", requirement = requirement, elasticity = elasticity)
      seller <- rep(a, length(b))
      buyer <- rep(b, each = length(a))
      common <- p$owner[seller] == p$owner[buyer]
      price <- rep(quote, length(b))
      price[common] <- unit[seller[common]]
      terms <- ifelse(common, "internal", conduct)
      links[[k]] <- data.frame(input = p$id[seller], output = p$id[buyer],
        category = m$id[i], price = price, weight = rep(weight, length(b)),
        conduct = terms, power = ifelse(terms == "bargain", .5, NA_real_))
      terms_ces <- matrix(weight * price^(1 - elasticity), nrow = length(a))
      index <- colSums(terms_ces)^(1 / (1 - elasticity))
      unit[b] <- unit[b] + requirement * index
    }
  }
  p$share <- NULL
  if (!length(links)) {
    chain <- supply_chain(m, p)
  } else {
    e <- do.call(rbind, links)
    e$id <- paste0("E", seq_len(nrow(e)))
    e$control <- ifelse(e$conduct == "posted", e$input, e$id)
    chain <- supply_chain(m, p, do.call(rbind, categories), e)
  }
  chain$seed <- seed
  chain
}
