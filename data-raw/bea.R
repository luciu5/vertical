# From the package root: Rscript data-raw/bea.R
# Optional BEA_CACHE points to an existing directory for the six pinned inputs.
# See bea.md for source, definitions, exclusions and interpretation.
revision <- "083e41eb53073574b3fde2fe98a3f729dc8fafc8"
base <- paste0("https://raw.githubusercontent.com/USEPA/useeior/", revision, "/data/")
cache <- Sys.getenv("BEA_CACHE", tempdir())
dest <- "inst/extdata"
dir.create(dest, recursive = TRUE, showWarnings = FALSE)

# Reject a stale cache or an unexpected mirror response before deserialization.
checksums <- c(
  Detail_IndustryCodeName_2017 = "e0527b2bc0d41ef6f39da5e537b55213",
  Detail_Make_2017_AfterRedef_17sch = "9966a21f7fe51f4c5c9e6e80bbcc349a",
  Detail_Use_2017_PRO_AfterRedef_17sch = "599d69644df99e273fca4f55428fcf80",
  Summary_IndustryCodeName_2017 = "fd2ebe50213a0217e2135b75c432f564",
  Summary_Make_2017_AfterRedef_17sch = "0acd7335eba1ab3af22628922803852b",
  Summary_Use_2017_PRO_AfterRedef_17sch = "54d7caa805f6385595d001fab1836a0c"
)

fetch <- function(level, table) {
  key <- paste(level, table, sep = "_")
  name <- paste0(key, ".rda")
  path <- file.path(cache, name)
  if (!file.exists(path)) download.file(paste0(base, name), path, mode = "wb")
  stopifnot(unname(tools::md5sum(path)) == checksums[[key]])
  data <- new.env(parent = emptyenv())
  stopifnot(identical(load(path, envir = data), key))
  data[[key]]
}

build <- function(level, count, exclude) {
  names <- fetch(level, "IndustryCodeName_2017")
  make <- as.matrix(fetch(level, "Make_2017_AfterRedef_17sch"))
  use <- as.matrix(fetch(level, "Use_2017_PRO_AfterRedef_17sch"))
  codes <- as.character(names[[1]])
  stopifnot(length(codes) == count, !anyDuplicated(codes),
            setequal(codes, head(rownames(make), -1L)),
            all(codes %in% colnames(use)))
  commodities <- head(colnames(make), -1L)
  stopifnot(setequal(setdiff(commodities, codes), exclude))
  commodities <- setdiff(commodities, exclude)
  M <- make[codes, commodities, drop = FALSE]
  U <- use[commodities, codes, drop = FALSE]
  total <- if (level == "Summary") "Total Industry Output" else "T008"
  output <- use[total, codes]
  stopifnot(all(is.finite(M)), all(is.finite(U)), all(M >= 0), all(output > 0),
            max(abs(output - make[codes, total])) <= 1)
  U[U < 0] <- 0
  # Allocate each commodity to industries in proportion to their production.
  # Sum over producing industries, avoiding rounding discrepancies in totals.
  totals <- colSums(M)
  stopifnot(all(totals > 0))
  shares <- sweep(M, 2L, totals, "/")
  A <- sweep(shares %*% U, 2L, output, "/")
  stopifnot(max(abs(colSums(A) - colSums(U) / output)) < 1e-12,
            identical(rownames(A), codes), identical(colnames(A), codes))
  idx <- which(A > 0, arr.ind = TRUE)
  tab <- data.frame(supplier = codes[idx[, 1]], buyer = codes[idx[, 2]],
                    coefficient = sprintf("%.10g", A[idx]))
  id <- tolower(level)
  con <- gzfile(file.path(dest, paste0("bea-", id, ".csv.gz")), "wt", compression = 9)
  on.exit(close(con))
  write.csv(tab, con, quote = FALSE, row.names = FALSE)
  message(id, ": ", nrow(tab), " positive links, max column total ", max(colSums(A)))
  data.frame(aggregation = id, code = codes, name = as.character(names[[2]]))
}

industries <- rbind(build("Summary", 71L, c("Used", "Other")),
                    build("Detail", 402L, c("S00401", "S00402", "S00300", "S00900")))
write.csv(industries, file.path(dest, "bea-industries.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")
