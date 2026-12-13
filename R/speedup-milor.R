# miloR's calcNhoodDistance() calls the internal .calc_distance() once per
# neighbourhood. It computes the Euclidean distance between every ordered
# pair of cells with one R function call per pair (apply() inside lapply())
# and collects the pairs through a data frame per cell. The replacement
# computes one column of distances per cell with colSums(), which adds the
# squared differences in the same order and in the same long double
# accumulator as sum() (both run the dimensions in order and convert to
# double once), and passes the same triplets in the same order to
# Matrix::sparseMatrix(). Inputs other than a plain finite double matrix
# with at least two rows go to the original.

speedup_calc_distance_ok <- function(in.x) {
  if (!is.matrix(in.x) || typeof(in.x) != "double" || !is.null(attr(in.x, "class", exact = TRUE))) {
    return(FALSE)
  }
  if (!all(names(attributes(in.x)) %in% c("dim", "dimnames"))) {
    return(FALSE)
  }
  dims <- dim(in.x)
  if (dims[1L] < 2L || dims[2L] < 1L) {
    return(FALSE)
  }
  rows <- rownames(in.x)
  if (!is.null(rows) && (!is.character(rows) || anyNA(rows))) {
    return(FALSE)
  }
  all(is.finite(in.x)) && max(abs(in.x)) <= 1e100
}

speedup_make_calc_distance <- function(original) {
  force(original)
  function(in.x) {
    if (!speedup_calc_distance_ok(in.x)) {
      return(original(in.x))
    }
    n <- nrow(in.x)
    tx <- t(unname(in.x))
    dist <- unlist(lapply(seq_len(n), function(i) sqrt(colSums((tx - tx[, i])^2))), use.names = FALSE)
    Matrix::sparseMatrix(
      i = rep(seq_len(n), each = n),
      j = rep(seq_len(n), times = n),
      x = dist,
      dimnames = list(rownames(in.x), rownames(in.x)),
      repr = "T"
    )
  }
}

# calcNhoodDistance() itself takes the reduced dimensions out of the Milo
# object (reducedDim(), which validates the whole object) and scans the full
# table of neighbourhood members once per neighbourhood. The replacement
# takes the reduced dimensions out once and splits the member table by
# neighbourhood once, keeping each neighbourhood's members in the same order,
# then runs the same .calc_distance() call per neighbourhood. Calls that the
# original answers by computing a PCA, by an error or with a reduced.dim
# matrix go to the original.

speedup_nhood_distance_ok <- function(x, d, reduced.dim) {
  if (!methods::is(x, "Milo")) {
    return(FALSE)
  }
  dims <- SingleCellExperiment::reducedDimNames(x)
  if (length(dims) == 0L) {
    return(FALSE)
  }
  name <- if (is.null(reduced.dim)) "PCA" else reduced.dim
  if (!is.character(name) || length(name) != 1L || is.na(name) || !name %in% dims) {
    return(FALSE)
  }
  red <- SingleCellExperiment::reducedDim(x, name)
  is.matrix(red) && is.numeric(d) && length(d) == 1L && is.null(attributes(d)) &&
    is.finite(d) && d == round(d) && d >= 1 && d <= ncol(red) && ncol(miloR::nhoods(x)) >= 1L
}

speedup_make_calc_nhood_distance <- function(original) {
  force(original)
  function(x, d, reduced.dim = NULL, use.assay = "logcounts") {
    if (missing(d) || !speedup_nhood_distance_ok(x, d, reduced.dim)) {
      return(original(x = x, d = d, reduced.dim = reduced.dim, use.assay = use.assay))
    }
    ns <- asNamespace("miloR")
    calc_distance <- get(".calc_distance", envir = ns)
    members <- get("nhoods", envir = ns)(x)
    non.zero.nhoods <- get("which", envir = ns)(members != 0, arr.ind = TRUE)
    rows <- split(unname(non.zero.nhoods[, "row"]), factor(non.zero.nhoods[, "col"], levels = seq_len(ncol(members))))
    red <- get("reducedDim", envir = ns)(x, if (is.null(reduced.dim)) "PCA" else reduced.dim)
    nhood.dists <- sapply(seq_len(ncol(members)), function(X) calc_distance(red[rows[[X]], seq_len(d), drop = FALSE]))
    names(nhood.dists) <- get("nhoodIndex", envir = ns)(x)
    x <- get("nhoodDistances<-", envir = ns)(x, value = nhood.dists)
    x
  }
}
