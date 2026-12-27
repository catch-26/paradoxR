# Every version switch for upstream packages lives here.

# Options renamed to a general name keep their old name as a fallback.
compat_option <- function(name, old, default) {
  getOption(name, getOption(old, default))
}

speedups_enabled <- function() {
  isTRUE(compat_option("paradoxR.speedups", "paradoxR.go_cache", TRUE))
}

ggplot2_has_no_scale_name <- function() {
  rlang::is_installed("ggplot2", version = "3.5.0")
}

compat_discrete_scale <- function(aesthetics, palette, ..., scale_name = "paradoxR") {
  if (ggplot2_has_no_scale_name()) {
    ggplot2::discrete_scale(aesthetics = aesthetics, palette = palette, ...)
  } else {
    ggplot2::discrete_scale(aesthetics = aesthetics, scale_name = scale_name, palette = palette, ...)
  }
}

# Replacements that copy or edit an upstream function's code ("ports") only
# apply where they were verified: the upstream function's fingerprint (its
# arguments and body, source references removed) must match, and the installed
# versions of every package the port relies on must match one verified set.
# Anything else keeps the original. Add verified versions; never remove them.

compat_fingerprint <- function(fun) {
  fun <- utils::removeSource(fun)
  rlang::hash(list(formals(fun), compat_code(body(fun))))
}

# Function objects inside a body (S4 methods hold their `.local` function
# that way) are replaced by their code, since a function's environment
# differs between sessions. Bodies without them come back unchanged.
compat_code <- function(expr) {
  if (missing(expr)) {
    return(quote(expr = ))
  }
  if (is.function(expr) && !is.primitive(expr)) {
    expr <- utils::removeSource(expr)
    return(call("function", formals(expr), compat_code(body(expr))))
  }
  if (is.call(expr)) {
    return(as.call(lapply(as.list(expr), compat_code)))
  }
  expr
}

compat_ports <- list(
  "bioc322-simplify" = list(
    fingerprint = "867bca878d6252679a0dbd948eae1c4e",
    versions = list(c(clusterProfiler = "4.18.4", GOSemSim = "2.36.0"))
  ),
  "bioc322-wang" = list(
    fingerprint = "ea47d9e4340fe166026b85cb3869c88b",
    versions = list(c(GOSemSim = "2.36.0"))
  ),
  "bioc322-computeic" = list(
    fingerprint = "77e11a73ae426235ad7da381348ec718",
    versions = list(c(GOSemSim = "2.36.0"))
  ),
  "bioc322-enricher" = list(
    fingerprint = "bd70cb4f6914f2dcf5800239b729a8b6",
    versions = list(c(DOSE = "4.4.0", clusterProfiler = "4.18.4"))
  ),
  "bioc323-simplify" = list(
    fingerprint = "a733138bef9b59a68e580664856e5b3e",
    versions = list(
      c(clusterProfiler = "4.20.3", GOSemSim = "2.38.3"),
      c(clusterProfiler = "4.22.0", GOSemSim = "2.40.0"),
      c(clusterProfiler = "4.22.1", GOSemSim = "2.40.0")
    )
  ),
  "bioc323-wang" = list(
    fingerprint = "a18168a3dd8ba96dd40c0c9c7ef19c18",
    versions = list(c(GOSemSim = "2.38.3"))
  ),
  "bioc323-offspring-idx" = list(
    fingerprint = "c5af08e67d404358c0314b7525055a38",
    versions = list(c(GOSemSim = "2.38.3"), c(GOSemSim = "2.40.0"))
  ),
  "bioc324-wang" = list(
    fingerprint = "74b83a6d1e4b6a91e5f03a0cdf22e5ff",
    versions = list(c(GOSemSim = "2.40.0"))
  ),
  "bioc324-computeic" = list(
    fingerprint = "e1a0ad9d90481db5f0448d354442eb86",
    versions = list(c(GOSemSim = "2.40.0"))
  ),
  "bioc324-getgodata-sql" = list(
    fingerprint = "fa69d228740fccbf4d4b7d0d0ec8adad",
    versions = list(
      c(clusterProfiler = "4.22.0", AnnotationDbi = "1.75.2"),
      c(clusterProfiler = "4.22.1", AnnotationDbi = "1.76.1")
    )
  ),
  "bioc323-getgodata-sql" = list(
    fingerprint = "4f0b93dc27b6947324cea4858a04793c",
    versions = list(c(clusterProfiler = "4.20.3", AnnotationDbi = "1.74.0"))
  ),
  "bioc322-getgodata-sql" = list(
    fingerprint = "6e8f2f19066acebe25a238d44533ce74",
    versions = list(c(clusterProfiler = "4.18.4", AnnotationDbi = "1.72.0"))
  ),
  "bioc322-deseq2-trimmed-cell" = list(
    fingerprint = "83e5bf9230d476a84c299768552a7b7b",
    versions = list(c(DESeq2 = "1.50.2"), c(DESeq2 = "1.52.0"), c(DESeq2 = "1.54.0"), c(DESeq2 = "1.54.1"), c(DESeq2 = "1.54.2"))
  ),
  "bioc322-deseq2-trimmed" = list(
    fingerprint = "c5e7ba5290a6e35567b894d43d0cf937",
    versions = list(c(DESeq2 = "1.50.2"), c(DESeq2 = "1.52.0"), c(DESeq2 = "1.54.0"), c(DESeq2 = "1.54.1"), c(DESeq2 = "1.54.2"))
  ),
  "bioc325-deseq2-masked-cooks" = list(
    fingerprint = "3bf64f53364778c809b1614f3cfe2859",
    versions = list(c(DESeq2 = "1.55.19"))
  ),
  "bioc322-sva-match-quantiles" = list(
    fingerprint = "51b06e595e50acfa16c29e83b0254ac8",
    versions = list(c(sva = "3.58.0"), c(sva = "3.60.0"), c(sva = "3.59.0"), c(sva = "3.62.1"))
  ),
  "bioc324-milor-calc-distance" = list(
    fingerprint = "18c1a1b87896d627a6859061ff56dab6",
    versions = list(c(miloR = "2.10.0"))
  ),
  "bioc324-milor-nhood-distance" = list(
    fingerprint = "7836ad7280f12f50c6316f5d66e49ab2",
    versions = list(c(miloR = "2.10.0"))
  )
)

# Stored results are used only on versions of the function's package where a
# reused result was checked identical() to the original in fresh sessions.
# Other versions run the original and store nothing. Each entry of
# resultcache_specs() lists its verified versions here; add versions, never
# remove them.
compat_results <- list(
  "seurat-findallmarkers" = c("5.5.1", "5.6.0", "6.0.0", "6.0.1"),
  "diffbind-dba-count" = c("3.20.0", "3.22.2", "3.24.0"),
  "seurat-runpca" = c("5.5.1", "5.6.0", "6.0.0", "6.0.1"),
  "seurat-runumap" = c("5.5.1", "5.6.0", "6.0.0", "6.0.1"),
  "seurat-findneighbors" = c("5.5.1", "5.6.0", "6.0.0", "6.0.1"),
  "seurat-sctransform" = c("5.5.1", "5.6.0", "6.0.0", "6.0.1"),
  "seurat-ccaintegration" = c("5.5.1", "5.6.0", "6.0.0", "6.0.1"),
  "seurat-rpcaintegration" = c("5.5.1", "5.6.0", "6.0.0", "6.0.1"),
  "seurat-jointpcaintegration" = c("5.5.1", "5.6.0", "6.0.0", "6.0.1"),
  "seurat-harmonyintegration" = c("5.5.1", "5.6.0", "6.0.0", "6.0.1"),
  "csaw-windowcounts" = c("1.44.0", "1.46.0", "1.48.0"),
  "csaw-regioncounts" = c("1.44.0", "1.46.0", "1.48.0"),
  "genomicalignments-summarizeoverlaps" = c("1.46.0", "1.48.0", "1.50.0"),
  "chipseeker-gettagmatrix" = c("1.46.1", "1.48.1", "1.50.0"),
  "enrichedheatmap-normalizetomatrix" = c("1.40.1", "1.42.0", "1.44.0"),
  "signac-featurematrix" = c("1.17.0", "1.17.1"),
  "gsva-gsva" = c("2.4.9", "2.6.15", "3.0.2", "3.0.5", "3.0.10", "3.0.14"),
  "sva-combatseq" = c("3.58.0", "3.60.0", "3.59.0", "3.62.1"),
  "deseq2-lfcshrink" = c("1.50.2", "1.52.0", "1.54.0", "1.54.1", "1.54.2"),
  "stats-hclust" = c("4.5.3", "4.6.1", "4.6.2"),
  "mass-kde2d" = "7.3.66",
  "scuttle-pooledsizefactors" = "1.24.0",
  "scuttle-calculatepooledfactors" = "1.24.0",
  "scrapper-runpca" = "1.8.0",
  "scrapper-runumap" = "1.8.0",
  "scrapper-runtsne" = "1.8.0",
  "scrapper-correctmnn" = "1.8.0",
  "scrapper-scoremarkers" = "1.8.0",
  "bluster-clusterrows-snn" = c("1.24.0", "1.24.1"),
  "bluster-clusterrows-knn" = c("1.24.0", "1.24.1"),
  "scater-calculatepca" = "1.42.0",
  "scater-calculatepca-any" = "1.42.0"
)

compat_installed_version <- function(pkg) {
  tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) NA_character_)
}

compat_port_applies <- function(port, fun) {
  entry <- compat_ports[[port]]
  if (is.null(entry) || !is.function(fun) || !identical(compat_fingerprint(fun), entry$fingerprint)) {
    return(FALSE)
  }
  any(vapply(entry$versions, function(set) {
    installed <- vapply(names(set), compat_installed_version, character(1))
    identical(unname(installed), unname(set))
  }, logical(1)))
}
