# Functions whose results paradoxR stores. Each entry names the function and
# says what its result depends on beyond its arguments:
#
# * `packages`: packages it may use that are not in its Depends, Imports or
#   LinkingTo (for example Suggests that change the result when installed);
# * `options`: regular expressions for option names it reads;
# * `files`: a function of the argument list returning the paths of every
#   file it reads, so that their content becomes part of the key;
# * `project`: a function of the argument list that replaces large objects by
#   the parts the function reads, so that changes elsewhere in the object do
#   not count as a change. It must keep everything the function can read;
#   when in doubt, keep more.
# * `bypass`: a function of the argument list that returns TRUE when the call
#   must not be cached, for example because its input is too small to be
#   worth hashing. It runs before anything else, on the arguments as passed.
# * `seed`: the name of the function's own seed argument. When it is set, the
#   function sets the random number state itself, so the state it was called
#   with is not part of the key.
# * `tables`: a function of the argument list returning the vectors that the
#   function passes to fastmatch::fmatch() as lookup tables, which gain a
#   hash attribute in place; a hit adds it the same way.
# * `restore`: a function of the value, the call frame, the caller's call
#   and the original function that puts back what the function takes from
#   the caller's own expressions (through substitute() or match.call()),
#   since the original is called with the argument names.
#
# S3 methods are patched where Seurat and others do the heavy work, so that
# the stored value is a plain result (a DimReduc, graphs, a model) rather
# than a whole object with parts the function never read.
#
# Only add functions that are slow, return the same value for the same inputs
# and have no side effects beyond messages, warnings, options and the random
# number state, and check them with identical() against the original.

resultcache_specs <- function() {
  list(
    "seurat-findallmarkers" = list(
      pkg = "Seurat",
      name = "FindAllMarkers",
      packages = c("SeuratObject", "presto", "limma", "MAST", "DESeq2", "glmGamPoi"),
      options = c("^Seurat\\.", "^future\\."),
      project = resultcache_seurat_markers_inputs
    ),
    "diffbind-dba-count" = list(
      pkg = "DiffBind",
      name = "dba.count",
      packages = character(),
      options = c("^DiffBind\\.", "^mc\\.cores$"),
      files = resultcache_dba_files
    ),
    "seurat-runpca" = list(
      pkg = "Seurat",
      name = "RunPCA.default",
      packages = "SeuratObject",
      options = "^Seurat\\.",
      seed = "seed.use"
    ),
    "seurat-runumap" = list(
      pkg = "Seurat",
      name = "RunUMAP.default",
      packages = "SeuratObject",
      options = c("^Seurat\\.", "^future\\."),
      seed = "seed.use",
      bypass = resultcache_umap_bypass
    ),
    "seurat-findneighbors" = list(
      pkg = "Seurat",
      name = "FindNeighbors.default",
      packages = "SeuratObject",
      options = c("^Seurat\\.", "^future\\."),
      bypass = function(args) isTRUE(args$cache.index) || !is.null(args$index)
    ),
    "seurat-sctransform" = list(
      pkg = "Seurat",
      name = "SCTransform.default",
      packages = c("SeuratObject", "glmGamPoi"),
      options = c("^Seurat\\.", "^future\\."),
      seed = "seed.use"
    ),
    "seurat-ccaintegration" = resultcache_seurat_integration("CCAIntegration"),
    "seurat-rpcaintegration" = resultcache_seurat_integration("RPCAIntegration"),
    "seurat-jointpcaintegration" = resultcache_seurat_integration("JointPCAIntegration"),
    "seurat-harmonyintegration" = resultcache_seurat_integration("HarmonyIntegration", "harmony"),
    "csaw-windowcounts" = list(
      pkg = "csaw",
      name = "windowCounts",
      packages = character(),
      options = character(),
      files = function(args) resultcache_bam_files(as.character(args$bam.files))
    ),
    "csaw-regioncounts" = list(
      pkg = "csaw",
      name = "regionCounts",
      packages = character(),
      options = character(),
      files = function(args) resultcache_bam_files(as.character(args$bam.files))
    ),
    "genomicalignments-summarizeoverlaps" = list(
      pkg = "GenomicAlignments",
      name = ".dispatchBamFiles",
      packages = character(),
      options = character(),
      files = function(args) resultcache_bam_files(unname(BiocGenerics::path(args$reads)))
    ),
    "chipseeker-gettagmatrix" = list(
      pkg = "ChIPseeker",
      name = "getTagMatrix",
      packages = "TxDb.Hsapiens.UCSC.hg19.knownGene",
      options = character(),
      files = resultcache_peak_file
    ),
    "enrichedheatmap-normalizetomatrix" = list(
      pkg = "EnrichedHeatmap",
      name = "normalizeToMatrix",
      packages = character(),
      options = character(),
      restore = resultcache_heatmap_names
    ),
    "signac-featurematrix" = list(
      pkg = "Signac",
      name = "FeatureMatrix",
      packages = character(),
      options = c("^future\\."),
      files = resultcache_fragment_files,
      project = resultcache_fragment_inputs,
      tables = resultcache_fragment_cells
    ),
    "gsva-gsva" = list(
      pkg = "GSVA",
      name = "gsva,gsvaParam",
      packages = character(),
      options = character(),
      bypass = function(args) !is.matrix(methods::slot(args$param, "exprData"))
    ),
    "sva-combatseq" = list(
      pkg = "sva",
      name = "ComBat_seq",
      packages = character(),
      options = character()
    ),
    "deseq2-lfcshrink" = list(
      pkg = "DESeq2",
      name = "lfcShrink",
      packages = c("apeglm", "ashr"),
      options = character(),
      project = resultcache_lfcshrink_inputs
    ),
    "stats-hclust" = list(
      pkg = "stats",
      name = "hclust",
      packages = character(),
      options = character(),
      bypass = function(args) !inherits(args$d, "dist") || attr(args$d, "Size") < 5000L,
      restore = resultcache_restore_call
    ),
    "mass-kde2d" = list(
      pkg = "MASS",
      name = "kde2d",
      packages = character(),
      options = character(),
      bypass = function(args) {
        n <- if (is.null(args$n)) 25 else args$n
        as.numeric(length(args$x)) * prod(rep_len(n, 2L)) < 2e8
      }
    ),
    "scuttle-pooledsizefactors" = list(
      pkg = "scuttle",
      name = "pooledSizeFactors,ANY",
      packages = character(),
      options = character(),
      bypass = function(args) !resultcache_in_memory(args$x) || !resultcache_in_memory(resultcache_without(args[["..."]], "BPPARAM"))
    ),
    "scuttle-calculatepooledfactors" = list(
      pkg = "scuttle",
      name = ".calculate_pooled_factors",
      packages = character(),
      options = character(),
      bypass = function(args) !resultcache_in_memory(resultcache_without(args, "BPPARAM"))
    ),
    "scrapper-runpca" = resultcache_scrapper("runPca"),
    "scrapper-runumap" = resultcache_scrapper("runUmap", bypass = resultcache_scrapper_neighbors_bypass),
    "scrapper-runtsne" = resultcache_scrapper("runTsne", bypass = resultcache_scrapper_neighbors_bypass),
    "scrapper-correctmnn" = resultcache_scrapper("correctMnn", bypass = resultcache_scrapper_neighbors_bypass),
    "scrapper-scoremarkers" = resultcache_scrapper("scoreMarkers"),
    "bluster-clusterrows-snn" = resultcache_bluster_graph("SNNGraphParam"),
    "bluster-clusterrows-knn" = resultcache_bluster_graph("KNNGraphParam"),
    "scater-calculatepca" = list(
      pkg = "scater",
      name = ".calculate_pca",
      packages = character(),
      options = "^BiocSingularParam\\.",
      bypass = resultcache_exact_pca_bypass
    ),
    "scater-calculatepca-any" = list(
      pkg = "scater",
      name = "calculatePCA,ANY",
      packages = character(),
      options = "^BiocSingularParam\\.",
      bypass = function(args) resultcache_exact_pca_bypass(c(list(x = args$x), args[["..."]]))
    )
  )
}

# Matrices held in memory: base matrices and vectors, Matrix classes and
# DelayedArray objects whose seeds are all held in memory. A file-backed
# seed (HDF5, TileDB, ...) would enter the key by its path only, and a
# delayed operation that holds a function would differ between sessions, so
# arguments with either are not stored.
resultcache_in_memory <- function(x, depth = 0L) {
  if (depth > 20L || is.environment(x) || typeof(x) %in% c("externalptr", "closure", "weakref")) {
    return(FALSE)
  }
  if (isS4(x)) {
    delayed <- methods::is(x, "DelayedOp") || methods::is(x, "DelayedArray")
    if (!delayed && isNamespaceLoaded("BiocGenerics") && methods::hasMethod(BiocGenerics::path, class(x))) {
      return(FALSE)
    }
    slots <- methods::slotNames(x)
    return(all(vapply(slots, function(slot) resultcache_in_memory(methods::slot(x, slot), depth + 1L), logical(1))))
  }
  if (is.list(x)) {
    return(all(vapply(x, resultcache_in_memory, logical(1), depth = depth + 1L)))
  }
  TRUE
}

resultcache_without <- function(args, drop) {
  if (is.null(names(args))) args else args[!names(args) %in% drop]
}

# scrapper's functions set their own random seeds in compiled code (with
# fixed defaults) and leave R's random number state alone.
resultcache_scrapper <- function(name, bypass = NULL) {
  list(
    pkg = "scrapper",
    name = name,
    packages = character(),
    options = character(),
    bypass = function(args) !resultcache_in_memory(resultcache_without(args, "BNPARAM")) || (!is.null(bypass) && isTRUE(bypass(args)))
  )
}

# Neighbour searches other than the default Annoy or the exact ones are
# not stored.
resultcache_scrapper_neighbors_bypass <- function(args) {
  param <- args$BNPARAM
  !is.null(param) && !class(param)[[1L]] %in% c("AnnoyParam", "KmknnParam", "VptreeParam", "ExhaustiveParam")
}

# Graph clustering with a function that does not draw random numbers;
# full = TRUE returns the graph, which holds an external pointer.
resultcache_bluster_graph <- function(param) {
  list(
    pkg = "bluster",
    name = paste0("clusterRows,ANY#", param),
    packages = character(),
    options = character(),
    bypass = function(args) {
      blusparam <- args$BLUSPARAM
      !methods::is(blusparam, param) || isTRUE(args$full) || !resultcache_in_memory(args$x) ||
        !methods::slot(blusparam, "cluster.fun") %in% c("walktrap", "fast_greedy") ||
        length(methods::slot(blusparam, "cluster.args")) > 0L ||
        !class(methods::slot(blusparam, "BNPARAM"))[[1L]] %in% c("KmknnParam", "VptreeParam", "ExhaustiveParam")
    }
  )
}

# Only the exact singular value decomposition: the default and the other
# decompositions draw from R's random numbers.
resultcache_exact_pca_bypass <- function(args) {
  param <- if (is.null(args$BSPARAM)) BiocSingular::bsparam() else args$BSPARAM
  !methods::is(param, "ExactParam") || !resultcache_in_memory(args$x) || !resultcache_in_memory(args$subset_row)
}

# lfcShrink() never reads the fitted dispersion function of the
# DESeqDataSet; it is a closure with a new environment on every DESeq() run,
# so only its attributes enter the key.
resultcache_lfcshrink_inputs <- function(args) {
  dds <- args$dds
  if (!methods::is(dds, "DESeqDataSet")) {
    return(args)
  }
  slots <- setdiff(methods::slotNames(dds), "dispersionFunction")
  fun <- methods::slot(dds, "dispersionFunction")
  args$dds <- c(
    list(class = class(dds), dispersion_function = if (is.function(fun)) attributes(utils::removeSource(fun)) else fun),
    lapply(stats::setNames(slots, slots), methods::slot, object = dds)
  )
  args
}

# Puts back the call that functions such as hclust() record with
# match.call(), as the caller wrote it.
resultcache_restore_call <- function(value, frame, call, original) {
  if (is.list(value) && !is.null(value$call)) {
    value$call <- match.call(original, call)
  }
  value
}

resultcache_seurat_integration <- function(name, packages = character()) {
  list(
    pkg = "Seurat",
    name = name,
    packages = c("SeuratObject", packages),
    options = c("^Seurat\\.", "^future\\.")
  )
}

# uwot is the only UMAP back end whose result is reproducible from R; a
# returned or reused model holds an Annoy index that cannot be stored.
resultcache_umap_bypass <- function(args) {
  method <- if (is.null(args$umap.method)) "uwot" else args$umap.method
  !identical(method, "uwot") || isTRUE(args$return.model) || !is.null(args$reduction.model)
}

# normalizeToMatrix() records the expressions passed as `signal` and
# `target`.
resultcache_heatmap_names <- function(value, frame, call, original) {
  if (inherits(value, "normalizedMatrix")) {
    attr(value, "signal_name") <- deparse(eval(quote(substitute(signal)), frame))
    attr(value, "target_name") <- deparse(eval(quote(substitute(target)), frame))
  }
  value
}

resultcache_peak_file <- function(args) {
  if (is.character(args$peak)) args$peak else character()
}

resultcache_fragment_list <- function(fragments) {
  if (methods::is(fragments, "Fragment") || !is.list(fragments) || identical(fragments$class, "Fragment")) {
    fragments <- list(fragments)
  }
  fragments
}

resultcache_fragment_files <- function(args) {
  paths <- unlist(lapply(resultcache_fragment_list(args$fragments), function(fragment) {
    if (methods::is(fragment, "Fragment")) methods::slot(fragment, "path") else if (is.list(fragment)) fragment$path else character()
  }))
  c(paths, paste0(paths, ".tbi"))
}

# The cell names of each fragment object, which FeatureMatrix() uses as a
# fastmatch::fmatch() table.
resultcache_fragment_cells <- function(args) {
  fragments <- Filter(function(fragment) methods::is(fragment, "Fragment"), resultcache_fragment_list(args$fragments))
  lapply(fragments, methods::slot, name = "cells")
}

# Fragment objects by their slots, with the hash attribute that
# fastmatch::fmatch() leaves on the cell names removed, since it holds an
# external pointer and does not change any result.
resultcache_fragment_inputs <- function(args) {
  strip <- function(fragment) {
    if (!methods::is(fragment, "Fragment")) {
      return(fragment)
    }
    slots <- methods::slotNames(fragment)
    values <- lapply(stats::setNames(slots, slots), methods::slot, object = fragment)
    attr(values$cells, ".match.hash") <- NULL
    c(list(class = "Fragment"), values)
  }
  fragments <- args$fragments
  args$fragments <- if (methods::is(fragments, "Fragment")) strip(fragments) else if (is.list(fragments)) lapply(fragments, strip) else fragments
  args
}

# The parts of a Seurat object that FindAllMarkers() and FindMarkers() read:
# cell names and identities, the assay (all layers) or the reduction tested,
# the metadata columns named in `group.by` and `latent.vars` (all metadata and
# reductions when `latent.vars` is set, since FetchData() can reach either),
# the cluster tree for `node`, and the logged commands (they read the
# normalisation method from them) without their time stamps.
resultcache_seurat_markers_inputs <- function(args) {
  object <- args$object
  if (!methods::is(object, "Seurat")) {
    return(args)
  }
  dots <- args[["..."]]
  reduction <- if (is.list(dots)) dots$reduction else NULL
  assay <- args$assay
  if (is.null(assay)) {
    assay <- SeuratObject::DefaultAssay(object)
  }
  meta <- methods::slot(object, "meta.data")
  latent <- if (is.list(dots)) dots$latent.vars else NULL
  columns <- intersect(unlist(c(args$group.by, latent)), colnames(meta))
  commands <- lapply(methods::slot(object, "commands"), function(command) {
    if (methods::is(command, "SeuratCommand")) {
      list(name = command@name, assay = command@assay.used, params = command@params)
    } else {
      command
    }
  })
  args$object <- list(
    class = class(object),
    version = as.character(methods::slot(object, "version")),
    cells = colnames(object),
    idents = SeuratObject::Idents(object),
    default_assay = assay,
    data = if (is.null(reduction)) object[[assay]] else object[[reduction]],
    meta = if (is.null(latent)) meta[, columns, drop = FALSE] else meta,
    reductions = if (is.null(latent)) NULL else methods::slot(object, "reductions"),
    tree = if (is.null(args$node)) NULL else SeuratObject::Tool(object, slot = "BuildClusterTree"),
    commands = commands
  )
  args
}

resultcache_bam_files <- function(paths) {
  paths <- paths[!is.na(paths) & nzchar(paths)]
  index <- c(paste0(paths, ".bai"), sub("\\.bam$", ".bai", paths), paste0(paths, ".csi"))
  c(paths, index[file.exists(index)])
}

resultcache_dba_files <- function(args) {
  dba <- args$DBA
  files <- character()
  if (is.list(dba) && is.matrix(dba$class)) {
    rows <- intersect(c("bamRead", "bamControl", "Spikein"), rownames(dba$class))
    files <- as.character(dba$class[rows, , drop = FALSE])
  }
  peaks <- args$peaks
  if (is.character(peaks)) {
    files <- c(files, peaks)
  }
  resultcache_bam_files(unique(files))
}
