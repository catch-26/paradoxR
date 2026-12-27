# Stores the results of slow, deterministic analysis functions from other
# packages. A stored result is used only when every input matches: the
# argument values, the content of every input file the function reads, the
# installed versions of the package and everything it depends on, the R build
# and BLAS, the relevant options and, when the function draws random numbers,
# the random number state. A hit also replays the messages and warnings, the
# option changes and the random number state that the original call left.
# Functions are added as entries of resultcache_specs(). Calls made while a
# stored function runs (dba.count() calling summarizeOverlaps(), say) are not
# stored on their own, since the outer result already covers them.

resultcache_subdir <- "results"
resultcache_files_subdir <- "files"

resultcache_enabled <- function() {
  isTRUE(getOption("paradoxR.result_cache", TRUE)) && speedups_enabled()
}

# The packages that store results are loaded with paradoxR, so that the
# first stored or reused result does not load them in the middle of a call
# (loading qs2 also registers methods), which a stock call would not do.
resultcache_load_helpers <- function() {
  if (isTRUE(getOption("paradoxR.result_cache", TRUE))) {
    for (pkg in c("ps", "qs2")) {
      try(loadNamespace(pkg), silent = TRUE)
    }
  }
  invisible(NULL)
}

resultcache_min_seconds <- function() {
  getOption("paradoxR.result_cache_min_seconds", 2)
}

# A result is kept only when the call took at least this many times as long
# as hashing its inputs plus writing the result, which is about what a later
# hit costs.
resultcache_min_ratio <- function() {
  getOption("paradoxR.result_cache_min_ratio", 3)
}

resultcache_make <- function(id) {
  force(id)
  function(original) {
    wrapper <- original
    env <- new.env(parent = environment(original))
    env$resultcache_call <- resultcache_call
    env$resultcache_id <- id
    body(wrapper) <- quote(resultcache_call(resultcache_id, environment()))
    environment(wrapper) <- env
    wrapper
  }
}

resultcache_supplied <- function(original, frame) {
  arg_names <- setdiff(names(formals(original)), "...")
  arg_names[!vapply(
    arg_names,
    function(name) eval(call("missing", as.name(name)), frame),
    logical(1)
  )]
}

resultcache_original_call <- function(original, supplied, has_dots) {
  args <- stats::setNames(lapply(supplied, as.name), supplied)
  if (has_dots) {
    args <- c(args, list(quote(...)))
  }
  as.call(c(list(original), args))
}

resultcache_call <- function(id, frame) {
  spec <- resultcache_specs()[[id]]
  original <- gocache_original(spec$pkg, spec$name)
  if (is.null(original)) {
    original <- attr(sys.function(sys.parent()), "paradoxR_original")
  }
  supplied <- resultcache_supplied(original, frame)
  has_dots <- "..." %in% names(formals(original))
  call <- resultcache_original_call(original, supplied, has_dots)
  run <- function() eval(call, frame)
  caller <- sys.call(sys.parent())
  finish <- function(result) {
    value <- if (is.null(spec$restore)) result$value else spec$restore(result$value, frame, caller, original)
    if (result$visible) value else invisible(value)
  }
  if (isTRUE(gocache$resultcache_running)) {
    return(finish(withVisible(run())))
  }
  planned <- proc.time()[["elapsed"]]
  plan <- tryCatch(resultcache_plan(id, spec, original, frame, supplied, has_dots), error = function(e) NULL)
  if (is.null(plan)) {
    return(finish(withVisible(run())))
  }
  plan$hash_seconds <- proc.time()[["elapsed"]] - planned
  entry <- tryCatch(resultcache_lookup(plan), error = function(e) NULL)
  if (!is.null(entry)) {
    return(finish(withVisible(resultcache_replay(entry, plan$tables))))
  }
  gocache$resultcache_running <- TRUE
  on.exit(gocache$resultcache_running <- FALSE, add = TRUE)
  finish(withVisible(resultcache_record(plan, run)))
}

# TRUE when the installed version of the function's package is one where
# stored results were verified (compat_results).
resultcache_verified <- function(id, verified = compat_results) {
  spec <- resultcache_specs()[[id]]
  if (is.null(spec)) {
    return(FALSE)
  }
  installed <- compat_installed_version(spec$pkg)
  !is.na(installed) && installed %in% verified[[id]]
}

resultcache_plan <- function(id, spec, original, frame, supplied, has_dots) {
  if (!resultcache_enabled() || !rlang::is_installed("rlang", version = "1.3.0")) {
    return(NULL)
  }
  if (!resultcache_verified(id)) {
    return(NULL)
  }
  if (isNamespaceLoaded("targets") && isTRUE(tryCatch(targets::tar_active(), error = function(e) FALSE))) {
    return(NULL)
  }
  args <- mget(supplied, envir = frame)
  if (has_dots) {
    args <- c(args, list(... = eval(quote(list(...)), frame)))
  }
  if (!is.null(spec$bypass) && isTRUE(spec$bypass(args))) {
    return(NULL)
  }
  tables <- if (is.null(spec$tables)) list() else spec$tables(args)
  cache_maybe_sweep()
  if (!is.null(spec$project)) {
    args <- spec$project(args)
  }
  files <- if (is.null(spec$files)) character() else spec$files(args)
  args <- resultcache_stable(args)
  seeded <- !is.null(spec$seed) && resultcache_seeded(get(spec$seed, envir = frame))
  key <- rlang::hash(list(
    id = id,
    code = compat_fingerprint(original),
    packages = resultcache_versions(c(spec$pkg, spec$packages)),
    r = resultcache_platform(),
    options = resultcache_options(spec$options),
    args = args,
    missing = setdiff(setdiff(names(formals(original)), "..."), supplied),
    files = resultcache_file_ids(files)
  ))
  list(id = id, key = paste0(gsub("[^a-z0-9]", "", tolower(id)), "-", key), seeded = seeded, tables = tables)
}

# A function with its own seed argument sets the random number state itself,
# so its result does not depend on the state it was called with.
resultcache_seeded <- function(seed) {
  is.numeric(seed) && length(seed) == 1L && !is.na(seed)
}

# Replaces values that differ between sessions although they mean the same:
# package functions by their code, package and version, Bioconductor file
# handles by their paths and settings, annotation databases by their file
# content, and parallel back ends by their class (the functions stored give
# the same result on any back end). Other functions can call code that is not
# part of the key, so a call with one is not stored. A formula is keyed by its
# terms and the values its variables have in its environment, the only part
# of that environment a model frame can read.
resultcache_stable <- function(x) {
  if (inherits(x, "formula")) {
    env <- environment(x)
    vars <- all.vars(x)
    values <- if (is.environment(env)) {
      lapply(stats::setNames(vars, vars), function(var) get0(var, envir = env, inherits = TRUE))
    } else {
      list()
    }
    attr(x, ".Environment") <- NULL
    return(list(formula = unclass(x), class = class(x), values = resultcache_stable(values)))
  }
  if (is.function(x)) {
    if (is.primitive(x)) {
      return(list(primitive = deparse(x)))
    }
    env <- environment(x)
    if (!isNamespace(env)) {
      stop("function argument outside a package")
    }
    pkg <- unname(getNamespaceName(env))
    x <- utils::removeSource(x)
    return(list(fun = list(formals(x), body(x)), package = pkg, version = compat_installed_version(pkg)))
  }
  if (methods::is(x, "BiocParallelParam")) {
    return(list(class = class(x)))
  }
  if (methods::is(x, "RsamtoolsFile")) {
    fields <- setdiff(names(methods::getRefClass(class(x))$fields()), ".extptr")
    return(c(list(class = class(x)), lapply(stats::setNames(fields, fields), function(field) x[[field]])))
  }
  if (methods::is(x, "RsamtoolsFileList")) {
    return(list(class = class(x), files = lapply(as.list(x), resultcache_stable), names = names(x)))
  }
  if (methods::is(x, "AnnotationDb")) {
    return(list(
      class = class(x),
      file = resultcache_file_ids(AnnotationDbi::dbfile(x)),
      metadata = AnnotationDbi::metadata(x)
    ))
  }
  if (is.list(x) && !is.object(x)) {
    x[] <- lapply(x, resultcache_stable)
  }
  x
}

# Keys a function created inside a call of a package function, such as the
# fitted dispersion trend of a DESeqDataSet, by its code, its attributes and
# the value of every name its code can look up between its own environment and
# the package namespace. The namespace itself is keyed by package and version.
# An environment among those values, such as the one a locfit() fit keeps, is
# keyed by everything it holds. `seen` lists the functions and environments
# already covered, so that one that contains itself is keyed once.
# Anything that could read more than that, or that differs between sessions
# (pointers, S4 objects, functions and environments from outside a package,
# code that looks up names while it runs), is an error, so the call is not
# stored.
resultcache_closure <- function(fun, seen = new.env(parent = emptyenv())) {
  if (is.primitive(fun) || isNamespace(environment(fun))) {
    return(resultcache_stable(fun))
  }
  fun <- utils::removeSource(fun)
  before <- resultcache_seen(fun, seen)
  if (!is.null(before)) {
    return(before)
  }
  used <- setdiff(c(resultcache_symbols(formals(fun)), resultcache_symbols(body(fun))), "")
  if (any(used %in% resultcache_dynamic_lookups)) {
    stop("function looks up names while it runs")
  }
  values <- list()
  env <- environment(fun)
  left <- setdiff(used, names(formals(fun)))
  while (!isNamespace(env)) {
    resultcache_check_env(env)
    found <- sort(left[vapply(left, exists, logical(1), envir = env, inherits = FALSE)], method = "radix")
    values[found] <- lapply(found, function(name) list(resultcache_closure_value(get(name, envir = env), seen)))
    left <- setdiff(left, found)
    env <- parent.env(env)
  }
  list(
    fun = list(formals(fun), body(fun)),
    values = values,
    attributes = lapply(attributes(fun), resultcache_closure_value, seen = seen),
    package = resultcache_namespace_id(env)
  )
}

resultcache_check_env <- function(env) {
  if (identical(env, globalenv()) || identical(env, emptyenv())) {
    stop("value from outside a package")
  }
}

resultcache_namespace_id <- function(env) {
  pkg <- unname(getNamespaceName(env))
  list(package = pkg, version = compat_installed_version(pkg))
}

# NULL the first time `x` is seen, afterwards its position in the order seen.
resultcache_seen <- function(x, seen) {
  for (i in seq_along(seen$items)) {
    if (identical(seen$items[[i]], x)) {
      return(list(seen = i))
    }
  }
  seen$items <- c(seen$items, list(x))
  NULL
}

resultcache_dynamic_lookups <- c(
  "get", "get0", "mget", "exists", "eval", "evalq", "eval.parent", "do.call", "match.fun", "environment",
  "parent.frame", "parent.env", "as.environment", "globalenv", "sys.function", "sys.call", "sys.frame", "assign", "<<-"
)

resultcache_symbols <- function(expr) {
  if (missing(expr)) {
    return(character())
  }
  if (is.symbol(expr)) {
    return(as.character(expr))
  }
  if (is.call(expr) || is.pairlist(expr)) {
    return(unlist(lapply(as.list(expr), resultcache_symbols), use.names = FALSE))
  }
  character()
}

resultcache_closure_value <- function(x, seen = new.env(parent = emptyenv())) {
  if (is.function(x)) {
    return(resultcache_closure(x, seen))
  }
  if (is.environment(x)) {
    return(resultcache_closure_env(x, seen))
  }
  if (isS4(x) || typeof(x) %in% c("externalptr", "weakref")) {
    stop("value that differs between sessions")
  }
  if (inherits(x, "formula")) {
    return(resultcache_stable(x))
  }
  if (!is.list(x)) {
    return(x)
  }
  list(
    values = lapply(unname(unclass(x)), resultcache_closure_value, seen = seen),
    attributes = lapply(attributes(x), resultcache_closure_value, seen = seen)
  )
}

resultcache_closure_env <- function(env, seen) {
  if (isNamespace(env)) {
    return(resultcache_namespace_id(env))
  }
  resultcache_check_env(env)
  before <- resultcache_seen(env, seen)
  if (!is.null(before)) {
    return(before)
  }
  names <- sort(ls(env, all.names = TRUE, sorted = FALSE), method = "radix")
  list(
    values = lapply(stats::setNames(names, names), function(name) resultcache_closure_value(get(name, envir = env), seen)),
    parent = resultcache_closure_env(parent.env(env), seen)
  )
}

resultcache_platform <- function() {
  list(
    version = R.version$version.string,
    platform = R.version$platform,
    blas = tryCatch(extSoftVersion()[["BLAS"]], error = function(e) NA_character_),
    lapack = tryCatch(La_library(), error = function(e) NA_character_),
    lapack_version = tryCatch(La_version(), error = function(e) NA_character_)
  )
}

resultcache_options <- function(patterns) {
  if (length(patterns) == 0L) {
    return(list())
  }
  all <- options()
  keep <- Reduce(`|`, lapply(patterns, grepl, x = names(all)), FALSE)
  all <- all[keep]
  all[order(names(all))]
}

# Installed versions of the packages and everything they depend on (Depends,
# Imports, LinkingTo), read from the installed DESCRIPTION files once per
# session. Packages that are not installed count as NA, so installing one
# (for example presto for Seurat) changes the key.
# R's base packages, which come with R and share its version. A fixed list,
# since installed.packages() leaves cache files in the session's temporary
# directory, which the original call would not.
resultcache_base_packages <- c(
  "base", "compiler", "datasets", "graphics", "grDevices", "grid", "methods",
  "parallel", "splines", "stats", "stats4", "tcltk", "tools", "utils"
)

resultcache_versions <- function(packages) {
  id <- paste(sort(unique(packages)), collapse = ",")
  if (is.null(gocache$versions)) {
    gocache$versions <- list()
  }
  if (!is.null(gocache$versions[[id]])) {
    return(gocache$versions[[id]])
  }
  seen <- character()
  queue <- unique(packages)
  base <- c("R", resultcache_base_packages)
  while (length(queue) > 0L) {
    pkg <- queue[[1L]]
    queue <- queue[-1L]
    if (pkg %in% seen || pkg %in% base) {
      next
    }
    seen <- c(seen, pkg)
    desc <- suppressWarnings(utils::packageDescription(pkg, fields = c("Depends", "Imports", "LinkingTo")))
    if (!is.list(desc)) {
      next
    }
    deps <- unlist(lapply(desc, function(field) {
      if (is.null(field) || is.na(field)) return(character())
      trimws(sub("\\(.*", "", strsplit(field, ",")[[1L]]))
    }))
    queue <- c(queue, setdiff(deps[nzchar(deps)], seen))
  }
  seen <- sort(seen)
  versions <- stats::setNames(vapply(seen, compat_installed_version, character(1)), seen)
  gocache$versions[[id]] <- versions
  versions
}

resultcache_path <- function(key) {
  file.path(gocache_dir(), resultcache_subdir, paste0(key, ".qs2"))
}

resultcache_read <- function(key) {
  path <- resultcache_path(key)
  if (!file.exists(path)) {
    return(NULL)
  }
  drop <- function(condition) {
    try(unlink(path), silent = TRUE)
    NULL
  }
  value <- tryCatch(
    qs2::qs_read(path, validate_checksum = TRUE),
    error = drop,
    warning = drop
  )
  if (!is.null(value)) {
    cache_touch(path)
  }
  value
}

resultcache_write <- function(key, value) {
  fs <- cache_fs()
  if (is.null(fs) || cache_is_network(fs)) {
    return(invisible(FALSE))
  }
  path <- resultcache_path(key)
  dir <- dirname(path)
  tmp <- character()
  ok <- tryCatch({
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    if (!cache_make_room(as.numeric(utils::object.size(value)))) {
      cache_note_once(
        "floor",
        "paradoxR: not storing results this session; the disk is close to its free-space limit."
      )
      stop("not enough free disk space")
    }
    tmp <- tempfile("result-", tmpdir = dir, fileext = ".tmp")
    qs2::qs_save(value, tmp)
    gocache_move(tmp, cache_pin(path))
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!isTRUE(ok)) {
    try(unlink(tmp), silent = TRUE)
  }
  invisible(isTRUE(ok))
}

resultcache_rng_key <- function(key, seed) {
  paste0(key, "-", rlang::hash(seed))
}

resultcache_lookup <- function(plan) {
  entry <- resultcache_read(plan$key)
  if (!is.null(entry) && isTRUE(entry$rng_dependent)) {
    entry <- resultcache_read(resultcache_rng_key(plan$key, resultcache_seed()))
  }
  if (!is.null(entry) && !identical(entry$format, 2L)) {
    return(NULL)
  }
  entry
}

resultcache_seed <- function() {
  get0(".Random.seed", envir = globalenv(), inherits = FALSE)
}

resultcache_set_seed <- function(seed) {
  if (is.null(seed)) {
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  } else {
    assign(".Random.seed", seed, envir = globalenv())
  }
}

resultcache_condition <- function(condition, type) {
  call <- conditionCall(condition)
  if (!is.null(call) && utils::object.size(call) > 10000) {
    call <- NULL
  }
  list(type = type, message = conditionMessage(condition), class = class(condition), call = call)
}

# Runs the original and records everything a hit has to repeat: printed
# output, text written to the console's error stream (progress bars) and
# conditions in the order they happened, whether the value was visible, the
# option changes, the packages the call loaded or attached, and the random
# number state.
resultcache_record <- function(plan, run) {
  recorded <- resultcache_run_recorded(run, plan$tables)
  result <- recorded$result
  value <- result$value
  if (recorded$seconds < resultcache_min_seconds()) {
    return(if (result$visible) value else invisible(value))
  }
  rng_dependent <- !isTRUE(plan$seeded) && !identical(recorded$seed_before, recorded$seed_after)
  seed_before <- recorded$seed_before
  entry <- resultcache_entry(recorded, rng_dependent = rng_dependent, seeded = isTRUE(plan$seeded))
  try({
    key <- if (rng_dependent) resultcache_rng_key(plan$key, seed_before) else plan$key
    started <- proc.time()[["elapsed"]]
    written <- resultcache_write(key, entry)
    cost <- max((proc.time()[["elapsed"]] - started) + plan$hash_seconds, 0.01)
    if (isTRUE(written)) {
      if (recorded$seconds < resultcache_min_ratio() * cost) {
        unlink(resultcache_path(key))
      } else if (rng_dependent) {
        resultcache_write(plan$key, list(format = 2L, rng_dependent = TRUE))
      }
    }
  }, silent = TRUE)
  if (result$visible) value else invisible(value)
}

# Lazily created package state that a stock call can leave behind and that
# a hit has to create the same way: each entry says whether the state exists
# and creates it through the package's own functions.
resultcache_states <- function() {
  list(
    "biocparallel-registry" = list(
      exists = function() {
        isNamespaceLoaded("BiocParallel") &&
          length(get(".registry", envir = asNamespace("BiocParallel"))$bpparams) > 0L
      },
      create = function() invisible(BiocParallel::registered())
    ),
    "cli-default-app" = list(
      exists = function() {
        isNamespaceLoaded("cli") && length(get("cliappenv", envir = asNamespace("cli"))$stack) > 0L
      },
      create = function() invisible(cli::start_app(.auto_close = FALSE))
    ),
    "tidyselect-vars" = list(
      exists = function() {
        isNamespaceLoaded("tidyselect") &&
          exists("selected", envir = get("vars_env", envir = asNamespace("tidyselect")), inherits = FALSE)
      },
      create = function() invisible(tidyselect::eval_select(quote(NULL), data.frame()))
    )
  )
}

# Package counters a stock call advances, such as the number of futures
# created so far: a miss records how far each moved and a hit moves it as far.
resultcache_counters <- function() {
  list(
    "future-counter" = list(
      read = function() {
        if (!isNamespaceLoaded("future")) return(NULL)
        get0("futureCounter", envir = get(".package", envir = asNamespace("future")), inherits = FALSE)
      },
      add = function(n) {
        env <- get(".package", envir = asNamespace("future"))
        assign("futureCounter", get0("futureCounter", envir = env, inherits = FALSE, ifnotfound = 0L) + n, envir = env)
      }
    )
  )
}

# Package environments where a stock call can leave new entries that change
# later calls, such as rlang's record of messages shown once per session: a
# miss records the entries it added and a hit adds those still missing.
resultcache_registries <- function() {
  list(
    "rlang-message-frequency" = function() resultcache_package_env("rlang", "message_freq_env"),
    "gsva-global" = function() resultcache_package_env("GSVA", "gsva_global")
  )
}

resultcache_package_env <- function(pkg, name) {
  if (!isNamespaceLoaded(pkg)) {
    return(NULL)
  }
  env <- get0(name, envir = asNamespace(pkg), inherits = FALSE)
  if (is.environment(env)) env else NULL
}

resultcache_registry_names <- function() {
  lapply(resultcache_registries(), function(registry) {
    env <- tryCatch(registry(), error = function(e) NULL)
    if (is.null(env)) NULL else ls(env, all.names = TRUE)
  })
}

resultcache_registry_added <- function(before) {
  added <- list()
  registries <- resultcache_registries()
  for (name in names(registries)) {
    env <- tryCatch(registries[[name]](), error = function(e) NULL)
    if (is.null(env)) next
    new <- setdiff(ls(env, all.names = TRUE), before[[name]])
    if (length(new) > 0L) {
      added[[name]] <- mget(new, envir = env)
    }
  }
  added
}

resultcache_counter_read <- function() {
  lapply(resultcache_counters(), function(counter) tryCatch(counter$read(), error = function(e) NULL))
}

resultcache_counter_moves <- function(before, after) {
  moves <- list()
  for (name in names(after)) {
    if (is.numeric(after[[name]]) && length(after[[name]]) == 1L) {
      from <- if (is.numeric(before[[name]]) && length(before[[name]]) == 1L) before[[name]] else 0L
      if (!identical(after[[name]], from)) {
        moves[[name]] <- after[[name]] - from
      }
    }
  }
  moves
}

resultcache_state_check <- function() {
  vapply(resultcache_states(), function(state) isTRUE(tryCatch(state$exists(), error = function(e) FALSE)), logical(1))
}

# Lookup tables of the arguments that fastmatch::fmatch() gives a hash
# attribute in place. A miss records which of them gained one, and a hit
# builds it on the same objects.
resultcache_hashed_tables <- function(tables) {
  vapply(tables, function(table) !is.null(attr(table, ".match.hash")), logical(1))
}

resultcache_hash_tables <- function(tables, which) {
  for (i in which[which <= length(tables)]) {
    if (is.null(attr(tables[[i]], ".match.hash")) && requireNamespace("fastmatch", quietly = TRUE)) {
      fastmatch::fmatch(tables[[i]][1L], tables[[i]])
    }
  }
  invisible()
}

resultcache_run_recorded <- function(run, tables = list()) {
  hashed_before <- resultcache_hashed_tables(tables)
  states_before <- resultcache_state_check()
  counters_before <- resultcache_counter_read()
  registries_before <- resultcache_registry_names()
  seed_before <- resultcache_seed()
  options_before <- options()
  namespaces_before <- loadedNamespaces()
  search_before <- search()
  capture <- resultcache_capture()
  on.exit(capture$close(), add = TRUE)
  started <- proc.time()[["elapsed"]]
  result <- withCallingHandlers(
    withVisible(run()),
    message = function(m) capture$condition(m, "message"),
    warning = function(w) capture$condition(w, "warning")
  )
  events <- capture$finish()
  options_after <- options()
  changed <- union(names(options_before), names(options_after))
  changed <- changed[!vapply(changed, function(n) identical(options_before[[n]], options_after[[n]]), logical(1))]
  list(
    result = result,
    events = events,
    namespaces = setdiff(loadedNamespaces(), namespaces_before),
    attached = setdiff(search(), search_before),
    options = stats::setNames(lapply(changed, function(n) options_after[[n]]), changed),
    seed_before = seed_before,
    seed_after = resultcache_seed(),
    seconds = proc.time()[["elapsed"]] - started,
    states = names(which(resultcache_state_check() & !states_before)),
    counters = resultcache_counter_moves(counters_before, resultcache_counter_read()),
    registries = resultcache_registry_added(registries_before),
    tables = which(resultcache_hashed_tables(tables) & !hashed_before)
  )
}

resultcache_entry <- function(recorded, rng_dependent, seeded = FALSE) {
  list(
    format = 2L,
    value = recorded$result$value,
    visible = recorded$result$visible,
    events = recorded$events,
    namespaces = recorded$namespaces,
    attached = recorded$attached,
    rng_dependent = rng_dependent,
    seeded = seeded,
    seed = recorded$seed_after,
    options = recorded$options,
    states = recorded$states,
    counters = recorded$counters,
    registries = recorded$registries,
    tables = recorded$tables,
    seconds = recorded$seconds
  )
}

# Copies what the original call prints while it still reaches the console:
# standard output through a split sink, the error stream through a message
# sink whose text is passed on at every condition and at the end. A
# condition's own printed text is recognised and dropped, since replaying
# the condition prints it again.
resultcache_capture <- function() {
  paths <- c(output = tempfile("paradoxR-output-"), console = tempfile("paradoxR-console-"))
  output <- file(paths[["output"]], open = "w")
  console <- file(paths[["console"]], open = "w")
  previous <- sink.number(type = "message")
  target <- if (previous == 2L) stderr() else getConnection(previous)
  sink(output, split = TRUE)
  sink(console, type = "message")
  open <- TRUE
  offsets <- c(output = 0, console = 0)
  events <- list()
  read_new <- function(which, con) {
    flush(con)
    size <- file.size(paths[[which]])
    if (is.na(size) || size <= offsets[[which]]) {
      return("")
    }
    bytes <- readBin(paths[[which]], "raw", size)
    text <- rawToChar(bytes[(offsets[[which]] + 1):size])
    offsets[[which]] <<- size
    if (.Platform$OS.type == "windows") {
      text <- gsub("\r\n", "\n", text, fixed = TRUE)
    }
    text
  }
  add <- function(event) events[[length(events) + 1L]] <<- event
  pass_on <- function(text) {
    if (previous == 2L) {
      sink(type = "message")
      on.exit(sink(console, type = "message"))
      cat(text, file = stderr())
    } else {
      cat(text, file = target)
    }
  }
  take <- function() {
    previous_event <- length(events)
    text <- read_new("output", output)
    if (nzchar(text)) {
      add(list(type = "output", text = text))
    }
    text <- read_new("console", console)
    if (!nzchar(text)) {
      return(invisible())
    }
    pass_on(text)
    last <- if (previous_event > 0L) events[[previous_event]] else NULL
    if (!is.null(last) && last$type %in% c("message", "warning") && !isTRUE(last$printed)) {
      printed <- resultcache_printed(last, text)
      if (printed > 0L) {
        events[[previous_event]]$printed <<- TRUE
        events[[previous_event]]$immediate <<- identical(last$type, "warning")
        text <- substring(text, printed + 1L)
      }
    }
    if (nzchar(text)) {
      add(list(type = "console", text = text))
    }
    invisible()
  }
  close_all <- function() {
    if (!open) {
      return(invisible())
    }
    try(take(), silent = TRUE)
    open <<- FALSE
    sink()
    if (previous == 2L) sink(type = "message") else sink(target, type = "message")
    close(output)
    close(console)
    unlink(paths)
    invisible()
  }
  list(
    condition = function(condition, type) {
      take()
      add(resultcache_condition(condition, type))
    },
    finish = function() {
      close_all()
      events
    },
    close = close_all
  )
}

# The number of characters at the start of `text` that R printed for the
# condition itself: the message, or an immediately printed warning.
resultcache_printed <- function(event, text) {
  if (identical(event$type, "message")) {
    return(if (startsWith(text, event$message)) nchar(event$message) else 0L)
  }
  if (!startsWith(text, "Warning")) {
    return(0L)
  }
  at <- regexpr(event$message, text, fixed = TRUE)
  if (at < 0L) {
    return(0L)
  }
  end <- as.integer(at) + nchar(event$message) - 1L
  if (identical(substr(text, end + 1L, end + 1L), "\n")) end + 1L else end
}

resultcache_replay <- function(entry, tables = list()) {
  for (ns in entry$namespaces) {
    try(loadNamespace(ns), silent = TRUE)
  }
  for (pkg in rev(sub("^package:", "", entry$attached[startsWith(entry$attached, "package:")]))) {
    try(suppressPackageStartupMessages(library(pkg, character.only = TRUE)), silent = TRUE)
  }
  states <- resultcache_states()
  for (name in intersect(entry$states, names(states))) {
    if (!isTRUE(tryCatch(states[[name]]$exists(), error = function(e) TRUE))) {
      try(states[[name]]$create(), silent = TRUE)
    }
  }
  registries <- resultcache_registries()
  for (name in intersect(names(entry$registries), names(registries))) {
    try({
      env <- registries[[name]]()
      added <- entry$registries[[name]]
      for (key in names(added)) {
        if (is.environment(env) && !exists(key, envir = env, inherits = FALSE)) {
          assign(key, added[[key]], envir = env)
        }
      }
    }, silent = TRUE)
  }
  if (length(entry$tables) > 0L) {
    try(resultcache_hash_tables(tables, entry$tables), silent = TRUE)
  }
  counters <- resultcache_counters()
  for (name in intersect(names(entry$counters), names(counters))) {
    try(counters[[name]]$add(entry$counters[[name]]), silent = TRUE)
  }
  if (length(entry$options) > 0L) {
    options(entry$options)
  }
  for (event in entry$events) {
    if (identical(event$type, "output")) {
      cat(event$text)
    } else if (identical(event$type, "console")) {
      cat(event$text, file = stderr())
    } else if (identical(event$type, "warning")) {
      signal <- structure(class = event$class, list(message = event$message, call = event$call))
      if (isTRUE(event$immediate)) {
        old <- options(warn = max(1L, getOption("warn", 0L)))
        on.exit(options(old), add = TRUE)
        warning(signal)
        options(old)
      } else {
        warning(signal)
      }
    } else {
      message(structure(class = event$class, list(message = event$message, call = event$call)))
    }
  }
  if (isTRUE(entry$rng_dependent) || isTRUE(entry$seeded)) {
    resultcache_set_seed(entry$seed)
  }
  if (isFALSE(entry$visible)) invisible(entry$value) else entry$value
}

# Content fingerprints of input files. A file's content hash is reused while
# its path, size and modification time are unchanged; files modified in the
# last two seconds are always hashed again, since coarse file system
# timestamps cannot tell such edits apart.
resultcache_file_ids <- function(paths) {
  paths <- unique(paths[!is.na(paths) & nzchar(paths)])
  if (length(paths) == 0L) {
    return(list())
  }
  ids <- lapply(paths, resultcache_file_id)
  ids[order(vapply(ids, `[[`, character(1), "path"))]
}

resultcache_file_id <- function(path) {
  full <- normalizePath(path, winslash = "/", mustWork = FALSE)
  info <- file.info(full, extra_cols = FALSE)
  if (is.na(info$size) || isTRUE(info$isdir)) {
    return(list(path = full, size = NA_real_, hash = NA_character_))
  }
  mtime <- as.numeric(info$mtime)
  manifest <- file.path(gocache_dir(), resultcache_files_subdir, paste0(rlang::hash(full), ".rds"))
  known <- tryCatch(if (file.exists(manifest)) readRDS(manifest) else NULL, error = function(e) NULL)
  settled <- as.numeric(Sys.time()) - mtime > 2
  if (settled && is.list(known) && identical(known$path, full) &&
      identical(known$size, info$size) && identical(known$mtime, mtime)) {
    cache_touch(manifest)
    return(list(path = full, size = info$size, hash = known$hash))
  }
  hash <- rlang::hash_file(full)
  if (settled) {
    try({
      dir.create(dirname(manifest), recursive = TRUE, showWarnings = FALSE)
      tmp <- tempfile("file-", tmpdir = dirname(manifest), fileext = ".tmp")
      saveRDS(list(path = full, size = info$size, mtime = mtime, hash = hash), tmp)
      gocache_move(tmp, cache_pin(manifest))
    }, silent = TRUE)
  }
  list(path = full, size = info$size, hash = hash)
}
