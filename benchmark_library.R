# The index is read once per app process. File contents are loaded only on demand.
read_benchmark_library <- function(root = getOption("mcarptif.library_dir", "library")) {
  empty <- list(root = normalizePath(root, mustWork = FALSE), instances = list(), solutions = list(), error = NULL)
  if (!file.exists(file.path(root, "index.json"))) {
    empty$error <- "No benchmark library is installed. You can still upload a custom instance."
    return(empty)
  }
  tryCatch({
    index <- jsonlite::read_json(file.path(root, "index.json"), simplifyVector = FALSE)
    if (!identical(index$schema_version, 1L) && !identical(index$schema_version, 1)) stop("Unsupported library index.")
    instances <- index$instances; solutions <- index$solutions
    if (!is.list(instances) || !is.list(solutions)) stop("Missing library entries.")
    ids <- vapply(instances, function(x) x$id, character(1))
    # The repository also distributes solutions for externally sourced instances.
    solutions <- Filter(function(x) x$instance_id %in% ids, solutions)
    solution_ids <- vapply(solutions, function(x) x$instance_id, character(1))
    if (anyDuplicated(ids) || anyDuplicated(solution_ids) || !all(solution_ids %in% ids)) stop("Invalid instance/solution mapping.")
    if (length(solutions) && any(vapply(solutions, function(x) !(x$method %in% c("DP_ng_main", "DP_kC_main") || (identical(x$instance_id, "Toy/Toy_Instance_1") && identical(x$method, "DP_kC_default"))), logical(1)))) stop("Unsupported saved solution configuration.")
    names(instances) <- ids; names(solutions) <- solution_ids
    list(root = normalizePath(root, mustWork = TRUE), instances = instances, solutions = solutions, error = NULL)
  }, error = function(e) { empty$error <- paste("The benchmark library could not be opened:", conditionMessage(e)); empty })
}

benchmark_file <- function(library, entry) {
  relative <- entry$file
  if (!is.character(relative) || length(relative) != 1 || grepl("^[/~]|^[A-Za-z]:", relative) ||
      any(strsplit(relative, "[/\\\\]")[[1]] %in% c("..", "."))) stop("Invalid library file path.")
  target <- normalizePath(file.path(library$root, relative), mustWork = TRUE)
  if (!startsWith(target, paste0(library$root, .Platform$file.sep))) stop("Library file is outside the library.")
  target
}

# Small per-session LRU caches avoid loading every instance/solution into RAM.
new_checker_cache <- function(limit = 12L) {
  data <- new.env(parent = emptyenv()); order <- character()
  list(get = function(key, compute, cache_if = function(value) TRUE) {
    if (exists(key, data, inherits = FALSE)) {
      order <<- c(setdiff(order, key), key)
      return(get(key, data, inherits = FALSE))
    }
    value <- compute()
    if (!cache_if(value)) return(value)
    assign(key, value, data); order <<- c(order, key)
    while (length(order) > limit) { rm(list = order[1], envir = data); order <<- order[-1] }
    value
  })
}

checker_file_key <- function(file) {
  if (is.null(file)) return(NULL)
  stat <- file.info(file$path)
  paste(file$kind, file$path, stat$size, as.numeric(stat$mtime), sep = "|")
}
