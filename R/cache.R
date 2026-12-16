.disk_cache_enabled <- function() {
  env_flag <- tolower(trimws(Sys.getenv("MOSPI_CACHE", unset = "")))
  isTRUE(getOption("mospiR.cache", FALSE)) ||
    env_flag %in% c("1", "true", "yes") ||
    nzchar(trimws(Sys.getenv("MOSPI_CACHE_DIR", unset = "")))
}

.cache_ttl_secs <- function() {
  ttl <- getOption("mospiR.cache_ttl", 86400)
  if (!is.numeric(ttl) || length(ttl) != 1L || is.na(ttl) || ttl < 0) {
    return(86400)
  }
  as.numeric(ttl)
}

.cache_filename <- function(key) {
  bytes <- as.integer(charToRaw(enc2utf8(as.character(key))))
  # Two independent exact 32-bit hashes: max product 4.29e9 * 65599 < 2^53
  h1 <- 5381
  h2 <- 0
  for (b in bytes) {
    h1 <- (h1 * 33 + b) %% 4294967296
    h2 <- (h2 * 65599 + b) %% 4294967296
  }
  hex32 <- function(v) {
    hi <- as.integer(floor(v / 65536))
    lo <- as.integer(v - hi * 65536)
    sprintf("%04x%04x", hi, lo)
  }
  slug <- gsub("[^A-Za-z0-9_-]+", "_", substr(key, 1L, 32L))
  slug <- sub("^_+|_+$", "", slug)
  if (!nzchar(slug)) slug <- "entry"
  paste0(slug, "_", hex32(h1), hex32(h2), ".rds")
}

#' Return the mospiR disk cache directory
#'
#' Returns `MOSPI_CACHE_DIR` if set, otherwise
#' `tools::R_user_dir("mospiR", "cache")`. Persistent disk caching is opt-in:
#' enable it with `options(mospiR.cache = TRUE)` (for R sessions) or by setting
#' `MOSPI_CACHE=true` or `MOSPI_CACHE_DIR` in `~/.Renviron` or your shell
#' environment (works in both R and the `mospi` CLI).
#'
#' @return A character string with the cache directory path.
#' @export
#'
#' @examples
#' mospi_cache_dir()
mospi_cache_dir <- function() {
  env_dir <- trimws(Sys.getenv("MOSPI_CACHE_DIR", unset = ""))
  if (nzchar(env_dir)) {
    expanded <- path.expand(env_dir)
    stripped <- sub("[/\\\\]+$", "", expanded)
    return(if (nzchar(stripped)) stripped else expanded)
  }
  tools::R_user_dir("mospiR", "cache")
}

.cache_get <- function(key, refresh = FALSE) {
  if (isTRUE(refresh)) {
    return(NULL)
  }
  if (exists(key, envir = .mospi_cache, inherits = FALSE)) {
    return(get(key, envir = .mospi_cache, inherits = FALSE))
  }
  if (!.disk_cache_enabled()) {
    return(NULL)
  }
  path <- file.path(mospi_cache_dir(), .cache_filename(key))
  if (!file.exists(path) || dir.exists(path)) {
    return(NULL)
  }
  age <- as.numeric(difftime(Sys.time(), file.mtime(path), units = "secs"))
  if (is.na(age) || age > .cache_ttl_secs()) {
    return(NULL)
  }
  obj <- tryCatch(suppressWarnings(readRDS(path)), error = function(e) NULL)
  if (!is.list(obj) || !identical(obj$key, key)) {
    return(NULL)
  }
  assign(key, obj$value, envir = .mospi_cache)
  obj$value
}

.cache_set <- function(key, value) {
  assign(key, value, envir = .mospi_cache)
  if (!.disk_cache_enabled()) {
    return(invisible(NULL))
  }
  dir <- mospi_cache_dir()
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  if (!dir.exists(dir)) {
    return(invisible(NULL))
  }
  path <- file.path(dir, .cache_filename(key))
  tmp <- tempfile(pattern = ".mospi-cache-", tmpdir = dir, fileext = ".tmp")
  on.exit(unlink(tmp), add = TRUE)
  ok <- tryCatch(
    {
      saveRDS(list(key = key, value = value), tmp)
      TRUE
    },
    error = function(e) FALSE
  )
  if (isTRUE(ok)) {
    .atomic_rename(tmp, path)
  }
  invisible(NULL)
}

#' Inspect entries in the mospiR disk cache
#'
#' Lists files currently stored in [mospi_cache_dir()] along with their cache
#' keys, sizes in bytes, modification timestamps, and ages in hours.
#'
#' @return A data frame with columns `file`, `key`, `bytes`, `modified`, and
#'   `age_hours`.
#' @export
#'
#' @examples
#' mospi_cache_info()
mospi_cache_info <- function() {
  dir <- mospi_cache_dir()
  empty <- data.frame(
    file = character(0),
    key = character(0),
    bytes = numeric(0),
    modified = as.POSIXct(character(0)),
    age_hours = numeric(0),
    stringsAsFactors = FALSE
  )
  if (!dir.exists(dir)) {
    return(empty)
  }
  files <- sort(list.files(dir, pattern = "\\.rds$", full.names = TRUE))
  files <- files[!dir.exists(files)]
  if (length(files) == 0L) {
    return(empty)
  }
  info <- file.info(files)
  keys <- vapply(files, function(f) {
    obj <- tryCatch(suppressWarnings(readRDS(f)), error = function(e) NULL)
    if (is.list(obj) && is.character(obj$key) && length(obj$key) == 1L) obj$key else NA_character_
  }, character(1))
  age_h <- as.numeric(difftime(Sys.time(), info$mtime, units = "hours"))
  data.frame(
    file = basename(files),
    key = unname(keys),
    bytes = as.numeric(info$size),
    modified = info$mtime,
    age_hours = round(age_h, 2),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

#' Clear cached mospiR catalog and metadata entries
#'
#' Clears the in-session memory cache and optionally removes cached `.rds`
#' files from [mospi_cache_dir()].
#'
#' @param memory If `TRUE` (default), clear the in-session memory cache.
#' @param disk If `TRUE` (default), delete cached `.rds` files in
#'   [mospi_cache_dir()].
#'
#' @return The number of disk cache files removed, invisibly.
#' @export
#'
#' @examples
#' mospi_cache_clear(memory = TRUE, disk = FALSE)
mospi_cache_clear <- function(memory = TRUE, disk = TRUE) {
  if (isTRUE(memory)) {
    .clear_cache()
  }
  n_removed <- 0L
  if (isTRUE(disk)) {
    dir <- mospi_cache_dir()
    if (dir.exists(dir)) {
      files <- list.files(dir, pattern = "\\.rds$", full.names = TRUE)
      files <- files[!dir.exists(files)]
      if (length(files) > 0L) {
        unlink(files)
        n_removed <- sum(!file.exists(files))
      }
    }
  }
  invisible(n_removed)
}
