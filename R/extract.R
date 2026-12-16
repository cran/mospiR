.has_unsafe_paths <- function(entries) {
  if (length(entries) == 0L) {
    return(FALSE)
  }
  if (any(is.na(entries))) {
    return(TRUE)
  }
  # Reject traversal, absolute paths, drive prefixes, control chars, and sensitive dotfiles
  any(grepl("(^|[/\\\\])\\.\\.([/\\\\]|$)|^[/\\\\]|^[A-Za-z]:|[\x01-\x1f\x7f]", entries)) ||
    any(grepl("(^|[/\\\\])\\.(Rprofile|Renviron|RData|bashrc|zshrc|profile|ssh)([/\\\\]|$)",
      entries,
      ignore.case = TRUE
    ))
}

.lsar_inspect <- function(path) {
  if (!nzchar(Sys.which("lsar"))) {
    return(NULL)
  }
  out <- tryCatch(
    suppressWarnings(
      system2("lsar", c("-j", "--", shQuote(path)), stdout = TRUE, stderr = FALSE)
    ),
    error = function(e) NULL
  )
  status <- attr(out, "status")
  if (is.null(out) || (!is.null(status) && status != 0L)) {
    return(NULL)
  }
  parsed <- tryCatch(
    jsonlite::fromJSON(paste(out, collapse = "\n"), simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (!is.list(parsed) || !is.list(parsed$lsarContents)) {
    return(NULL)
  }
  entries <- character(length(parsed$lsarContents))
  for (i in seq_along(parsed$lsarContents)) {
    item <- parsed$lsarContents[[i]]
    if (isTRUE(item$XADIsSymbolicLink) || isTRUE(item$XADIsHardLink) ||
      isTRUE(item$XADIsLink) || !is.null(item$XADLinkDestination) ||
      isTRUE(item$XADIsCharacterDevice) || isTRUE(item$XADIsBlockDevice) ||
      isTRUE(item$XADIsFIFO)) {
      return(list(entries = NA_character_, has_unsafe_link = TRUE))
    }
    nm <- item$XADFileName
    entries[i] <- if (is.null(nm)) NA_character_ else as.character(nm)
  }
  list(entries = entries, has_unsafe_link = FALSE)
}

.zip_has_unsafe_link <- function(path) {
  # Pure-R ZIP central-directory check for Unix symlink / special file bits
  fsize <- file.size(path)
  if (is.na(fsize) || fsize < 22) {
    return(FALSE)
  }
  tail_n <- as.integer(min(fsize, 65557))
  con <- tryCatch(file(path, open = "rb"), error = function(e) NULL)
  if (is.null(con)) {
    return(FALSE)
  }
  on.exit(close(con), add = TRUE)

  seek(con, where = fsize - tail_n, origin = "start")
  tail_raw <- readBin(con, what = "raw", n = tail_n)
  n_raw <- length(tail_raw)
  if (n_raw < 22L) {
    return(FALSE)
  }
  # Search backwards for EOCD signature PK\x05\x06
  eocd_pos <- NA_integer_
  for (i in seq.int(n_raw - 21L, 1L, by = -1L)) {
    if (tail_raw[i] == as.raw(0x50L) && tail_raw[i + 1L] == as.raw(0x4bL) &&
      tail_raw[i + 2L] == as.raw(0x05L) && tail_raw[i + 3L] == as.raw(0x06L)) {
      eocd_pos <- i
      break
    }
  }
  if (is.na(eocd_pos)) {
    return(FALSE)
  }
  u16 <- function(buf, off) {
    as.integer(buf[off]) + 256L * as.integer(buf[off + 1L])
  }
  u32 <- function(buf, off) {
    as.numeric(buf[off]) + 256 * as.numeric(buf[off + 1L]) +
      65536 * as.numeric(buf[off + 2L]) + 16777216 * as.numeric(buf[off + 3L])
  }
  cd_size <- u32(tail_raw, eocd_pos + 12L)
  cd_offset <- u32(tail_raw, eocd_pos + 16L)
  # Skip ZIP64 sentinel values; staging BFS still verifies extracted files
  if (cd_size == 4294967295 || cd_offset == 4294967295 || cd_size <= 0 ||
    cd_offset + cd_size > fsize || cd_size > 50 * 1024^2) {
    return(FALSE)
  }
  seek(con, where = cd_offset, origin = "start")
  cd_raw <- readBin(con, what = "raw", n = as.integer(cd_size))
  cd_len <- length(cd_raw)
  pos <- 1L
  while (pos + 45L <= cd_len) {
    if (!(cd_raw[pos] == as.raw(0x50L) && cd_raw[pos + 1L] == as.raw(0x4bL) &&
      cd_raw[pos + 2L] == as.raw(0x01L) && cd_raw[pos + 3L] == as.raw(0x02L))) {
      break
    }
    host_os <- as.integer(cd_raw[pos + 5L])
    name_len <- u16(cd_raw, pos + 28L)
    extra_len <- u16(cd_raw, pos + 30L)
    comment_len <- u16(cd_raw, pos + 32L)
    if (host_os %in% c(3L, 19L)) {
      mode <- u16(cd_raw, pos + 40L)
      ftype <- bitwAnd(mode, 61440L)
      # 0xA000 = symlink, 0x1000 = FIFO, 0x2000 = char dev, 0x6000 = block dev
      if (ftype %in% c(40960L, 4096L, 8192L, 24576L)) {
        return(TRUE)
      }
    }
    pos <- pos + 46L + name_len + extra_len + comment_len
  }
  FALSE
}

.list_archive_entries <- function(path) {
  is_zip <- tolower(tools::file_ext(path)) == "zip"
  # Prefer lsar -j when available because it also exposes symlink/hardlink metadata
  lsar_info <- .lsar_inspect(path)
  if (!is.null(lsar_info)) {
    if (isTRUE(lsar_info$has_unsafe_link)) {
      return(NA_character_)
    }
    return(lsar_info$entries)
  }
  if (is_zip && isTRUE(.zip_has_unsafe_link(path))) {
    return(NA_character_)
  }
  if (requireNamespace("archive", quietly = TRUE)) {
    entries <- tryCatch(archive::archive(path)$path, error = function(e) NULL)
    if (!is.null(entries)) {
      return(entries)
    }
  }
  if (is_zip) {
    entries <- tryCatch(utils::unzip(path, list = TRUE)$Name, error = function(e) NULL)
    if (!is.null(entries)) {
      return(entries)
    }
  }
  NULL
}

.staging_is_safe <- function(staging) {
  norm_root <- normalizePath(staging, winslash = "/", mustWork = TRUE)
  prefix <- paste0(sub("/+$", "", norm_root), "/")
  # Iterative BFS checking Sys.readlink() BEFORE descending into subdirectories
  queue <- norm_root
  head_idx <- 1L
  while (head_idx <= length(queue)) {
    cur <- queue[head_idx]
    head_idx <- head_idx + 1L
    children <- list.files(
      cur,
      recursive = FALSE,
      all.files = TRUE,
      no.. = TRUE,
      full.names = TRUE
    )
    for (p in children) {
      lnk <- Sys.readlink(p)
      if (!is.na(lnk) && nzchar(lnk)) {
        return(FALSE)
      }
      norm_p <- tryCatch(normalizePath(p, winslash = "/", mustWork = TRUE), error = function(e) NA_character_)
      if (is.na(norm_p) || !startsWith(norm_p, prefix)) {
        return(FALSE)
      }
      if (dir.exists(p)) {
        queue <- c(queue, norm_p)
      }
    }
  }
  TRUE
}

#' Extract a downloaded archive
#'
#' Extracts a `.zip`, `.rar`, `.7z`, or `.tar` file from the portal.
#' The function inspects archive entry paths before extraction (failing closed
#' if the archive cannot be inspected), rejects symlinks and path traversal
#' entries, and verifies all extracted paths inside a temporary staging
#' directory before moving files into `dir`.
#'
#' The function uses the `archive` package first, then falls back to `unar`,
#' and for `.zip` files also falls back to base [utils::unzip()].
#'
#' On Linux, the `archive` package uses the system libarchive.
#' libarchive versions before 3.7.4 (for example 3.7.2 in Ubuntu 24.04) give
#' a "File CRC error" on some `.rar` files from the portal. To extract these
#' files, install `unar` (`sudo apt-get install unar` on Ubuntu,
#' `brew install unar` on macOS).
#'
#' The function extracts into a temporary directory and then moves files into
#' `dir`. Thus, if extraction fails, `dir` does not change, and the function
#' does not make `dir`. Files in `dir` that have the same paths as extracted
#' files are replaced; other files inside existing subdirectories are kept.
#'
#' @param path Path of the archive file.
#' @param dir Destination directory. Defaults to a directory next to `path`
#'   with the archive extension removed. The function makes the directory if it
#'   does not exist.
#'
#' @return A character vector of the paths of the extracted files, as an
#'   invisible value. `NULL` if extraction is not successful.
#' @export
#'
#' @examplesIf requireNamespace("archive", quietly = TRUE)
#' src_dir <- tempfile("mospi-ex-")
#' dir.create(src_dir)
#' writeLines("example", file.path(src_dir, "example.txt"))
#' zip_file <- tempfile(fileext = ".zip")
#' archive::archive_write_dir(zip_file, src_dir)
#' out_dir <- tempfile("mospi-out-")
#' extract_archive(zip_file, out_dir)
#' unlink(c(src_dir, zip_file, out_dir), recursive = TRUE)
extract_archive <- function(path, dir = tools::file_path_sans_ext(path)) {
  if (!.is_nonempty_string(path)) {
    message("path must be a single non-empty character string.")
    return(invisible(NULL))
  }
  if (!file.exists(path) || dir.exists(path)) {
    message("Cannot extract '", path, "': the file does not exist")
    return(invisible(NULL))
  }
  if (!.is_nonempty_string(dir)) {
    message("dir must be a single non-empty character string.")
    return(invisible(NULL))
  }

  norm_archive <- normalizePath(path, winslash = "/", mustWork = TRUE)
  dir_clean <- sub("[/\\\\]+$", "", dir)
  if (!nzchar(dir_clean) || grepl("^[A-Za-z]:$", dir_clean)) {
    message("dir must not be a filesystem root.")
    return(invisible(NULL))
  }
  if (identical(suppressWarnings(normalizePath(dir_clean, winslash = "/", mustWork = FALSE)), norm_archive)) {
    message("Destination directory matches the archive path; specify `dir` explicitly.")
    return(invisible(NULL))
  }

  # Fail closed if archive contents cannot be inspected before extraction
  entries <- .list_archive_entries(norm_archive)
  if (is.null(entries)) {
    message("Cannot inspect archive entries for '", path, "'; refusing to extract.")
    return(invisible(NULL))
  }
  if (.has_unsafe_paths(entries)) {
    message("Cannot extract '", path, "': archive contains unsafe paths or links")
    return(invisible(NULL))
  }

  parent <- dirname(dir_clean)
  dir.create(parent, showWarnings = FALSE, recursive = TRUE)
  norm_parent <- normalizePath(parent, mustWork = TRUE)

  make_staging <- function() {
    s <- tempfile("extract-", tmpdir = norm_parent)
    if (!dir.create(s, mode = "0700")) {
      return(NULL)
    }
    s
  }

  is_zip <- tolower(tools::file_ext(norm_archive)) == "zip"
  staging <- NULL
  created_staging <- character(0)
  on.exit(if (length(created_staging) > 0L) unlink(created_staging, recursive = TRUE), add = TRUE)
  ok <- FALSE

  extractors <- list(
    .extract_with_archive,
    .extract_with_unar,
    if (is_zip) .extract_with_unzip else NULL
  )
  extractors <- Filter(Negate(is.null), extractors)

  for (fn in extractors) {
    cand <- make_staging()
    if (is.null(cand)) {
      next
    }
    created_staging <- c(created_staging, cand)
    if (isTRUE(fn(norm_archive, cand))) {
      staging <- cand
      ok <- TRUE
      break
    }
    unlink(cand, recursive = TRUE)
    created_staging <- setdiff(created_staging, cand)
  }

  if (!ok || is.null(staging)) {
    hint <- if (!nzchar(Sys.which("unar"))) ". Install the command line tool unar."
    message("Cannot extract '", path, "'", hint)
    return(invisible(NULL))
  }

  if (!.staging_is_safe(staging)) {
    message("Cannot extract '", path, "': archive extracted unsafe links or paths")
    return(invisible(NULL))
  }

  extracted_rel <- list.files(staging, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  extracted_full <- file.path(staging, extracted_rel)
  is_leaf <- !dir.exists(extracted_full)
  leaf_rel <- extracted_rel[is_leaf]

  if (!dir.exists(dir_clean)) {
    if (!file.rename(staging, dir_clean)) {
      message("Cannot move the extracted files into '", dir_clean, "'")
      return(invisible(NULL))
    }
    return(invisible(file.path(dir_clean, leaf_rel)))
  }

  # Move leaf files individually so non-colliding files in existing subdirectories are preserved
  for (rel in leaf_rel) {
    src_file <- file.path(staging, rel)
    dst_file <- file.path(dir_clean, rel)
    dir.create(dirname(dst_file), showWarnings = FALSE, recursive = TRUE)
    if (!.atomic_rename(src_file, dst_file)) {
      message("Cannot move '", rel, "' into '", dir_clean, "'")
      return(invisible(NULL))
    }
  }
  invisible(file.path(dir_clean, leaf_rel))
}

.extract_with_archive <- function(path, dir) {
  if (!requireNamespace("archive", quietly = TRUE)) {
    return(FALSE)
  }
  tryCatch(
    {
      archive::archive_extract(path, dir = dir)
      TRUE
    },
    error = function(e) {
      message("archive_extract() cannot extract '", path, "': ", conditionMessage(e))
      FALSE
    }
  )
}

.extract_with_unzip <- function(path, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  tryCatch(
    {
      out <- utils::unzip(path, exdir = dir)
      length(out) > 0L
    },
    warning = function(w) {
      message("unzip() reported a problem extracting '", path, "': ", conditionMessage(w))
      FALSE
    },
    error = function(e) {
      message("unzip() cannot extract '", path, "': ", conditionMessage(e))
      FALSE
    }
  )
}

.extract_with_unar <- function(path, dir) {
  if (!nzchar(Sys.which("unar"))) {
    return(FALSE)
  }
  message("Using unar to extract '", path, "'")
  # -D: no wrapper directory; -- terminates option parsing before archive path
  out <- tryCatch(
    suppressWarnings(system2(
      "unar",
      c("-q", "-f", "-D", "-o", shQuote(dir), "--", shQuote(path)),
      stdout = TRUE,
      stderr = TRUE
    )),
    error = function(e) {
      message("unar cannot extract '", path, "': ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(out)) {
    return(FALSE)
  }
  status <- attr(out, "status")
  if (!is.null(status) && status != 0L) {
    message("unar cannot extract '", path, "': ", paste(out, collapse = " "))
    return(FALSE)
  }
  TRUE
}
