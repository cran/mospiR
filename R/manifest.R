.DEFAULT_MANIFEST <- "mospi-manifest.csv"

.resolve_manifest_path <- function(folder_path, manifest = TRUE) {
  if (isTRUE(manifest) || is.null(manifest)) {
    return(file.path(folder_path, .DEFAULT_MANIFEST))
  }
  if (!.is_nonempty_string(manifest)) {
    return(NULL)
  }
  if (grepl("[/\\\\]", manifest)) {
    manifest
  } else {
    file.path(folder_path, manifest)
  }
}

.read_manifest_csv <- function(path) {
  df <- tryCatch(
    utils::read.csv(
      path,
      colClasses = "character",
      na.strings = character(0),
      fileEncoding = "UTF-8",
      stringsAsFactors = FALSE
    ),
    error = function(e) {
      message("Cannot read manifest '", path, "': ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(df) || !all(c("file", "md5") %in% names(df))) {
    if (!is.null(df)) {
      message("Manifest '", path, "' is missing required columns ('file', 'md5').")
    }
    return(NULL)
  }
  if ("bytes" %in% names(df)) {
    df$bytes <- suppressWarnings(as.numeric(df$bytes))
  } else {
    df$bytes <- rep(NA_real_, nrow(df))
  }
  for (col in c("dataset_id", "recorded_at")) {
    if (!(col %in% names(df))) {
      df[[col]] <- rep(NA_character_, nrow(df))
    } else {
      df[[col]][df[[col]] %in% c("", "NA")] <- NA_character_
    }
  }
  df[, c("dataset_id", "file", "bytes", "md5", "recorded_at"), drop = FALSE]
}

.write_manifest_csv_atomic <- function(df, mpath) {
  dir.create(dirname(mpath), showWarnings = FALSE, recursive = TRUE)
  tmp <- tempfile(pattern = ".mospi-manifest-", tmpdir = dirname(mpath), fileext = ".tmp")
  on.exit(unlink(tmp), add = TRUE)
  ok <- tryCatch(
    {
      utils::write.csv(df, tmp, row.names = FALSE, fileEncoding = "UTF-8")
      TRUE
    },
    error = function(e) {
      message("Cannot write manifest '", mpath, "': ", conditionMessage(e))
      FALSE
    }
  )
  if (!isTRUE(ok) || !.atomic_rename(tmp, mpath)) {
    return(FALSE)
  }
  TRUE
}

.update_manifest_for_file <- function(folder_path, dataset_id, file_path,
                                      manifest = TRUE) {
  mpath <- .resolve_manifest_path(folder_path, manifest)
  if (is.null(mpath)) {
    return(invisible(NULL))
  }
  ds_val <- if (is.null(dataset_id) || length(dataset_id) == 0L || is.na(dataset_id[[1L]])) {
    NA_character_
  } else {
    as.character(dataset_id[[1L]])
  }
  row <- data.frame(
    dataset_id = ds_val,
    file = basename(file_path),
    bytes = as.numeric(file.size(file_path)),
    md5 = unname(tools::md5sum(file_path)),
    recorded_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    stringsAsFactors = FALSE
  )
  if (file.exists(mpath)) {
    prev <- .read_manifest_csv(mpath)
    if (!is.null(prev)) {
      keep <- !is.na(prev$file) & prev$file != row$file
      row <- rbind(prev[keep, , drop = FALSE], row)
    }
  }
  row <- row[order(row$file), , drop = FALSE]
  rownames(row) <- NULL
  .write_manifest_csv_atomic(row, mpath)
  invisible(mpath)
}

#' Write a checksum manifest for downloaded files
#'
#' Computes MD5 checksums and byte sizes for files in `folder_path` and saves
#' them to a CSV manifest. Share the manifest with your analysis scripts so
#' others can verify that they use the same data files.
#'
#' @param folder_path Directory that contains downloaded files.
#' @param dataset_id Optional dataset `idno` to store in the manifest.
#' @param manifest_file Name or path of the manifest CSV file. Defaults to
#'   `"mospi-manifest.csv"` inside `folder_path`.
#'
#' @return The manifest data frame invisibly, or `NULL` if `folder_path` does
#'   not exist.
#' @export
#'
#' @examples
#' d <- tempfile("mospi-manifest-")
#' dir.create(d)
#' writeLines("a,b\n1,2", file.path(d, "sample.csv"))
#' write_manifest(d, dataset_id = "EXAMPLE-1")
#' verify_manifest(d)
#' unlink(d, recursive = TRUE)
write_manifest <- function(folder_path, dataset_id = NA_character_,
                           manifest_file = "mospi-manifest.csv") {
  if (!.is_nonempty_string(folder_path) || !dir.exists(folder_path)) {
    message("Folder does not exist: '", folder_path, "'")
    return(invisible(NULL))
  }
  mpath <- .resolve_manifest_path(folder_path, manifest_file)
  if (is.null(mpath)) {
    message("manifest_file must be a single non-empty character string.")
    return(invisible(NULL))
  }

  all_paths <- list.files(folder_path, full.names = TRUE, recursive = FALSE)
  all_paths <- all_paths[!dir.exists(all_paths)]
  norm_mpath <- suppressWarnings(normalizePath(mpath, winslash = "/", mustWork = FALSE))
  keep <- vapply(all_paths, function(p) {
    bn <- basename(p)
    lnk <- Sys.readlink(p)
    (is.na(lnk) || !nzchar(lnk)) &&
      !grepl("\\.(part|chunk)$", bn, ignore.case = TRUE) &&
      suppressWarnings(normalizePath(p, winslash = "/", mustWork = FALSE)) != norm_mpath
  }, logical(1))
  targets <- sort(all_paths[keep])

  ts <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  ds_val <- if (is.null(dataset_id) || length(dataset_id) == 0L || is.na(dataset_id[[1L]])) {
    NA_character_
  } else {
    as.character(dataset_id[[1L]])
  }

  manifest_df <- if (length(targets) == 0L) {
    data.frame(
      dataset_id = character(0),
      file = character(0),
      bytes = numeric(0),
      md5 = character(0),
      recorded_at = character(0),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      dataset_id = rep(ds_val, length(targets)),
      file = basename(targets),
      bytes = as.numeric(file.size(targets)),
      md5 = unname(tools::md5sum(targets)),
      recorded_at = rep(ts, length(targets)),
      stringsAsFactors = FALSE
    )
  }

  if (!.write_manifest_csv_atomic(manifest_df, mpath)) {
    return(invisible(NULL))
  }
  invisible(manifest_df)
}

#' Verify downloaded files against a checksum manifest
#'
#' Compares files in `folder_path` against the MD5 checksums recorded in a
#' manifest created by [write_manifest()], [download_file()], or
#' [download_dataset()]. Entries pointing outside `folder_path` or to symlinks
#' are rejected with status `"unsafe"`.
#'
#' @param folder_path Directory that contains the downloaded files.
#' @param manifest_file Name or path of the manifest CSV file. Defaults to
#'   `"mospi-manifest.csv"` inside `folder_path`.
#'
#' @return A data frame with all manifest columns plus `status` (`"ok"`,
#'   `"modified"`, `"missing"`, or `"unsafe"`), or `NULL` if the manifest does
#'   not exist.
#' @export
#'
#' @inherit write_manifest examples
verify_manifest <- function(folder_path, manifest_file = "mospi-manifest.csv") {
  if (!.is_nonempty_string(folder_path) || !dir.exists(folder_path)) {
    message("Folder does not exist: '", folder_path, "'")
    return(NULL)
  }
  mpath <- .resolve_manifest_path(folder_path, manifest_file)
  if (is.null(mpath) || !file.exists(mpath) || dir.exists(mpath)) {
    message("No manifest found at '", if (is.null(mpath)) manifest_file else mpath, "'.")
    return(NULL)
  }
  df <- .read_manifest_csv(mpath)
  if (is.null(df)) {
    return(NULL)
  }
  if (nrow(df) == 0L) {
    df$status <- character(0)
    return(df)
  }

  norm_folder <- normalizePath(folder_path, winslash = "/", mustWork = TRUE)
  prefix <- paste0(sub("/+$", "", norm_folder), "/")
  statuses <- character(nrow(df))

  for (i in seq_len(nrow(df))) {
    fname <- df$file[i]
    if (is.na(fname) || !nzchar(fname) || fname %in% c(".", "..") ||
      grepl("[/\\\\]|^[A-Za-z]:", fname)) {
      statuses[i] <- "unsafe"
      next
    }
    p <- file.path(norm_folder, fname)
    lnk <- Sys.readlink(p)
    if (!is.na(lnk) && nzchar(lnk)) {
      statuses[i] <- "unsafe"
      next
    }
    if (!file.exists(p) || dir.exists(p)) {
      statuses[i] <- "missing"
      next
    }
    norm_p <- tryCatch(normalizePath(p, winslash = "/", mustWork = TRUE), error = function(e) NA_character_)
    if (is.na(norm_p) || !startsWith(norm_p, prefix)) {
      statuses[i] <- "unsafe"
      next
    }
    expected_md5 <- df$md5[i]
    if (is.na(expected_md5) || !nzchar(expected_md5)) {
      statuses[i] <- "modified"
      next
    }
    actual_md5 <- unname(tools::md5sum(norm_p))
    statuses[i] <- if (is.na(actual_md5)) {
      "missing"
    } else if (identical(tolower(actual_md5), tolower(expected_md5))) {
      "ok"
    } else {
      "modified"
    }
  }

  df$status <- statuses
  df
}
