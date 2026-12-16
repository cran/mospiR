.validate_layout <- function(layout) {
  if (!is.data.frame(layout) ||
    !all(c("name", "start", "end") %in% names(layout))) {
    message("layout must be a data frame with columns 'name', 'start', and 'end'.")
    return(NULL)
  }
  if (nrow(layout) == 0L) {
    message("layout must have at least one row.")
    return(NULL)
  }
  out <- data.frame(
    name = as.character(layout$name),
    start = suppressWarnings(as.integer(layout$start)),
    end = suppressWarnings(as.integer(layout$end)),
    numeric = if ("numeric" %in% names(layout)) as.logical(layout$numeric) else rep(FALSE, nrow(layout)),
    decimals = if ("decimals" %in% names(layout)) suppressWarnings(as.integer(layout$decimals)) else rep(0L, nrow(layout)),
    label = if ("label" %in% names(layout)) as.character(layout$label) else rep(NA_character_, nrow(layout)),
    stringsAsFactors = FALSE
  )
  out$decimals[is.na(out$decimals) | out$decimals < 0L] <- 0L
  out$decimals[out$decimals > 18L] <- 18L

  if (anyNA(out$name) || any(!nzchar(out$name))) {
    message("layout contains missing or empty column names.")
    return(NULL)
  }
  if (anyDuplicated(out$name) > 0L) {
    dups <- unique(out$name[duplicated(out$name)])
    message("layout contains duplicate column names: ", paste(dups, collapse = ", "))
    return(NULL)
  }
  if (anyNA(out$start) || anyNA(out$end) || anyNA(out$numeric) ||
    any(out$start < 1L) || any(out$end < out$start)) {
    message("layout contains invalid start or end positions.")
    return(NULL)
  }
  out
}

.layout_from_ddi <- function(ddi, file = NULL) {
  fid <- .resolve_ddi_file(ddi, file)
  if (is.null(fid)) {
    return(NULL)
  }
  vars <- ddi$variables[ddi$variables$file_id %in% fid, , drop = FALSE]
  if (nrow(vars) == 0L || anyNA(vars$start) || anyNA(vars$end) ||
    any(vars$start < 1L) || any(vars$end < vars$start)) {
    message(
      "The DDI codebook does not contain usable column positions for file '",
      fid, "'. Pass a manual layout data frame instead."
    )
    return(NULL)
  }

  pos_src <- ddi$files$position_source[ddi$files$file_id == fid][1L]
  if (identical(pos_src, "width")) {
    message(
      "DDI file '", fid, "' has no explicit StartPos/EndPos attributes. ",
      "Using sequential positions derived from field widths."
    )
  }

  labelled_vars <- unique(ddi$values$name[ddi$values$file_id %in% fid])
  is_num <- (vars$type %in% "numeric" | (is.na(vars$type) & vars$interval %in% "contin")) &
    !(vars$name %in% labelled_vars)

  layout <- data.frame(
    name = vars$name,
    start = vars$start,
    end = vars$end,
    numeric = is_num,
    decimals = ifelse(is.na(vars$decimals), 0L, vars$decimals),
    label = vars$label,
    stringsAsFactors = FALSE
  )
  attr(layout, "position_source") <- pos_src
  attr(layout, "full_record_width") <- max(vars$end)
  layout
}

#' Read a fixed-width unit-level microdata file
#'
#' Reads fixed-width text microdata files distributed by MoSPI (for example
#' PLFS, HCES, and older NSS rounds) using either a parsed DDI codebook from
#' [get_ddi()] / [read_ddi()] or a manual `layout` data frame.
#'
#' The file is read in chunks of `chunk_size` lines.
#' When reading from a `mospi_ddi` object, numeric columns without value labels
#' are parsed as numbers while character and coded categorical columns stay
#' character to preserve leading zeros. Variable labels from the codebook are
#' attached to each column's `"label"` attribute.
#'
#' @param path Path to the fixed-width text file.
#' @param ddi A `mospi_ddi` object from [get_ddi()] or [read_ddi()]. Provide
#'   either `ddi` or `layout`, not both.
#' @param file Data file name or `file_id` within `ddi`. Not needed when the
#'   codebook lists only one file.
#' @param layout Optional data frame defining the fixed-width layout, with
#'   columns `name`, `start`, and `end`, and optional columns `numeric`
#'   (`logical`), `decimals` (`integer`), and `label` (`character`).
#' @param columns Optional character vector of variable names to read. `NULL`
#'   (default) reads all columns.
#' @param n_max Maximum number of lines to read from the file. Default is `Inf`
#'   (read the full file).
#' @param encoding Character encoding of the input file. Default is `"UTF-8"`.
#' @param apply_decimals If `TRUE`, divide integer values in numeric columns
#'   that declare `decimals > 0` (and contain no decimal point) by
#'   `10^decimals`. Default is `FALSE`.
#' @param chunk_size Number of lines read per chunk. Default is `100000L`.
#' @param output Optional output file path (`.csv`, `.tsv`, `.json`,
#'   `.parquet`, or `.duckdb`) written via [export_data()].
#' @param format Optional output format passed to [export_data()] (inferred
#'   from `output` extension when `NULL`).
#' @param table Table name when `output` is a DuckDB database. Default is
#'   `"microdata"`.
#' @param overwrite If `TRUE` (default), replace an existing `output` file or
#'   DuckDB table.
#' @param append If `TRUE`, append rows to an existing DuckDB table (requires
#'   `overwrite = FALSE`). Default is `FALSE`.
#' @param labels If `TRUE` and `ddi` is provided, apply value and variable
#'   labels with [apply_labels()] automatically. Default is `FALSE`.
#' @param stream If `TRUE` (requires `output`), write each chunk directly to
#'   disk (`.duckdb`, `.parquet` via DuckDB ZSTD, `.csv`, or `.tsv`) so large
#'   survey files do not accumulate in R memory. Returns `output` invisibly.
#'   Default is `FALSE`.
#'
#' @return A data frame (or `output` invisibly when `stream = TRUE`), or `NULL`
#'   if the file or layout is invalid.
#' @export
#'
#' @examplesIf requireNamespace("xml2", quietly = TRUE)
#' xml_path <- system.file("extdata", "sample-ddi.xml", package = "mospiR")
#' txt_path <- system.file("extdata", "sample-microdata.txt", package = "mospiR")
#' ddi <- read_ddi(xml_path)
#' df <- read_microdata(txt_path, ddi = ddi, file = "households")
#' df
read_microdata <- function(path, ddi = NULL, file = NULL, layout = NULL,
                           columns = NULL, n_max = Inf, encoding = "UTF-8",
                           apply_decimals = FALSE, chunk_size = 100000L,
                           output = NULL, format = NULL, table = "microdata",
                           overwrite = TRUE, append = FALSE,
                           labels = FALSE, stream = FALSE) {
  if (!.is_nonempty_string(path) || !file.exists(path) || dir.exists(path)) {
    message("File does not exist: '", path, "'")
    return(NULL)
  }
  if (is.null(ddi) == is.null(layout)) {
    message("Provide either `ddi` or `layout`, not both.")
    return(NULL)
  }
  if (!is.numeric(n_max) || length(n_max) != 1L || is.na(n_max) || n_max < 0) {
    message("n_max must be a single non-negative number or Inf.")
    return(NULL)
  }
  if (!is.numeric(chunk_size) || length(chunk_size) != 1L || is.na(chunk_size) ||
    !is.finite(chunk_size) || chunk_size < 1 || chunk_size > .Machine$integer.max) {
    message("chunk_size must be a single positive integer.")
    return(NULL)
  }
  if (!.is_nonempty_string(encoding)) {
    message("encoding must be a single non-empty character string.")
    return(NULL)
  }
  if (isTRUE(stream) && is.null(output)) {
    message("stream = TRUE requires an `output` file path.")
    return(NULL)
  }
  out_fmt <- NULL
  if (!is.null(output)) {
    out_fmt <- .preflight_export(
      output,
      format = format, table = table,
      overwrite = overwrite, append = append
    )
    if (is.null(out_fmt)) {
      return(NULL)
    }
    if (isTRUE(stream) && !(out_fmt %in% c("duckdb", "parquet", "csv", "tsv"))) {
      message("stream = TRUE supports duckdb, parquet, csv, and tsv outputs (not '", out_fmt, "').")
      return(NULL)
    }
    if (isTRUE(stream) && out_fmt == "parquet" &&
      (!requireNamespace("duckdb", quietly = TRUE) || !requireNamespace("DBI", quietly = TRUE))) {
      message("Streaming Parquet requires duckdb and DBI. Install them or set stream = FALSE.")
      return(NULL)
    }
  }
  chunk_size <- as.integer(chunk_size)

  pos_src <- NULL
  full_width <- NA_integer_
  ddi_fid <- NULL
  if (is.null(layout)) {
    ddi_fid <- .resolve_ddi_file(ddi, file)
    if (is.null(ddi_fid)) {
      return(NULL)
    }
    layout <- .layout_from_ddi(ddi, ddi_fid)
    if (is.null(layout)) {
      return(NULL)
    }
    pos_src <- attr(layout, "position_source")
    full_width <- attr(layout, "full_record_width")
  }
  layout <- .validate_layout(layout)
  if (is.null(layout)) {
    return(NULL)
  }

  if (!is.null(columns)) {
    if (!is.character(columns) || length(columns) == 0L || anyNA(columns)) {
      message("columns must be a non-empty character vector.")
      return(NULL)
    }
    if (anyDuplicated(columns) > 0L) {
      dups <- unique(columns[duplicated(columns)])
      message("Duplicate column names requested: ", paste(dups, collapse = ", "))
      return(NULL)
    }
    missing_cols <- setdiff(columns, layout$name)
    if (length(missing_cols) > 0L) {
      message("Columns not in layout: ", paste(missing_cols, collapse = ", "))
      return(NULL)
    }
    layout <- layout[match(columns, layout$name), , drop = FALSE]
  }

  if (isTRUE(stream)) {
    return(invisible(.stream_microdata_to_sink(
      path = path, layout = layout, out_path = output, out_fmt = out_fmt,
      table = table, overwrite = overwrite, append = append,
      n_max = n_max, encoding = encoding, apply_decimals = apply_decimals,
      chunk_size = chunk_size, pos_src = pos_src, full_width = full_width,
      ddi = ddi, ddi_fid = ddi_fid, labels = labels
    )))
  }

  n_cols <- nrow(layout)
  starts <- layout$start
  ends <- layout$end
  max_end <- max(ends)

  chunks <- vector("list", n_cols)
  for (j in seq_len(n_cols)) {
    chunks[[j]] <- list()
  }

  con <- tryCatch(
    file(path, open = "r", encoding = encoding),
    error = function(e) {
      message("Cannot open file '", path, "': ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(con)) {
    return(NULL)
  }
  on.exit(close(con), add = TRUE)

  lines_read <- 0
  n_kept <- 0L
  n_short <- 0L
  n_width_mismatch <- 0L
  chunk_idx <- 0L
  encoding_warned <- FALSE

  read_chunk <- function(n_lines) {
    withCallingHandlers(
      readLines(con, n = n_lines, warn = TRUE),
      warning = function(w) {
        msg <- conditionMessage(w)
        if (grepl("incomplete final line found", msg, fixed = TRUE)) {
          invokeRestart("muffleWarning")
        } else if (grepl("invalid input found on input connection", msg, fixed = TRUE)) {
          encoding_warned <<- TRUE
          invokeRestart("muffleWarning")
        }
      }
    )
  }

  while (lines_read < n_max) {
    remaining <- if (is.finite(n_max)) as.integer(min(chunk_size, n_max - lines_read)) else chunk_size
    if (remaining <= 0L) {
      break
    }
    raw_lines <- tryCatch(
      read_chunk(remaining),
      error = function(e) {
        message("Cannot read file '", path, "': ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(raw_lines)) {
      return(NULL)
    }
    if (length(raw_lines) == 0L) {
      break
    }
    if (lines_read == 0) {
      # Strip optional UTF-8 BOM from line 1
      raw_lines[1L] <- sub("^\ufeff", "", raw_lines[1L])
    }
    lines_read <- lines_read + length(raw_lines)
    raw_lines <- sub("\r$", "", raw_lines)
    raw_lines <- raw_lines[nzchar(trimws(raw_lines))]
    if (length(raw_lines) == 0L) {
      next
    }

    lens <- tryCatch(
      nchar(raw_lines),
      error = function(e) {
        message(
          "Character encoding error while reading '", path, "' with encoding = '",
          encoding, "'. Try encoding = 'latin1'."
        )
        NULL
      }
    )
    if (is.null(lens)) {
      return(NULL)
    }
    n_kept <- n_kept + length(raw_lines)
    n_short <- n_short + sum(lens < max_end)
    if (identical(pos_src, "width") && !is.na(full_width)) {
      n_width_mismatch <- n_width_mismatch + sum(lens != full_width)
    }

    chunk_idx <- chunk_idx + 1L
    for (j in seq_len(n_cols)) {
      vals <- trimws(substr(raw_lines, starts[j], ends[j]))
      vals[!nzchar(vals)] <- NA_character_
      chunks[[j]][[chunk_idx]] <- vals
    }
  }

  if (encoding_warned) {
    warning(
      "Invalid byte sequence found in '", path, "' using encoding = '", encoding,
      "'. Reading may have stopped early; try encoding = 'latin1'.",
      call. = FALSE
    )
  }

  if (n_short > 0L) {
    warning(
      n_short, " of ", n_kept, " lines are shorter than the layout width (",
      max_end, "). Check that the layout matches this file.",
      call. = FALSE
    )
  } else if (identical(pos_src, "width") && n_width_mismatch > 0L) {
    warning(
      n_width_mismatch, " of ", n_kept, " lines do not match the summed DDI ",
      "field width (", full_width, "). Verify the layout against the survey ",
      "layout document.",
      call. = FALSE
    )
  }

  implied_decimal_cols <- character(0)
  out_cols <- vector("list", n_cols)
  for (j in seq_len(n_cols)) {
    col_chr <- if (chunk_idx == 0L) character(0) else unlist(chunks[[j]], use.names = FALSE)
    col_val <- col_chr

    if (isTRUE(layout$numeric[j]) && length(col_chr) > 0L) {
      parsed <- suppressWarnings(as.numeric(col_chr))
      bad <- sum((is.na(parsed) | !is.finite(parsed)) & !is.na(col_chr))
      if (bad > 0L) {
        warning(
          "Column '", layout$name[j], "' kept as character: ", bad,
          " non-numeric value(s).",
          call. = FALSE
        )
      } else {
        dec <- layout$decimals[j]
        if (dec > 0L) {
          non_na_chr <- col_chr[!is.na(col_chr)]
          if (length(non_na_chr) > 0L) {
            # Decide decimal scaling at column level so whole numbers in
            # explicit-decimal columns (e.g. "100" beside "85.25") are never scaled
            has_explicit_dot <- any(grepl("[.eE]", non_na_chr))
            if (has_explicit_dot) {
              if (isTRUE(apply_decimals)) {
                warning(
                  "Column '", layout$name[j],
                  "' already contains explicit decimal points; skipping implied decimal scaling.",
                  call. = FALSE
                )
              }
            } else if (isTRUE(apply_decimals)) {
              parsed[!is.na(parsed)] <- parsed[!is.na(parsed)] / (10^dec)
            } else {
              implied_decimal_cols <- c(implied_decimal_cols, layout$name[j])
            }
          }
        }
        col_val <- parsed
      }
    } else if (isTRUE(layout$numeric[j])) {
      col_val <- numeric(0)
    }

    lbl <- layout$label[j]
    if (!is.na(lbl) && nzchar(lbl)) {
      attr(col_val, "label") <- lbl
    }
    out_cols[[j]] <- col_val
  }

  if (length(implied_decimal_cols) > 0L) {
    message(
      "Note: DDI declares decimals > 0 for ",
      paste(implied_decimal_cols, collapse = ", "),
      ". Set apply_decimals = TRUE to scale integer values."
    )
  }

  names(out_cols) <- layout$name
  result <- structure(out_cols, class = "data.frame", row.names = seq_len(n_kept))
  if (isTRUE(labels) && !is.null(ddi)) {
    result <- apply_labels(result, ddi = ddi, file = ddi_fid)
    if (is.null(result)) {
      return(NULL)
    }
  }
  if (!is.null(output)) {
    written <- export_data(
      result,
      path = output, format = format, table = table,
      overwrite = overwrite, append = append
    )
    if (is.null(written)) {
      return(NULL)
    }
  }
  result
}

.build_chunk_df <- function(raw_lines, layout, apply_decimals = FALSE, col_state = NULL) {
  n_cols <- nrow(layout)
  starts <- layout$start
  ends <- layout$end
  out_cols <- vector("list", n_cols)
  for (j in seq_len(n_cols)) {
    vals <- trimws(substr(raw_lines, starts[j], ends[j]))
    vals[!nzchar(vals)] <- NA_character_
    col_val <- vals
    if (isTRUE(layout$numeric[j]) && length(vals) > 0L) {
      parsed <- suppressWarnings(as.numeric(vals))
      bad_mask <- (is.na(parsed) | !is.finite(parsed)) & !is.na(vals)
      if (any(bad_mask)) {
        parsed[bad_mask] <- NA_real_
        if (!is.null(col_state)) {
          col_state$bad_counts[j] <- col_state$bad_counts[j] + sum(bad_mask)
        }
      }
      dec <- layout$decimals[j]
      if (dec > 0L) {
        non_na_vals <- vals[!is.na(vals) & !bad_mask]
        if (length(non_na_vals) > 0L) {
          chunk_has_dot <- any(grepl("[.eE]", non_na_vals))
          if (chunk_has_dot || (!is.null(col_state) && isTRUE(col_state$saw_dot[j]))) {
            if (!is.null(col_state)) {
              if (isTRUE(col_state$scaled[j])) {
                col_state$mixed_conflict[j] <- TRUE
              }
              col_state$saw_dot[j] <- TRUE
            }
          } else {
            if (!is.null(col_state)) {
              col_state$saw_int[j] <- TRUE
            }
            if (isTRUE(apply_decimals)) {
              ok_scale <- !is.na(parsed)
              parsed[ok_scale] <- parsed[ok_scale] / (10^dec)
              if (!is.null(col_state)) {
                col_state$scaled[j] <- TRUE
              }
            }
          }
        }
      }
      # Lock numeric schema across streaming chunks so DuckDB appends never drift
      col_val <- parsed
    } else if (isTRUE(layout$numeric[j])) {
      col_val <- numeric(0)
    }
    lbl <- layout$label[j]
    if (!is.na(lbl) && nzchar(lbl)) {
      attr(col_val, "label") <- lbl
    }
    out_cols[[j]] <- col_val
  }
  names(out_cols) <- layout$name
  structure(out_cols, class = "data.frame", row.names = seq_len(length(raw_lines)))
}

.stream_microdata_to_sink <- function(path, layout, out_path, out_fmt,
                                      table, overwrite, append,
                                      n_max, encoding, apply_decimals,
                                      chunk_size, pos_src, full_width,
                                      ddi, ddi_fid, labels) {
  con_in <- tryCatch(
    file(path, open = "r", encoding = encoding),
    error = function(e) {
      message("Cannot open file '", path, "': ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(con_in)) {
    return(NULL)
  }
  on.exit(close(con_in), add = TRUE)

  dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)

  # Set up streaming sink with deterministic teardown (disconnect before unlink)
  db_con <- NULL
  in_tx <- FALSE
  tmp_db <- NULL
  tmp_out <- NULL
  sink_tbl <- table
  on.exit(
    {
      if (!is.null(db_con)) {
        if (isTRUE(in_tx)) {
          tryCatch(DBI::dbRollback(db_con), error = function(e) NULL)
        }
        tryCatch(DBI::dbDisconnect(db_con, shutdown = TRUE), error = function(e) NULL)
      }
      if (!is.null(tmp_db)) {
        unlink(c(tmp_db, paste0(tmp_db, ".wal")))
      }
      if (!is.null(tmp_out)) {
        unlink(tmp_out)
      }
    },
    add = TRUE
  )

  if (out_fmt == "duckdb") {
    db_con <- tryCatch(
      .duckdb_connect(out_path),
      error = function(e) {
        message("Cannot open DuckDB database '", out_path, "': ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(db_con)) {
      return(NULL)
    }
  } else if (out_fmt == "parquet") {
    tmp_db <- tempfile("mospi-stream-", fileext = ".duckdb")
    tmp_out <- tempfile(pattern = ".mospi-pq-", tmpdir = dirname(out_path), fileext = ".tmp")
    db_con <- tryCatch(
      .duckdb_connect(tmp_db),
      error = function(e) {
        message("Cannot open temporary DuckDB database for streaming Parquet: ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(db_con)) {
      return(NULL)
    }
    sink_tbl <- "mospi_stream_tmp"
  } else {
    tmp_out <- tempfile(pattern = ".mospi-stream-", tmpdir = dirname(out_path), fileext = ".tmp")
  }

  if (out_fmt == "duckdb") {
    tx_ok <- tryCatch(
      {
        DBI::dbBegin(db_con)
        TRUE
      },
      error = function(e) {
        message("Cannot start DuckDB transaction on '", out_path, "': ", conditionMessage(e))
        FALSE
      }
    )
    if (!isTRUE(tx_ok)) {
      return(NULL)
    }
    in_tx <- TRUE
  }

  max_end <- max(layout$end)
  n_cols <- nrow(layout)
  col_state <- new.env(parent = emptyenv())
  col_state$bad_counts <- integer(n_cols)
  col_state$saw_dot <- logical(n_cols)
  col_state$saw_int <- logical(n_cols)
  col_state$scaled <- logical(n_cols)
  col_state$mixed_conflict <- logical(n_cols)

  lines_read <- 0
  n_kept <- 0L
  n_short <- 0L
  n_width_mismatch <- 0L
  chunk_num <- 0L
  encoding_warned <- FALSE

  read_chunk <- function(n_lines) {
    withCallingHandlers(
      readLines(con_in, n = n_lines, warn = TRUE),
      warning = function(w) {
        msg <- conditionMessage(w)
        if (grepl("incomplete final line found", msg, fixed = TRUE)) {
          invokeRestart("muffleWarning")
        } else if (grepl("invalid input found on input connection", msg, fixed = TRUE)) {
          encoding_warned <<- TRUE
          invokeRestart("muffleWarning")
        }
      }
    )
  }

  write_chunk_df <- function(chunk_df, idx) {
    if (isTRUE(labels) && !is.null(ddi)) {
      chunk_df <- apply_labels(chunk_df, ddi = ddi, file = ddi_fid, as_factor = FALSE)
      if (is.null(chunk_df)) {
        return(FALSE)
      }
    }
    if (out_fmt %in% c("duckdb", "parquet")) {
      first_write <- (idx == 1L)
      DBI::dbWriteTable(
        db_con,
        name = DBI::Id(table = sink_tbl),
        value = .prepare_tabular_export(chunk_df),
        overwrite = first_write && (out_fmt == "parquet" || isTRUE(overwrite)),
        append = !first_write || (out_fmt == "duckdb" && isTRUE(append))
      )
      if (first_write && out_fmt == "duckdb" && !isTRUE(append)) {
        .apply_duckdb_column_comments(db_con, sink_tbl, chunk_df)
      }
    } else if (out_fmt == "csv") {
      utils::write.table(
        .prepare_tabular_export(chunk_df),
        file = tmp_out,
        sep = ",",
        qmethod = "double",
        row.names = FALSE,
        col.names = (idx == 1L),
        append = (idx > 1L),
        fileEncoding = "UTF-8"
      )
    } else {
      utils::write.table(
        .prepare_tabular_export(chunk_df, sanitize_tsv = TRUE),
        file = tmp_out,
        sep = "\t",
        quote = FALSE,
        row.names = FALSE,
        col.names = (idx == 1L),
        append = (idx > 1L),
        fileEncoding = "UTF-8"
      )
    }
    TRUE
  }

  while (lines_read < n_max) {
    remaining <- if (is.finite(n_max)) as.integer(min(chunk_size, n_max - lines_read)) else chunk_size
    if (remaining <= 0L) break
    raw_lines <- tryCatch(
      read_chunk(remaining),
      error = function(e) {
        message("Cannot read file '", path, "': ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(raw_lines)) {
      return(NULL)
    }
    if (length(raw_lines) == 0L) break
    if (lines_read == 0) raw_lines[1L] <- sub("^\ufeff", "", raw_lines[1L])
    lines_read <- lines_read + length(raw_lines)
    raw_lines <- sub("\r$", "", raw_lines)
    raw_lines <- raw_lines[nzchar(trimws(raw_lines))]
    if (length(raw_lines) == 0L) next

    lens <- tryCatch(nchar(raw_lines), error = function(e) NULL)
    if (is.null(lens)) {
      message("Character encoding error while streaming '", path, "'. Try encoding = 'latin1'.")
      return(NULL)
    }
    n_kept <- n_kept + length(raw_lines)
    n_short <- n_short + sum(lens < max_end)
    if (identical(pos_src, "width") && !is.na(full_width)) {
      n_width_mismatch <- n_width_mismatch + sum(lens != full_width)
    }

    chunk_num <- chunk_num + 1L
    chunk_df <- .build_chunk_df(
      raw_lines, layout,
      apply_decimals = apply_decimals,
      col_state = col_state
    )
    ok <- tryCatch(write_chunk_df(chunk_df, chunk_num), error = function(e) {
      message("Streaming write failed at chunk ", chunk_num, ": ", conditionMessage(e))
      FALSE
    })
    if (!isTRUE(ok)) {
      return(NULL)
    }
  }

  # Handle empty input file (0 kept rows) by writing schema-only table/header
  if (chunk_num == 0L) {
    empty_df <- .build_chunk_df(character(0), layout, apply_decimals = apply_decimals)
    ok <- tryCatch(write_chunk_df(empty_df, 1L), error = function(e) {
      message("Cannot write empty streaming output: ", conditionMessage(e))
      FALSE
    })
    if (!isTRUE(ok)) {
      return(NULL)
    }
  }

  if (encoding_warned) {
    warning(
      "Invalid byte sequence found in '", path, "' using encoding = '", encoding,
      "'. Streaming may have stopped early; try encoding = 'latin1'.",
      call. = FALSE
    )
  }
  if (n_short > 0L) {
    warning(n_short, " of ", n_kept, " lines are shorter than the layout width (", max_end, ").", call. = FALSE)
  } else if (identical(pos_src, "width") && n_width_mismatch > 0L) {
    warning(n_width_mismatch, " of ", n_kept, " lines do not match the summed DDI field width (", full_width, ").", call. = FALSE)
  }
  for (j in seq_len(n_cols)) {
    if (col_state$bad_counts[j] > 0L) {
      warning(
        "Column '", layout$name[j], "': ", col_state$bad_counts[j],
        " non-numeric value(s) coerced to NA during streaming.",
        call. = FALSE
      )
    }
    if (isTRUE(col_state$mixed_conflict[j])) {
      warning(
        "Column '", layout$name[j],
        "' contained integers in an earlier chunk and explicit decimals in a later chunk; re-read with stream = FALSE or apply_decimals = FALSE.",
        call. = FALSE
      )
    } else if (isTRUE(apply_decimals) && layout$decimals[j] > 0L && isTRUE(col_state$saw_dot[j])) {
      warning(
        "Column '", layout$name[j],
        "' already contains explicit decimal points; skipped implied decimal scaling.",
        call. = FALSE
      )
    }
  }
  implied_cols <- layout$name[layout$decimals > 0L & col_state$saw_int & !col_state$saw_dot & !isTRUE(apply_decimals)]
  if (length(implied_cols) > 0L) {
    message(
      "Note: DDI declares decimals > 0 for ",
      paste(implied_cols, collapse = ", "),
      ". Set apply_decimals = TRUE to scale integer values."
    )
  }

  if (out_fmt == "duckdb") {
    commit_ok <- tryCatch(
      {
        DBI::dbCommit(db_con)
        in_tx <- FALSE
        TRUE
      },
      error = function(e) {
        message("Cannot commit DuckDB transaction on '", out_path, "': ", conditionMessage(e))
        FALSE
      }
    )
    if (!isTRUE(commit_ok)) {
      return(NULL)
    }
  } else if (out_fmt == "parquet") {
    q_pq <- DBI::dbQuoteString(db_con, normalizePath(tmp_out, winslash = "/", mustWork = FALSE))
    ok <- tryCatch(
      {
        DBI::dbExecute(db_con, paste0(
          "COPY ", DBI::dbQuoteIdentifier(db_con, sink_tbl),
          " TO ", q_pq, " (FORMAT PARQUET, COMPRESSION ZSTD)"
        ))
        TRUE
      },
      error = function(e) {
        message("Streaming Parquet export failed: ", conditionMessage(e))
        FALSE
      }
    )
    if (!isTRUE(ok)) {
      return(NULL)
    }
    if (!.atomic_rename(tmp_out, out_path)) {
      message("Cannot move streamed Parquet file to '", out_path, "'.")
      return(NULL)
    }
  } else if (out_fmt %in% c("csv", "tsv")) {
    if (!.atomic_rename(tmp_out, out_path)) {
      message("Cannot move streamed file to '", out_path, "'.")
      return(NULL)
    }
  }

  out_path
}

.format_code_text <- function(x) {
  if (is.numeric(x)) {
    out <- rep(NA_character_, length(x))
    ok <- !is.na(x)
    if (any(ok)) {
      out[ok] <- trimws(format(x[ok], scientific = FALSE, trim = TRUE))
    }
    return(out)
  }
  trimws(as.character(x))
}

.normalize_code <- function(x) {
  out <- .format_code_text(x)
  is_int_like <- !is.na(out) & grepl("^-?[0-9]+(\\.0+)?$", out)
  if (any(is_int_like)) {
    vals <- sub("\\.0+$", "", out[is_int_like])
    neg <- startsWith(vals, "-")
    mag <- sub("^-", "", vals)
    mag <- sub("^0+(?=[0-9])", "", mag, perl = TRUE)
    vals <- ifelse(neg & mag != "0", paste0("-", mag), mag)
    out[is_int_like] <- vals
  }
  out
}

#' Apply variable and value labels from a DDI codebook
#'
#' Replaces coded values with their category labels from a `mospi_ddi` object
#' and optionally attaches variable descriptions to each column's `"label"`
#' attribute. Column names are matched without case sensitivity, so the
#' function works on data frames read from fixed-width text, CSV, Stata, SPSS,
#' or `.Nesstar` files.
#'
#' @param data A data frame.
#' @param ddi A `mospi_ddi` object from [get_ddi()] or [read_ddi()].
#' @param file Data file name or `file_id` within `ddi`. Not needed when the
#'   codebook lists only one file.
#' @param columns Optional character vector of column names in `data` to label.
#'   `NULL` (default) processes all columns.
#' @param as_factor If `TRUE` (default), convert value-labelled columns to
#'   factors ordered by the codebook categories. If `FALSE`, keep them as
#'   character vectors.
#' @param var_labels If `TRUE` (default), attach variable labels from
#'   `ddi$variables$label` as `attr(col, "label")`.
#' @param keep_unlabelled If `TRUE` (default), keep coded values that have no
#'   matching label in the codebook as their original code. If `FALSE`, turn
#'   unlabelled codes into `NA`.
#' @param output Optional output file path (`.csv`, `.tsv`, `.json`,
#'   `.parquet`, or `.duckdb`) written via [export_data()].
#' @param table Table name when `output` is a DuckDB database. Default is
#'   `"microdata"`.
#' @param overwrite If `TRUE` (default), replace an existing `output` file or
#'   DuckDB table.
#' @param append If `TRUE`, append rows to an existing DuckDB table (requires
#'   `overwrite = FALSE`). Default is `FALSE`.
#'
#' @return A data frame with value and variable labels applied, or `NULL` on
#'   invalid input.
#' @export
#'
#' @examplesIf requireNamespace("xml2", quietly = TRUE)
#' xml_path <- system.file("extdata", "sample-ddi.xml", package = "mospiR")
#' txt_path <- system.file("extdata", "sample-microdata.txt", package = "mospiR")
#' ddi <- read_ddi(xml_path)
#' df <- read_microdata(txt_path, ddi = ddi, file = "households")
#' labelled <- apply_labels(df, ddi = ddi, file = "households")
#' labelled
#' attr(labelled$mpce, "label")
apply_labels <- function(data, ddi, file = NULL, columns = NULL,
                         as_factor = TRUE, var_labels = TRUE,
                         keep_unlabelled = TRUE, output = NULL,
                         table = "microdata", overwrite = TRUE,
                         append = FALSE) {
  if (!is.data.frame(data)) {
    message("data must be a data frame.")
    return(NULL)
  }
  if (!is.null(output)) {
    if (is.null(.preflight_export(output, table = table, overwrite = overwrite, append = append))) {
      return(NULL)
    }
  }
  fid <- .resolve_ddi_file(ddi, file)
  if (is.null(fid)) {
    return(NULL)
  }

  target_cols <- if (is.null(columns)) {
    names(data)
  } else {
    if (!is.character(columns) || length(columns) == 0L || anyNA(columns)) {
      message("columns must be a non-empty character vector.")
      return(NULL)
    }
    missing_cols <- setdiff(columns, names(data))
    if (length(missing_cols) > 0L) {
      message("Columns not in data: ", paste(missing_cols, collapse = ", "))
      return(NULL)
    }
    unique(columns)
  }

  vals <- ddi$values[ddi$values$file_id %in% fid, , drop = FALSE]
  vars <- ddi$variables[ddi$variables$file_id %in% fid, , drop = FALSE]
  val_names_lower <- tolower(vals$name)
  var_names_lower <- tolower(vars$name)

  for (col in target_cols) {
    col_lower <- tolower(col)
    v_idx_rows <- which(val_names_lower == col_lower)
    if (length(v_idx_rows) > 0L) {
      v_map <- vals[v_idx_rows, , drop = FALSE]
      exact_codes <- .format_code_text(v_map$value)
      keep_exact <- !is.na(exact_codes) & nzchar(exact_codes) & !duplicated(exact_codes)
      exact_codes <- exact_codes[keep_exact]
      exact_labels <- v_map$label[keep_exact]

      map_codes <- .normalize_code(v_map$value)
      keep_first <- !is.na(map_codes) & !duplicated(map_codes)
      map_codes <- map_codes[keep_first]
      map_labels <- v_map$label[keep_first]

      orig_text <- .format_code_text(data[[col]])
      # Match verbatim trimmed code first (preserves distinct "01" vs "001"), then fall back to normalized code
      mapped <- exact_labels[match(orig_text, exact_codes)]
      fallback_mask <- is.na(mapped) & !is.na(orig_text) & nzchar(orig_text)
      if (any(fallback_mask)) {
        norm_codes <- .normalize_code(data[[col]][fallback_mask])
        mapped[fallback_mask] <- map_labels[match(norm_codes, map_codes)]
      }
      unlabelled <- is.na(mapped) & !is.na(orig_text) & nzchar(orig_text)
      extra_levels <- character(0)
      if (isTRUE(keep_unlabelled) && any(unlabelled)) {
        mapped[unlabelled] <- orig_text[unlabelled]
        extra_levels <- sort(unique(orig_text[unlabelled]))
      }
      if (isTRUE(as_factor)) {
        data[[col]] <- factor(mapped, levels = unique(c(exact_labels, map_labels, extra_levels)))
      } else {
        data[[col]] <- mapped
      }
    }

    if (isTRUE(var_labels) && nrow(vars) > 0L) {
      v_idx <- match(col_lower, var_names_lower)
      if (!is.na(v_idx)) {
        lbl <- vars$label[v_idx]
        if (!is.na(lbl) && nzchar(lbl)) {
          attr(data[[col]], "label") <- lbl
        }
      }
    }
  }

  if (!is.null(output)) {
    written <- export_data(
      data,
      path = output, table = table,
      overwrite = overwrite, append = append
    )
    if (is.null(written)) {
      return(NULL)
    }
  }
  data
}
