.infer_export_format <- function(path, format = NULL) {
  if (!is.null(format)) {
    if (!.is_nonempty_string(format)) {
      message("format must be a single non-empty character string.")
      return(NULL)
    }
    fmt <- tolower(trimws(format))
    if (fmt == "pq") fmt <- "parquet"
    if (fmt == "ddb") fmt <- "duckdb"
    return(fmt)
  }
  ext <- tolower(tools::file_ext(path))
  switch(ext,
    "csv" = "csv",
    "tsv" = "tsv",
    "json" = "json",
    "parquet" = "parquet",
    "pq" = "parquet",
    "duckdb" = "duckdb",
    "ddb" = "duckdb",
    NULL
  )
}

.preflight_export <- function(path, format = NULL, table = "mospi_data",
                              overwrite = TRUE, append = FALSE) {
  if (!.is_nonempty_string(path)) {
    message("path must be a single non-empty character string.")
    return(NULL)
  }
  if (dir.exists(path)) {
    message("Output path is an existing directory: '", path, "'")
    return(NULL)
  }
  fmt <- .infer_export_format(path, format)
  if (is.null(fmt) || !(fmt %in% c("csv", "tsv", "json", "parquet", "duckdb"))) {
    message(
      "Cannot determine export format for '", path,
      "'. Set format to csv, tsv, json, parquet, or duckdb."
    )
    return(NULL)
  }
  if (isTRUE(append) && fmt != "duckdb") {
    message("append = TRUE is supported only for DuckDB output, not '", fmt, "'.")
    return(NULL)
  }
  if (fmt == "duckdb") {
    if (identical(trimws(path), ":memory:")) {
      message("DuckDB output path must be a file path, not ':memory:'.")
      return(NULL)
    }
    if (!.is_nonempty_string(table)) {
      message("table must be a single non-empty character string.")
      return(NULL)
    }
    if (isTRUE(overwrite) && isTRUE(append)) {
      message("Set either overwrite = TRUE or append = TRUE, not both.")
      return(NULL)
    }
    if (!requireNamespace("duckdb", quietly = TRUE) ||
      !requireNamespace("DBI", quietly = TRUE)) {
      message(
        "Writing DuckDB databases requires the duckdb and DBI packages. ",
        "Install them with install.packages(c(\"duckdb\", \"DBI\"))."
      )
      return(NULL)
    }
  } else {
    if (!isTRUE(overwrite) && file.exists(path)) {
      message("File already exists (set overwrite = TRUE to replace): '", path, "'")
      return(NULL)
    }
    if (fmt == "parquet" &&
      !requireNamespace("nanoparquet", quietly = TRUE) &&
      !requireNamespace("arrow", quietly = TRUE) &&
      !(requireNamespace("duckdb", quietly = TRUE) && requireNamespace("DBI", quietly = TRUE))) {
      message(
        "Writing Parquet requires nanoparquet, arrow, or duckdb + DBI. ",
        "Install one with install.packages(\"nanoparquet\")."
      )
      return(NULL)
    }
  }
  fmt
}

.prepare_tabular_export <- function(df, sanitize_tsv = FALSE) {
  out <- as.data.frame(df, stringsAsFactors = FALSE)
  if (isTRUE(sanitize_tsv) && !is.null(names(out))) {
    names(out) <- gsub("[\t\r\n]+", " ", names(out))
  }
  for (i in seq_along(out)) {
    col <- out[[i]]
    if (inherits(col, "POSIXlt")) {
      out[[i]] <- as.POSIXct(col)
    } else if (is.list(col)) {
      out[[i]] <- vapply(col, function(el) {
        if (is.null(el) || length(el) == 0L) {
          NA_character_
        } else {
          paste(unlist(el, use.names = FALSE), collapse = ";")
        }
      }, character(1))
    }
    if (isTRUE(sanitize_tsv)) {
      vals <- if (is.factor(out[[i]])) as.character(out[[i]]) else out[[i]]
      if (is.character(vals)) {
        out[[i]] <- gsub("[\t\r\n]+", " ", vals)
      }
    }
  }
  out
}

.duckdb_connect <- function(dbdir, read_only = FALSE) {
  drv_args <- list(dbdir = dbdir, read_only = read_only)
  if ("shared_home" %in% names(formals(duckdb::duckdb))) {
    drv_args$shared_home <- FALSE
  }
  DBI::dbConnect(do.call(duckdb::duckdb, drv_args))
}

.write_parquet_file <- function(df, path) {
  if (ncol(df) == 0L) {
    message("Cannot write Parquet file: data frame has no columns.")
    return(NULL)
  }
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  part_path <- tempfile(pattern = ".mospi-pq-", tmpdir = dirname(path), fileext = ".tmp")
  on.exit(unlink(part_path), add = TRUE)

  ok <- FALSE
  if (!ok && requireNamespace("nanoparquet", quietly = TRUE)) {
    ok <- tryCatch(
      {
        if ("compression" %in% names(formals(nanoparquet::write_parquet))) {
          nanoparquet::write_parquet(df, part_path, compression = "zstd")
        } else {
          nanoparquet::write_parquet(df, part_path)
        }
        TRUE
      },
      error = function(e) {
        unlink(part_path)
        message("nanoparquet::write_parquet() failed: ", conditionMessage(e))
        FALSE
      }
    )
  }
  if (!ok && requireNamespace("arrow", quietly = TRUE)) {
    ok <- tryCatch(
      {
        arrow::write_parquet(df, part_path, compression = "zstd")
        TRUE
      },
      error = function(e) {
        unlink(part_path)
        message("arrow::write_parquet() failed: ", conditionMessage(e))
        FALSE
      }
    )
  }
  if (!ok && requireNamespace("duckdb", quietly = TRUE) &&
    requireNamespace("DBI", quietly = TRUE)) {
    ok <- tryCatch(
      local({
        con <- .duckdb_connect(":memory:")
        on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
        duckdb::duckdb_register(con, "mospi_tmp_export", df)
        q_path <- DBI::dbQuoteString(con, normalizePath(part_path, winslash = "/", mustWork = FALSE))
        DBI::dbExecute(con, paste0("COPY mospi_tmp_export TO ", q_path, " (FORMAT PARQUET, COMPRESSION ZSTD)"))
        TRUE
      }),
      error = function(e) {
        unlink(part_path)
        message("DuckDB parquet export failed: ", conditionMessage(e))
        FALSE
      }
    )
  }

  if (!isTRUE(ok) || !file.exists(part_path)) {
    return(NULL)
  }
  if (!.atomic_rename(part_path, path)) {
    message("Cannot move Parquet file to '", path, "'.")
    return(NULL)
  }
  path
}

.apply_duckdb_column_comments <- function(con, table, data) {
  q_tbl <- DBI::dbQuoteIdentifier(con, table)
  for (col in names(data)) {
    lbl <- attr(data[[col]], "label", exact = TRUE)
    if (.is_nonempty_string(lbl)) {
      sql <- paste0(
        "COMMENT ON COLUMN ", q_tbl, ".",
        DBI::dbQuoteIdentifier(con, col),
        " IS ", DBI::dbQuoteString(con, lbl)
      )
      tryCatch(DBI::dbExecute(con, sql), error = function(e) NULL)
    }
  }
  invisible(NULL)
}

.write_duckdb_table <- function(df, path, table = "mospi_data",
                                overwrite = TRUE, append = FALSE,
                                source_data = df) {
  if (ncol(df) == 0L) {
    message("Cannot write DuckDB table '", table, "': data frame has no columns.")
    return(NULL)
  }
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  tryCatch(
    {
      con <- .duckdb_connect(path)
      on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
      DBI::dbWriteTable(
        con,
        name = DBI::Id(table = table),
        value = df,
        overwrite = isTRUE(overwrite),
        append = isTRUE(append)
      )
      if (!isTRUE(append)) {
        .apply_duckdb_column_comments(con, table, source_data)
      }
      path
    },
    error = function(e) {
      message("Cannot write DuckDB table '", table, "' in '", path, "': ", conditionMessage(e))
      NULL
    }
  )
}

#' Export a data frame to CSV, TSV, JSON, Parquet, or DuckDB
#'
#' Writes any tabular result from `mospiR` (such as [list_datasets()],
#' [read_microdata()], [apply_labels()], or [esankhyiki_data()]) to CSV, TSV,
#' JSON, Apache Parquet, or a DuckDB database table.
#'
#' Parquet output uses `nanoparquet`, `arrow`, or `duckdb` + `DBI` (whichever
#' is installed). DuckDB output uses `duckdb` and `DBI`. None of these packages
#' are required unless you export to Parquet or DuckDB.
#'
#' @param data A data frame.
#' @param path Output file path. The format is inferred from the file extension
#'   (`.csv`, `.tsv`, `.json`, `.parquet`, `.pq`, `.duckdb`, `.ddb`) unless
#'   `format` is given.
#' @param format Optional output format: `"csv"`, `"tsv"`, `"json"`,
#'   `"parquet"`, or `"duckdb"`. If `NULL` (default), inferred from `path`.
#' @param table Table name when `format = "duckdb"`. Default is `"mospi_data"`.
#' @param overwrite If `TRUE` (default), replace an existing file (or existing
#'   DuckDB table).
#' @param append If `TRUE`, append rows to an existing DuckDB table (requires
#'   `overwrite = FALSE` and `format = "duckdb"`). Default is `FALSE`.
#'
#' @return The output file path invisibly, or `NULL` if export fails.
#' @export
#'
#' @examples
#' df <- data.frame(state = c("07", "27"), value = c(10.5, 20.2))
#' out <- export_data(df, tempfile(fileext = ".csv"))
#' file.exists(out)
#' unlink(out)
export_data <- function(data, path, format = NULL, table = "mospi_data",
                        overwrite = TRUE, append = FALSE) {
  if (!is.data.frame(data)) {
    message("data must be a data frame.")
    return(invisible(NULL))
  }
  fmt <- .preflight_export(
    path = path, format = format, table = table,
    overwrite = overwrite, append = append
  )
  if (is.null(fmt)) {
    return(invisible(NULL))
  }

  if (fmt == "parquet") {
    df <- .prepare_tabular_export(data)
    return(invisible(.write_parquet_file(df, path)))
  }
  if (fmt == "duckdb") {
    df <- .prepare_tabular_export(data)
    return(invisible(.write_duckdb_table(
      df, path,
      table = table, overwrite = overwrite,
      append = append, source_data = data
    )))
  }

  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  part_path <- tempfile(pattern = ".mospi-export-", tmpdir = dirname(path), fileext = ".tmp")
  on.exit(unlink(part_path), add = TRUE)

  ok <- tryCatch(
    {
      if (fmt == "csv") {
        utils::write.csv(
          .prepare_tabular_export(data),
          file = part_path,
          row.names = FALSE,
          fileEncoding = "UTF-8"
        )
      } else if (fmt == "tsv") {
        utils::write.table(
          .prepare_tabular_export(data, sanitize_tsv = TRUE),
          file = part_path,
          sep = "\t",
          row.names = FALSE,
          quote = FALSE,
          fileEncoding = "UTF-8"
        )
      } else {
        txt <- jsonlite::toJSON(
          as.data.frame(data, stringsAsFactors = FALSE),
          auto_unbox = TRUE,
          pretty = TRUE,
          na = "null"
        )
        writeLines(enc2utf8(as.character(txt)), con = part_path, useBytes = TRUE)
      }
      TRUE
    },
    error = function(e) {
      message("Cannot write '", path, "': ", conditionMessage(e))
      FALSE
    }
  )

  if (!isTRUE(ok)) {
    return(invisible(NULL))
  }
  if (!.atomic_rename(part_path, path)) {
    message("Cannot move exported file to '", path, "'.")
    return(invisible(NULL))
  }
  invisible(path)
}
