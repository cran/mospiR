MCP_URL <- "https://mcp.mospi.gov.in/mcp"

.mcp_url <- function() {
  raw <- getOption("mospiR.mcp_url", MCP_URL)
  if (!.is_safe_http_url(raw)) {
    message("Option mospiR.mcp_url must be an https:// URL (or http://localhost for local testing).")
    return(NULL)
  }
  raw
}

.empty_json_object <- function() {
  structure(list(), names = character(0))
}

.as_scalar_text <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return(NA_character_)
  }
  vals <- as.character(unlist(x, use.names = FALSE))
  vals <- trimws(vals[!is.na(vals) & nzchar(trimws(vals))])
  if (length(vals) == 0L) NA_character_ else paste(vals, collapse = "\n")
}

.parse_mcp_response_body <- function(body_text) {
  if (!.is_nonempty_string(body_text)) {
    return(NULL)
  }
  # Split SSE into blank-line-delimited event blocks (WHATWG SSE Section 9.2.6)
  blocks <- strsplit(body_text, "\r?\n\r?\n")[[1L]]
  candidates <- list()
  for (blk in blocks) {
    lines <- strsplit(blk, "\r?\n")[[1L]]
    data_lines <- grep("^data:", lines, value = TRUE)
    if (length(data_lines) > 0L) {
      payload <- paste(sub("^data:[[:space:]]?", "", data_lines), collapse = "\n")
    } else {
      payload <- trimws(blk)
    }
    if (!nzchar(payload)) {
      next
    }
    parsed <- tryCatch(
      jsonlite::fromJSON(payload, simplifyVector = FALSE),
      error = function(e) NULL
    )
    if (is.list(parsed)) {
      candidates[[length(candidates) + 1L]] <- parsed
    }
  }
  if (length(candidates) == 0L) {
    return(NULL)
  }
  # Prefer the last JSON-RPC envelope carrying result or error
  for (i in rev(seq_along(candidates))) {
    env <- candidates[[i]]
    if (!is.null(env$result) || !is.null(env$error)) {
      return(env)
    }
  }
  candidates[[length(candidates)]]
}

.mcp_tool_call <- function(tool_name, arguments = list()) {
  url <- .mcp_url()
  if (is.null(url)) {
    return(NULL)
  }
  if (length(arguments) == 0L) {
    arguments <- .empty_json_object()
  }
  retry_delay <- getOption("mospiR.retry_delay", RETRY_DELAY)
  low_speed_time <- as.integer(getOption("mospiR.low_speed_time", 60L))
  payload <- list(
    jsonrpc = "2.0",
    id = 1L,
    method = "tools/call",
    params = list(name = tool_name, arguments = arguments)
  )

  tryCatch(
    {
      req <- request(url) |>
        req_user_agent(.package_user_agent()) |>
        req_headers(Accept = "application/json, text/event-stream") |>
        req_options(
          connecttimeout = as.integer(getOption("mospiR.connect_timeout", 30L)),
          low_speed_limit = 1024L,
          low_speed_time = if (!is.na(low_speed_time) && low_speed_time > 0L) low_speed_time else 60L
        ) |>
        req_throttle(rate = getOption("mospiR.mcp_rate_limit", 30 / 60)) |>
        req_retry(
          max_tries = MAX_RETRIES,
          retry_on_failure = FALSE,
          is_transient = function(resp) {
            resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L)
          },
          backoff = function(attempt) retry_delay * (2^(attempt - 1))
        ) |>
        req_body_json(payload, auto_unbox = TRUE)

      resp <- req_perform(req)
      envelope <- .parse_mcp_response_body(resp_body_string(resp))
      if (!is.list(envelope)) {
        message("MoSPI eSankhyiki returned an empty response.")
        return(NULL)
      }
      if (is.list(envelope$error)) {
        msg <- .as_scalar_text(envelope$error$message)
        message("MoSPI eSankhyiki error: ", if (is.na(msg)) "unknown error" else msg)
        return(NULL)
      }
      res <- envelope$result
      if (!is.list(res) || !is.list(res$content) || length(res$content) == 0L) {
        message("MoSPI eSankhyiki returned no tool content.")
        return(NULL)
      }
      text_val <- if (is.list(res$content[[1L]])) res$content[[1L]]$text else NULL
      if (isTRUE(res$isError)) {
        message("MoSPI eSankhyiki error: ", .as_scalar_text(text_val))
        return(NULL)
      }
      if (!.is_nonempty_string(text_val)) {
        return(NULL)
      }
      parsed <- tryCatch(
        jsonlite::fromJSON(text_val, simplifyVector = FALSE),
        error = function(e) {
          message("MoSPI eSankhyiki: ", text_val)
          NULL
        }
      )
      if (!is.list(parsed)) {
        return(NULL)
      }
      parsed
    },
    error = function(e) {
      message("Cannot reach MoSPI eSankhyiki (", tool_name, "): ", conditionMessage(e))
      NULL
    }
  )
}

.clean_args_list <- function(args) {
  args <- args[!vapply(args, is.null, logical(1))]
  lapply(args, function(v) {
    if (is.atomic(v) && length(v) > 1L) {
      txt <- if (is.numeric(v)) {
        trimws(format(v, scientific = FALSE, trim = TRUE))
      } else {
        as.character(v)
      }
      paste(txt, collapse = ",")
    } else {
      v
    }
  })
}

.coerce_numeric_cols <- function(df) {
  if (nrow(df) == 0L) {
    return(df)
  }
  na_tokens <- c(
    "-", "--", "---", "*", "**", "***",
    "na", "n.a.", "n/a", "#n/a", "..", "...", "nr", "nil", "null"
  )
  for (nm in names(df)) {
    # Never coerce identifier/code columns (prevents schema drift across appends)
    if (grepl("(^|_)(code|id|idno)$", nm, ignore.case = TRUE)) {
      next
    }
    col <- df[[nm]]
    if (!is.character(col)) {
      next
    }
    trimmed <- trimws(col)
    is_missing <- is.na(trimmed) | !nzchar(trimmed) | (tolower(trimmed) %in% na_tokens)
    non_na <- trimmed[!is_missing]
    if (length(non_na) == 0L) {
      next
    }
    # Allow optional thousands separators (1,234.56) and leading-dot decimals (.5)
    has_comma <- grepl("^[+-]?[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?$", non_na)
    cleaned_non_na <- ifelse(has_comma, gsub(",", "", non_na, fixed = TRUE), non_na)
    # Preserve leading-zero codes and >15-digit integer IDs; coerce plain numbers
    all_num <- all(grepl("^[+-]?([0-9]+(\\.[0-9]+)?|\\.[0-9]+)$", cleaned_non_na))
    has_leading_zero <- any(grepl("^[+-]?0[0-9]", cleaned_non_na))
    too_long_int <- any(grepl("^[+-]?[0-9]{16,}$", cleaned_non_na))
    if (all_num && !has_leading_zero && !too_long_int) {
      num <- rep(NA_real_, length(trimmed))
      parsed <- suppressWarnings(as.numeric(cleaned_non_na))
      if (!any(is.na(parsed) | !is.finite(parsed))) {
        num[!is_missing] <- parsed
        df[[nm]] <- num
      }
    }
  }
  df
}

.is_record_list <- function(x) {
  is.list(x) && length(x) > 0L && is.null(names(x)) &&
    all(vapply(x, function(el) is.list(el) && !is.null(names(el)), logical(1)))
}

.is_positive_int <- function(x) {
  is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x) &&
    x >= 1 && x == floor(x) && x <= .Machine$integer.max
}

#' List aggregate datasets on MoSPI eSankhyiki
#'
#' Lists official macroeconomic, labour, price, industrial, and social datasets
#' available on MoSPI's eSankhyiki portal (`https://esankhyiki.mospi.gov.in`)
#' via the public MoSPI MCP server. No API key is necessary.
#'
#' @param query Optional text to filter datasets by code, name, description,
#'   or topic. Upper case and lower case letters are equal.
#' @param refresh If `TRUE`, fetch the list from the portal again instead of
#'   using the session cache. Default is `FALSE`.
#'
#' @return A data frame with columns `dataset`, `name`, `description`, and
#'   `use_for`, or `NULL` if the request is not successful.
#' @export
#'
#' @examplesIf nzchar(Sys.getenv("MOSPI_KEY"))
#' ds <- esankhyiki_datasets()
#' head(ds[, c("dataset", "name")])
#'
#' esankhyiki_datasets(query = "inflation")
esankhyiki_datasets <- function(query = NULL, refresh = FALSE) {
  if (!is.null(query) && !.is_nonempty_string(query)) {
    message("query must be a single non-empty character string.")
    return(NULL)
  }
  url <- .mcp_url()
  if (is.null(url)) {
    return(NULL)
  }
  cache_key <- paste0("esankhyiki:datasets:", url)
  df <- .cache_get(cache_key, refresh = refresh)
  if (is.null(df)) {
    res <- .mcp_tool_call("list_datasets")
    if (!is.list(res) || !is.list(res$datasets)) {
      return(NULL)
    }
    codes <- names(res$datasets)
    if (length(codes) == 0L) {
      df <- data.frame(
        dataset = character(0),
        name = character(0),
        description = character(0),
        use_for = character(0),
        stringsAsFactors = FALSE
      )
    } else {
      df <- data.frame(
        dataset = codes,
        name = vapply(res$datasets, function(d) .as_scalar_text(if (is.list(d)) d$name else NULL), character(1)),
        description = vapply(res$datasets, function(d) .as_scalar_text(if (is.list(d)) d$description else NULL), character(1)),
        use_for = vapply(res$datasets, function(d) .as_scalar_text(if (is.list(d)) d$use_for else NULL), character(1)),
        stringsAsFactors = FALSE,
        row.names = NULL
      )
    }
    .cache_set(cache_key, df)
  }

  if (!is.null(query) && nrow(df) > 0L) {
    clean <- function(x) {
      x <- as.character(x)
      x[is.na(x)] <- ""
      x
    }
    haystack <- paste(clean(df$dataset), clean(df$name), clean(df$description), clean(df$use_for))
    keep <- .match_catalog_query(haystack, clean(df$name), query)
    df <- df[keep, , drop = FALSE]
    rownames(df) <- NULL
  }

  df
}

#' List indicators for an eSankhyiki dataset
#'
#' Gets the available indicators and required options (for example base years
#' or classification years) for a dataset from [esankhyiki_datasets()].
#' No API key is necessary.
#'
#' @param dataset Dataset code from [esankhyiki_datasets()] (for example
#'   `"PLFS"`, `"CPI"`, `"NAS"`, `"ASI"`, `"HCES"`, `"WPI"`).
#' @param ... Optional dataset-specific arguments passed to the portal
#'   (for example `classification_year = "2008"`, `base_year = "2012"`,
#'   `frequency_code = 1L`).
#' @param refresh If `TRUE`, bypass the cache and fetch from the portal again.
#'   Default is `FALSE`.
#'
#' @return A data frame of indicators (or dataset options for datasets without
#'   sub-indicators such as CPI and IIP) with class
#'   `c("mospi_esankhyiki_indicators", "data.frame")` and attributes `dataset`,
#'   `note`, `next_step`, and `options`. Returns `NULL` if the request is not
#'   successful.
#' @export
#'
#' @examplesIf nzchar(Sys.getenv("MOSPI_KEY"))
#' esankhyiki_indicators("PLFS")
#' esankhyiki_indicators("HCES")
esankhyiki_indicators <- function(dataset, ..., refresh = FALSE) {
  if (!.is_nonempty_string(dataset)) {
    message("dataset must be a single non-empty character string.")
    return(NULL)
  }
  dots <- list(...)
  if (length(dots) > 0L && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    message("All additional arguments in `...` must be named.")
    return(NULL)
  }
  ds_code <- toupper(trimws(dataset))
  args <- .clean_args_list(c(list(dataset = ds_code), dots))
  url <- .mcp_url()
  if (is.null(url)) {
    return(NULL)
  }
  cache_key <- paste0(
    "esankhyiki:indicators:", url, ":",
    as.character(jsonlite::toJSON(args[sort(names(args))], auto_unbox = TRUE))
  )
  cached <- .cache_get(cache_key, refresh = refresh)
  if (!is.null(cached)) {
    return(cached)
  }
  res <- .mcp_tool_call("get_indicators", args)
  if (!is.list(res)) {
    return(NULL)
  }

  options_list <- list()
  df <- NULL

  if (!is.null(res$indicators_by_frequency) && is.list(res$indicators_by_frequency)) {
    parts <- lapply(names(res$indicators_by_frequency), function(grp) {
      items <- res$indicators_by_frequency[[grp]]
      if (length(items) == 0L) {
        return(NULL)
      }
      sub_df <- .rows_to_df(items)
      if (nrow(sub_df) == 0L) {
        return(NULL)
      }
      cbind(group = rep(grp, nrow(sub_df)), sub_df, stringsAsFactors = FALSE)
    })
    parts <- Filter(Negate(is.null), parts)
    if (length(parts) > 0L) {
      all_cols <- unique(unlist(lapply(parts, names), use.names = FALSE))
      parts <- lapply(parts, function(p) {
        for (cc in setdiff(all_cols, names(p))) p[[cc]] <- NA
        p[, all_cols, drop = FALSE]
      })
      df <- do.call(rbind, parts)
      rownames(df) <- NULL
    }
  } else if (.is_record_list(res$indicators)) {
    df <- .rows_to_df(res$indicators)
  } else if (.is_record_list(res$data)) {
    df <- .rows_to_df(res$data)
  } else if (is.list(res$data) && !is.null(names(res$data))) {
    if (.is_record_list(res$data$indicator)) {
      df <- .rows_to_df(res$data$indicator)
      extra_names <- setdiff(names(res$data), "indicator")
      for (nm in extra_names) {
        options_list[[nm]] <- res$data[[nm]]
      }
    } else {
      opt_rows <- lapply(names(res$data), function(nm) {
        vals <- unlist(res$data[[nm]], use.names = FALSE)
        if (length(vals) == 0L) {
          return(NULL)
        }
        data.frame(
          parameter = rep(nm, length(vals)),
          value = as.character(vals),
          stringsAsFactors = FALSE
        )
      })
      opt_rows <- Filter(Negate(is.null), opt_rows)
      if (length(opt_rows) > 0L) {
        df <- do.call(rbind, opt_rows)
        rownames(df) <- NULL
      }
      options_list <- res$data
    }
  }

  for (opt_key in c("classification_years", "base_years", "frequency")) {
    if (!is.null(res[[opt_key]]) && is.null(options_list[[opt_key]])) {
      options_list[[opt_key]] <- res[[opt_key]]
    }
  }

  if (is.null(df)) {
    df <- data.frame()
  }

  out <- structure(
    df,
    class = c("mospi_esankhyiki_indicators", "data.frame"),
    dataset = ds_code,
    note = .as_scalar_text(res[["_note"]]),
    next_step = .as_scalar_text(res$next_step),
    options = options_list
  )
  .cache_set(cache_key, out)
  out
}

#' @export
print.mospi_esankhyiki_indicators <- function(x, ...) {
  ds <- attr(x, "dataset")
  cat(
    .ui_rule(paste0("<mospi_esankhyiki_indicators: ", ds, ">"), paste0(nrow(x), " rows")),
    "\n",
    sep = ""
  )
  opts <- attr(x, "options")
  if (length(opts) > 0L) {
    opt_lbls <- character(0)
    opt_vals <- character(0)
    for (nm in names(opts)) {
      vals <- unlist(opts[[nm]], use.names = FALSE)
      if (length(vals) > 0L && length(vals) <= 10L) {
        opt_lbls <- c(opt_lbls, nm)
        opt_vals <- c(opt_vals, paste(vals, collapse = ", "))
      }
    }
    if (length(opt_lbls) > 0L) {
      cat(paste(.ui_kv(opt_lbls, opt_vals), collapse = "\n"), "\n", sep = "")
    }
  }
  cat(.ui_table(as.data.frame(x), styled = TRUE), "\n", sep = "")
  note <- attr(x, "note")
  if (length(note) == 1L && !is.na(note) && nzchar(note)) {
    cat(cli::col_silver(paste0("Note: ", note)), "\n", sep = "")
  }
  invisible(x)
}

#' Get valid filter values and parameters for an eSankhyiki dataset
#'
#' Gets the valid filter codes (such as states, years, sectors, and gender
#' codes) and accepted API parameters for a dataset and indicator.
#' Call this before [esankhyiki_data()] to find valid filter codes.
#' No API key is necessary.
#'
#' @param dataset Dataset code from [esankhyiki_datasets()] (for example
#'   `"PLFS"`, `"CPI"`, `"NAS"`).
#' @param ... Dataset-specific metadata parameters (for example
#'   `indicator_code = 1L`, `frequency_code = 1L`, `base_year = "2012"`,
#'   `level = "Group"`, `classification_year = "2008"`).
#' @param refresh If `TRUE`, bypass the cache and fetch from the portal again.
#'   Default is `FALSE`.
#'
#' @return A `mospi_esankhyiki_filters` list with elements `dataset`,
#'   `filters` (named list of data frames), `params` (data frame of accepted
#'   API parameters), `notes`, and `next_step`. Returns `NULL` if the request
#'   is not successful.
#' @export
#'
#' @examplesIf nzchar(Sys.getenv("MOSPI_KEY"))
#' f <- esankhyiki_filters("PLFS", indicator_code = 1L, frequency_code = 1L)
#' f
#' head(f$filters$state)
esankhyiki_filters <- function(dataset, ..., refresh = FALSE) {
  if (!.is_nonempty_string(dataset)) {
    message("dataset must be a single non-empty character string.")
    return(NULL)
  }
  dots <- list(...)
  if (length(dots) > 0L && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    message("All additional arguments in `...` must be named.")
    return(NULL)
  }
  ds_code <- toupper(trimws(dataset))
  args <- .clean_args_list(c(list(dataset = ds_code), dots))
  url <- .mcp_url()
  if (is.null(url)) {
    return(NULL)
  }
  cache_key <- paste0(
    "esankhyiki:filters:", url, ":",
    as.character(jsonlite::toJSON(args[sort(names(args))], auto_unbox = TRUE))
  )
  cached <- .cache_get(cache_key, refresh = refresh)
  if (!is.null(cached)) {
    return(cached)
  }
  res <- .mcp_tool_call("get_metadata", args)
  if (!is.list(res)) {
    return(NULL)
  }

  # MoSPI MCP returns filter tables under filter_values$data (PLFS),
  # data (CPI 2012, ASI, HCES, ASUSE, TUS, NFHS, GENDER), or data[[1]] (CPI 2024)
  raw_filters <- if (is.list(res$filter_values) && is.list(res$filter_values$data)) {
    res$filter_values$data
  } else if (is.list(res$filter_values) && !is.null(names(res$filter_values))) {
    res$filter_values
  } else if (is.list(res$data) && !is.null(names(res$data))) {
    res$data
  } else if (is.list(res$data) && length(res$data) == 1L &&
    is.list(res$data[[1L]]) && !is.null(names(res$data[[1L]]))) {
    res$data[[1L]]
  } else {
    list()
  }

  filter_dfs <- list()
  for (nm in names(raw_filters)) {
    entry <- raw_filters[[nm]]
    if (.is_record_list(entry)) {
      filter_dfs[[nm]] <- .rows_to_df(entry)
    } else if (is.list(entry) && length(entry) > 0L && is.null(names(entry))) {
      filter_dfs[[nm]] <- data.frame(
        value = as.character(unlist(entry, use.names = FALSE)),
        stringsAsFactors = FALSE
      )
    }
  }

  params_df <- if (.is_record_list(res$api_params)) {
    .rows_to_df(res$api_params)
  } else {
    data.frame()
  }

  notes_val <- .as_scalar_text(res$parameter_notes)
  if (is.na(notes_val)) notes_val <- .as_scalar_text(res[["_note"]])
  if (is.na(notes_val)) notes_val <- .as_scalar_text(res$note)
  next_val <- .as_scalar_text(res$next_step)
  if (is.na(next_val)) next_val <- .as_scalar_text(res[["_next_step"]])

  out <- structure(
    list(
      dataset = ds_code,
      filters = filter_dfs,
      params = params_df,
      notes = notes_val,
      next_step = next_val
    ),
    class = "mospi_esankhyiki_filters"
  )
  .cache_set(cache_key, out)
  out
}

#' @export
print.mospi_esankhyiki_filters <- function(x, ...) {
  cat(
    .ui_rule(
      paste0("<mospi_esankhyiki_filters: ", x$dataset, ">"),
      paste0(length(x$filters), " filter", if (length(x$filters) == 1L) "" else "s")
    ),
    "\n",
    sep = ""
  )
  if (length(x$filters) > 0L) {
    rows <- lapply(names(x$filters), function(nm) {
      df <- x$filters[[nm]]
      preview <- if (nrow(df) > 0L) {
        first_vals <- apply(df[seq_len(min(3L, nrow(df))), , drop = FALSE], 1L, function(r) {
          paste(trimws(as.character(r)), collapse = "=")
        })
        paste(first_vals, collapse = "; ")
      } else {
        ""
      }
      data.frame(
        filter = nm,
        values = nrow(df),
        examples = preview,
        stringsAsFactors = FALSE
      )
    })
    tbl <- do.call(rbind, rows)
    cat(.ui_table(tbl, styled = TRUE), "\n", sep = "")
  }
  if (nrow(x$params) > 0L && "name" %in% names(x$params)) {
    cat(
      cli::col_silver("API params: "),
      paste(cli::col_cyan(x$params$name), collapse = cli::col_silver(", ")),
      "\n",
      sep = ""
    )
  }
  if (length(x$notes) == 1L && !is.na(x$notes) && nzchar(x$notes)) {
    cat(cli::col_silver(paste0("Notes: ", x$notes)), "\n", sep = "")
  }
  invisible(x)
}

#' Fetch statistical data from MoSPI eSankhyiki
#'
#' Queries official aggregate statistics from MoSPI's eSankhyiki portal via the
#' public MoSPI MCP server. Use [esankhyiki_datasets()],
#' [esankhyiki_indicators()], and [esankhyiki_filters()] first to discover
#' valid filter codes. No API key is necessary.
#'
#' @param dataset Dataset code from [esankhyiki_datasets()] (for example
#'   `"CPI"`, `"PLFS"`, `"WPI"`, `"NAS"`, `"IIP"`).
#' @param filters Named list of filter key-value pairs accepted by the dataset.
#' @param ... Additional filter key-value pairs merged into `filters`.
#' @param all_pages If `TRUE`, automatically fetch all pages up to `max_pages`.
#'   Default is `FALSE` (fetch only `page`).
#' @param limit Maximum rows per page. Default is `100L`.
#' @param page Starting page number. Default is `1L`.
#' @param max_pages Maximum number of pages to fetch when `all_pages = TRUE`.
#'   Default is `50L`.
#' @param coerce_numeric If `TRUE` (default), convert numeric-looking character
#'   columns (excluding code/ID columns and leading-zero codes) to numeric.
#' @param output Optional output file path (`.csv`, `.tsv`, `.json`,
#'   `.parquet`, or `.duckdb`) written via [export_data()].
#' @param table Optional table name when `output` is a DuckDB database.
#'   Defaults to the lowercase dataset code (for example `"cpi"`).
#' @param overwrite If `TRUE` (default), replace an existing `output` file or
#'   DuckDB table.
#' @param append If `TRUE`, append rows to an existing DuckDB table (requires
#'   `overwrite = FALSE`). Default is `FALSE`.
#'
#' @return A data frame of statistical observations with pagination metadata
#'   in `attr(x, "meta_data")`, or `NULL` if the request is not successful.
#' @export
#'
#' @examplesIf nzchar(Sys.getenv("MOSPI_KEY"))
#' cpi <- esankhyiki_data(
#'   "CPI",
#'   base_year = "2012",
#'   series = "Current",
#'   year = "2025",
#'   state_code = "99",
#'   limit = 10L
#' )
#' head(cpi)
esankhyiki_data <- function(dataset, filters = list(), ...,
                            all_pages = FALSE, limit = 100L, page = 1L,
                            max_pages = 50L, coerce_numeric = TRUE,
                            output = NULL, table = NULL, overwrite = TRUE,
                            append = FALSE) {
  if (!.is_nonempty_string(dataset)) {
    message("dataset must be a single non-empty character string.")
    return(NULL)
  }
  if (!is.list(filters) || (length(filters) > 0L && (is.null(names(filters)) || any(!nzchar(names(filters)))))) {
    message("filters must be a named list.")
    return(NULL)
  }
  dots <- list(...)
  if (length(dots) > 0L && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    message("All additional filter arguments in `...` must be named.")
    return(NULL)
  }
  if (!.is_positive_int(limit) || !.is_positive_int(page) || !.is_positive_int(max_pages)) {
    message("limit, page, and max_pages must be single positive integers.")
    return(NULL)
  }

  ds_code <- toupper(trimws(dataset))
  tbl <- if (is.null(table)) tolower(ds_code) else table
  if (!is.null(output)) {
    if (is.null(.preflight_export(output, table = tbl, overwrite = overwrite, append = append))) {
      return(NULL)
    }
  }

  combined <- filters
  for (nm in names(dots)) {
    combined[[nm]] <- dots[[nm]]
  }
  combined <- .clean_args_list(combined)

  if (is.null(combined$limit)) {
    combined$limit <- as.integer(limit)
  } else if (!.is_positive_int(combined$limit)) {
    message("filters$limit must be a single positive integer.")
    return(NULL)
  }
  if (is.null(combined$page)) {
    combined$page <- as.integer(page)
  } else if (!.is_positive_int(combined$page)) {
    message("filters$page must be a single positive integer.")
    return(NULL)
  }
  start_page <- as.integer(combined$page)

  first <- .mcp_tool_call("get_data", list(dataset = ds_code, filters = combined))
  if (!is.list(first)) {
    return(NULL)
  }

  rows <- first$data
  meta <- first$meta_data

  if (!is.list(rows) || length(rows) == 0L) {
    hint <- .as_scalar_text(first$troubleshooting)
    msg <- .as_scalar_text(first$msg)
    if (!is.na(hint)) {
      message(hint)
    } else if (!is.na(msg)) {
      message("MoSPI eSankhyiki (", ds_code, "): ", msg)
    }
    df <- data.frame()
    attr(df, "meta_data") <- meta
    return(df)
  }

  total_pages <- if (is.list(meta) && !is.null(meta$totalPages)) {
    suppressWarnings(as.integer(meta$totalPages[[1L]]))
  } else {
    NA_integer_
  }

  if (isTRUE(all_pages) && !is.na(total_pages) && total_pages > start_page) {
    end_page <- as.integer(min(as.numeric(total_pages), as.numeric(start_page) + as.numeric(max_pages) - 1))
    if (total_pages > end_page) {
      message(
        "Dataset query has ", total_pages, " pages. Fetching pages ",
        start_page, " to ", end_page, " (increase max_pages to fetch more)."
      )
    }
    if (end_page > start_page) {
      page_chunks <- vector("list", end_page - start_page + 1L)
      page_chunks[[1L]] <- rows
      for (p in seq.int(start_page + 1L, end_page)) {
        page_filters <- combined
        page_filters$page <- p
        nxt <- .mcp_tool_call("get_data", list(dataset = ds_code, filters = page_filters))
        if (!is.list(nxt) || !is.list(nxt$data) || length(nxt$data) == 0L) {
          message("Stopped pagination at page ", p, " of ", end_page, ".")
          break
        }
        page_chunks[[p - start_page + 1L]] <- nxt$data
        meta <- nxt$meta_data
      }
      rows <- do.call(c, Filter(Negate(is.null), page_chunks))
    }
  } else if (!isTRUE(all_pages) && !is.na(total_pages) && total_pages > start_page) {
    total_rec <- if (is.list(meta) && !is.null(meta$totalRecords)) meta$totalRecords[[1L]] else NULL
    rec_txt <- if (!is.null(total_rec)) paste0(" (", format(total_rec, big.mark = ","), " total rows)") else ""
    message(
      "Showing page ", start_page, " of ", total_pages, rec_txt,
      ". Set all_pages = TRUE to fetch all pages."
    )
  }

  df <- .rows_to_df(rows)
  if (isTRUE(coerce_numeric)) {
    df <- .coerce_numeric_cols(df)
  }
  attr(df, "meta_data") <- meta
  if (!is.null(output)) {
    written <- export_data(
      df,
      path = output, table = tbl,
      overwrite = overwrite, append = append
    )
    if (is.null(written)) {
      return(NULL)
    }
  }
  df
}
