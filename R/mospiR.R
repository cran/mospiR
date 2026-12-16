.safe_filename <- function(file_name) {
  if (!.is_nonempty_string(file_name)) {
    message("File name must be a non-empty character string.")
    return(NULL)
  }
  if (grepl("[\x01-\x1f\x7f]", file_name)) {
    message("File name contains control characters: '", file_name, "'")
    return(NULL)
  }
  cleaned <- sub("/+$", "", gsub("\\", "/", file_name, fixed = TRUE))
  leaf <- basename(cleaned)
  if (!nzchar(leaf) || leaf %in% c(".", "..") ||
    startsWith(leaf, ".") || startsWith(leaf, "-") ||
    grepl("^[A-Za-z]:", leaf) ||
    grepl('[<>:"|?*]', leaf) ||
    grepl("[ .]+$", leaf) ||
    grepl("^(CON|PRN|AUX|NUL|COM[1-9]|LPT[1-9])(\\..*)?$", leaf, ignore.case = TRUE) ||
    grepl("\\.(part|chunk)$", leaf, ignore.case = TRUE)) {
    message("File name is not safe: '", file_name, "'")
    return(NULL)
  }
  leaf
}

.looks_like_html <- function(path) {
  raw_head <- readBin(path, what = "raw", n = 512L)
  if (length(raw_head) == 0L || any(raw_head == as.raw(0L))) {
    return(FALSE)
  }
  # Strip optional UTF-8 BOM
  if (length(raw_head) >= 3L && identical(raw_head[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) {
    raw_head <- raw_head[-(1:3)]
  }
  # Match purely on ASCII bytes so binary/PDF/Latin-1 headers never fail UTF-8 conversion
  txt <- rawToChar(raw_head)
  txt <- sub("^[ \t\r\n]+", "", txt, useBytes = TRUE)
  txt <- sub("^(<!--.*?-->[ \t\r\n]*)+", "", txt, perl = TRUE, useBytes = TRUE)
  grepl(
    "^(<!doctype[ \t]+html|<html[ \t>]|<head[ \t>]|<body[ \t>]|<script[ \t>])",
    txt,
    ignore.case = TRUE,
    useBytes = TRUE
  )
}

.is_html_response <- function(resp) {
  if (!inherits(resp, "httr2_response")) {
    return(FALSE)
  }
  ct <- resp_header(resp, "content-type", default = "")
  grepl("(^|;)\\s*text/html\\b", ct, ignore.case = TRUE)
}

.fetch_catalog_page <- function(page, page_size = 500L) {
  base <- .base_url()
  if (is.null(base)) {
    return(NULL)
  }
  tryCatch(
    {
      resp <- .request_with_retry(
        paste0(base, "/catalog/search"),
        api_key = NULL,
        query = list(ps = as.integer(page_size), page = as.integer(page))
      )
      .resp_json(resp)
    },
    error = function(e) {
      message("Cannot get the dataset catalog: ", conditionMessage(e))
      NULL
    }
  )
}

.fetch_page <- function(api_key, page) {
  base <- .base_url()
  if (is.null(base)) {
    return(NULL)
  }
  tryCatch(
    {
      resp <- .request_with_retry(
        paste0(base, "/listdatasets"),
        api_key,
        query = list(page = as.integer(page))
      )
      .resp_json(resp)
    },
    error = function(e) {
      message("Cannot get the dataset list: ", conditionMessage(e))
      NULL
    }
  )
}

.collect_pages <- function(fetch_fn, max_pages = 500L) {
  first <- fetch_fn(1L)
  if (!is.list(first) || !is.list(first$result)) {
    return(NULL)
  }
  result <- first$result
  rows <- result$rows
  if (!is.list(rows)) {
    return(list())
  }
  total <- suppressWarnings(as.integer(result$total))
  limit <- suppressWarnings(as.integer(result$limit))
  if (length(total) != 1L || is.na(total) ||
    length(limit) != 1L || is.na(limit) || limit <= 0L) {
    return(rows)
  }
  pages <- min(as.integer(ceiling(total / limit)), as.integer(max_pages))
  if (pages <= 1L) {
    return(rows)
  }
  chunks <- vector("list", pages)
  chunks[[1L]] <- rows
  for (p in seq.int(2L, pages)) {
    nxt <- fetch_fn(p)
    if (!is.list(nxt) || !is.list(nxt$result)) {
      message("Cannot get page ", p, " of ", pages, ". Dataset list is incomplete.")
      return(NULL)
    }
    chunks[[p]] <- if (is.list(nxt$result$rows)) nxt$result$rows else list()
  }
  do.call(c, chunks)
}

.sort_datasets_newest <- function(df) {
  if (nrow(df) <= 1L || !"id" %in% names(df)) {
    return(df)
  }
  ids <- suppressWarnings(as.numeric(df$id))
  if (all(is.na(ids))) {
    return(df)
  }
  df <- df[order(ids, decreasing = TRUE, na.last = TRUE), , drop = FALSE]
  rownames(df) <- NULL
  df
}

.order_catalog_cols <- function(df) {
  if (nrow(df) == 0L && ncol(df) == 0L) {
    return(df)
  }
  front <- intersect(
    c("id", "idno", "title", "year_start", "year_end", "repo_title"),
    names(df)
  )
  rest <- setdiff(names(df), front)
  df[, c(front, rest), drop = FALSE]
}

.download_one_file <- function(dataset_id, file_name, b64, folder_path, api_key,
                               expected_size = NULL, progress = TRUE,
                               progress_label = NULL) {
  safe_name <- .safe_filename(file_name)
  if (is.null(safe_name)) {
    return(NULL)
  }
  ds_seg <- .url_segment(dataset_id)
  if (is.null(ds_seg)) {
    message("dataset_id is not valid for URL construction.")
    return(NULL)
  }
  if (!.is_nonempty_string(b64) || !grepl("^[A-Za-z0-9+/=_-]+$", b64)) {
    message("Cannot download '", safe_name, "': download token is missing or invalid")
    return(NULL)
  }
  base <- .base_url()
  if (is.null(base)) {
    return(NULL)
  }
  # Keep base64 '=' padding literal (portal returns HTTP 400 on '%3D'); encode '/' only
  b64_seg <- gsub("/", "%2F", b64, fixed = TRUE)
  url <- paste0(base, "/fileslist/download/", ds_seg, "/", b64_seg)
  file_path <- file.path(folder_path, safe_name)
  # Rename only when complete; a connection failure keeps the .part to resume
  part_path <- paste0(file_path, ".part")
  ext <- tolower(tools::file_ext(safe_name))
  is_html_ext <- ext %in% c("html", "htm")
  expected_bytes <- if (!is.null(expected_size)) .parse_size_string(expected_size) else NA_real_
  pb_lbl <- if (.is_nonempty_string(progress_label)) progress_label else safe_name

  tryCatch(
    {
      resp <- NULL
      if (!.resume_part(
        url, api_key, safe_name, part_path,
        is_html_ext = is_html_ext,
        progress = progress,
        progress_label = pb_lbl,
        expected_bytes = expected_bytes
      )) {
        resp <- .request_with_retry(
          url, api_key,
          path = part_path,
          progress = progress,
          progress_label = pb_lbl,
          expected_bytes = expected_bytes
        )
      }

      actual <- file.size(part_path)
      if (is.na(actual) || actual == 0) {
        unlink(part_path)
        message("Cannot download '", safe_name, "': the response body is empty")
        return(NULL)
      }

      if (!is_html_ext && (.is_html_response(resp) || .looks_like_html(part_path))) {
        unlink(part_path)
        message(
          "Cannot download '", safe_name,
          "': the portal returned an HTML page instead of the file"
        )
        return(NULL)
      }

      if (!.atomic_rename(part_path, file_path)) {
        message("Cannot move the downloaded file to '", file_path, "'")
        return(NULL)
      }

      if (!is.null(expected_size)) {
        expected_bytes <- .parse_size_string(expected_size)
        if (!is.na(expected_bytes) && actual < expected_bytes * 0.9) {
          message(
            "Warning: the size of '", safe_name, "' is not correct: ",
            "expected approximately ", expected_size, ", received ",
            format(actual, big.mark = ","), " bytes"
          )
        }
      }

      message(
        "Downloaded: ", file_path,
        " (", format(actual, big.mark = ","), " bytes)"
      )
      file_path
    },
    error = function(e) {
      # httr2 writes the HTTP error body to the .part; never resume it
      if (inherits(e, "httr2_http") || !isTRUE(file.size(part_path) > 0)) {
        unlink(part_path)
      }
      message("Cannot download '", safe_name, "': ", conditionMessage(e))
      if (isTRUE(file.size(part_path) > 0)) {
        message("The partial download is kept. The next download tries to continue it.")
      }
      NULL
    }
  )
}

#' Continue a partial download with an HTTP Range request
#'
#' FALSE (part_path removed) means download the full file again; always the
#' case on microdata.gov.in, which sends 500 for every Range request.
#' @noRd
.resume_part <- function(url, api_key, file_name, part_path,
                         is_html_ext = FALSE, progress = FALSE,
                         progress_label = NULL, expected_bytes = NA_real_) {
  from <- file.size(part_path)
  if (is.na(from) || from == 0) {
    return(FALSE)
  }
  from_str <- sprintf("%.0f", from)
  chunk_path <- tempfile(pattern = ".mospi-chunk-", tmpdir = dirname(part_path))
  on.exit(unlink(chunk_path), add = TRUE)

  use_pb <- .show_progress(progress)
  if (use_pb && is.null(getOption("cli.progress_show_after"))) {
    old_after <- options(cli.progress_show_after = 0)
    on.exit(options(old_after), add = TRUE)
  }

  # No retry: .request_with_retry() backs off on 500, a common Range rejection
  req <- .mospi_request(url, api_key) |>
    req_headers(Range = paste0("bytes=", from_str, "-")) |>
    req_error(is_error = function(resp) FALSE)
  pb <- NULL
  if (use_pb) {
    pb <- .make_download_progress(
      label = if (.is_nonempty_string(progress_label)) progress_label else file_name,
      expected_bytes = expected_bytes,
      offset_bytes = from
    )
    req <- req_options(req, noprogress = FALSE, xferinfofunction = pb$xfer)
  }
  resp <- tryCatch(
    req_perform(req, path = chunk_path),
    finally = if (!is.null(pb)) pb$close()
  )
  status <- resp_status(resp)

  if (!is_html_ext && (.is_html_response(resp) ||
    (file.exists(chunk_path) && .looks_like_html(chunk_path)))) {
    message("The server returned an HTML page when resuming '", file_name, "'. The download starts again.")
    unlink(part_path)
    return(FALSE)
  }

  # Server ignored Range and sent the full file
  if (status == 200L && isTRUE(file.size(chunk_path) > 0) &&
    .atomic_rename(chunk_path, part_path)) {
    return(TRUE)
  }

  # Strictly validate RFC 9110 Content-Range: bytes <start>-<end>/<total>
  content_range <- resp_header(resp, "content-range", default = "")
  m <- regmatches(
    content_range,
    regexec("^bytes ([0-9]+)-([0-9]+)/([0-9]+)$", content_range)
  )[[1L]]
  if (status == 206L && length(m) == 4L) {
    range_start <- as.numeric(m[2L])
    range_end <- as.numeric(m[3L])
    total <- as.numeric(m[4L])
    chunk_size <- file.size(chunk_path)
    if (isTRUE(range_start == from) &&
      isTRUE(range_end >= range_start) &&
      isTRUE(range_end - range_start + 1 == chunk_size) &&
      isTRUE(range_end + 1 == total) &&
      isTRUE(from + chunk_size == total) &&
      file.append(part_path, chunk_path)) {
      message("Resumed '", file_name, "' from byte ", format(from, big.mark = ","))
      return(TRUE)
    }
  }

  message("The server did not continue the download of '", file_name, "'. The download starts again.")
  unlink(part_path)
  FALSE
}

#' Convert a size text (for example, "116.95 MB") to bytes
#' @noRd
.parse_size_string <- function(size_str) {
  if (length(size_str) != 1L || is.null(size_str) || is.na(size_str) || !nzchar(size_str)) {
    return(NA_real_)
  }
  size_str <- trimws(as.character(size_str))
  m <- regmatches(
    size_str,
    regexec("^([0-9]+(?:\\.[0-9]+)?)\\s*(KB|MB|GB|TB|B)$", size_str, ignore.case = TRUE)
  )[[1L]]
  if (length(m) < 3L) {
    return(NA_real_)
  }
  num <- suppressWarnings(as.numeric(m[2L]))
  if (is.na(num)) {
    return(NA_real_)
  }
  unit <- toupper(m[3L])
  multiplier <- switch(unit,
    "B" = 1,
    "KB" = 1024,
    "MB" = 1024^2,
    "GB" = 1024^3,
    "TB" = 1024^4,
    1
  )
  num * multiplier
}

#' List datasets from the MoSPI Microdata Portal
#'
#' Lists all datasets from the public NADA catalog endpoint.
#' No API key is necessary for this endpoint.
#' When `page` is `NULL`, the function fetches the full catalog and keeps it in
#' memory for the current R session so later searches are fast.
#' Set `refresh = TRUE` to fetch the catalog again.
#'
#' @param api_key Optional MoSPI API key. Kept for backward compatibility and
#'   used only if the public catalog endpoint is not available.
#' @param page Page number to get. If `NULL` (default), the function gets the
#'   full catalog.
#' @param query Text to find in dataset titles, `idno` codes, and collection
#'   names. Upper case and lower case letters are equal. The comparison occurs
#'   on your computer.
#' @param refresh If `TRUE`, fetch the catalog from the portal again instead
#'   of using the session cache. Default is `FALSE`.
#'
#' @return A data frame with columns `id`, `idno`, `title`, and other catalog
#'   metadata. `NULL` if the request is not successful.
#' @export
#'
#' @examplesIf nzchar(Sys.getenv("MOSPI_KEY"))
#' datasets <- list_datasets()
#' head(datasets[, c("idno", "title")])
#'
#' plfs <- list_datasets(query = "PLFS")
#' head(plfs[, c("idno", "title")])
list_datasets <- function(api_key = NULL, page = NULL, query = NULL,
                          refresh = FALSE) {
  if (!is.null(query) && !.is_nonempty_string(query)) {
    message("query must be a single non-empty character string.")
    return(NULL)
  }
  if (!is.null(page)) {
    if (!is.numeric(page) || length(page) != 1L || is.na(page) ||
      !is.finite(page) || page < 1 || page != floor(page) ||
      page > .Machine$integer.max) {
      message("page must be a single positive integer.")
      return(NULL)
    }
    data <- .fetch_catalog_page(page, page_size = 15L)
    if ((!is.list(data) || !is.list(data$result)) && .is_nonempty_string(api_key)) {
      data <- .fetch_page(api_key, page)
    }
    if (!is.list(data) || !is.list(data$result)) {
      return(NULL)
    }
    df <- .order_catalog_cols(.rows_to_df(data$result$rows))
  } else {
    base <- .base_url()
    if (is.null(base)) {
      return(NULL)
    }
    cache_key <- paste0("catalog:public:", base)
    df <- .cache_get(cache_key, refresh = refresh)
    if (is.null(df)) {
      used_auth <- FALSE
      rows <- .collect_pages(function(p) .fetch_catalog_page(p, page_size = 500L))
      if (is.null(rows) && .is_nonempty_string(api_key)) {
        used_auth <- TRUE
        rows <- .collect_pages(function(p) .fetch_page(api_key, p))
      }
      if (is.null(rows)) {
        return(NULL)
      }
      df <- .order_catalog_cols(.sort_datasets_newest(.rows_to_df(rows)))
      if (!used_auth) {
        .cache_set(cache_key, df)
      }
    }
  }

  if (!is.null(query)) {
    if (nrow(df) == 0L) {
      return(df)
    }
    search_cols <- intersect(c("title", "idno", "repo_title"), names(df))
    if (length(search_cols) == 0L) {
      return(df[0L, , drop = FALSE])
    }
    haystack <- do.call(paste, lapply(search_cols, function(col) {
      vals <- as.character(df[[col]])
      vals[is.na(vals)] <- ""
      vals
    }))
    titles <- if ("title" %in% names(df)) as.character(df$title) else rep("", nrow(df))
    keep <- .match_catalog_query(haystack, titles, query)
    df <- df[keep, , drop = FALSE]
    rownames(df) <- NULL
  }

  df
}

.normalize_dataset_id_arg <- function(dataset_id) {
  if (is.numeric(dataset_id) && length(dataset_id) == 1L &&
    !is.na(dataset_id) && is.finite(dataset_id) &&
    dataset_id >= 1 && dataset_id == floor(dataset_id)) {
    return(sprintf("%.0f", dataset_id))
  }
  if (.is_nonempty_string(dataset_id)) {
    trimmed <- trimws(dataset_id)
    if (nzchar(trimmed)) {
      return(trimmed)
    }
  }
  message("dataset_id must be a single positive integer id or non-empty idno.")
  NULL
}

.resolve_dataset_idno <- function(dataset_id) {
  id_chr <- .normalize_dataset_id_arg(dataset_id)
  if (is.null(id_chr)) {
    return(NULL)
  }

  if (!grepl("^[0-9]+$", id_chr)) {
    return(id_chr)
  }

  catalog <- list_datasets()
  if (is.null(catalog) || nrow(catalog) == 0L || !all(c("id", "idno") %in% names(catalog))) {
    message("Cannot look up numeric dataset id '", id_chr, "' in the catalog.")
    return(NULL)
  }
  idx <- match(id_chr, as.character(catalog$id))
  if (is.na(idx)) {
    message("Dataset id '", id_chr, "' is not in the catalog.")
    return(NULL)
  }
  as.character(catalog$idno[idx])
}

.resolve_dataset_numeric_id <- function(dataset_id) {
  id_chr <- .normalize_dataset_id_arg(dataset_id)
  if (is.null(id_chr)) {
    return(NULL)
  }

  if (grepl("^[0-9]+$", id_chr)) {
    return(id_chr)
  }

  meta <- get_metadata(id_chr)
  if (is.null(meta) || is.null(meta$id) || is.na(meta$id) || !grepl("^[0-9]+$", meta$id)) {
    message("Cannot resolve numeric portal id for dataset '", id_chr, "'.")
    return(NULL)
  }
  as.character(meta$id)
}

#' Get public study metadata for a dataset
#'
#' Gets study metadata from the public NADA catalog endpoint.
#' No API key is necessary.
#'
#' @param dataset_id Dataset `idno` (for example `"DDI-IND-CSO-PLFS-2020-21"`)
#'   or numeric portal `id` (for example `206`).
#'
#' @return A `mospi_metadata` list with study fields (`id`, `idno`, `title`,
#'   `year_start`, `year_end`, `nation`, `repository`, `abstract`, `variables`,
#'   `views`, `downloads`, `access_type`, `url`), or `NULL` if the request is
#'   not successful.
#' @export
#'
#' @examplesIf nzchar(Sys.getenv("MOSPI_KEY"))
#' meta <- get_metadata("DDI-IND-CSO-PLFS-2020-21")
#' meta
get_metadata <- function(dataset_id) {
  idno <- .resolve_dataset_idno(dataset_id)
  if (is.null(idno)) {
    return(NULL)
  }
  seg <- .url_segment(idno)
  if (is.null(seg)) {
    message("dataset_id is not valid.")
    return(NULL)
  }
  base <- .base_url()
  if (is.null(base)) {
    return(NULL)
  }
  url <- paste0(base, "/catalog/", seg)
  tryCatch(
    {
      resp <- .request_with_retry(url, api_key = NULL)
      body <- .resp_json(resp)
      ds <- if (is.list(body)) body$dataset else NULL
      if (!is.list(ds)) {
        message("No metadata returned for dataset '", idno, "'.")
        return(NULL)
      }
      scalar_chr <- function(x) {
        if (is.null(x) || length(x) == 0L) {
          return(NA_character_)
        }
        first <- x[[1L]]
        if (is.null(first) || length(first) == 0L) {
          return(NA_character_)
        }
        val <- trimws(as.character(first))
        if (length(val) == 1L && !is.na(val) && nzchar(val)) val else NA_character_
      }
      scalar_int <- function(x) {
        if (is.null(x) || length(x) == 0L) {
          return(NA_integer_)
        }
        first <- x[[1L]]
        if (is.null(first) || length(first) == 0L) {
          return(NA_integer_)
        }
        val <- suppressWarnings(as.integer(first))
        if (length(val) == 1L) val else NA_integer_
      }
      year_val <- function(x) {
        v <- scalar_int(x)
        if (!is.na(v) && v == 0L) NA_integer_ else v
      }
      study_info <- NULL
      if (is.list(ds$metadata) && is.list(ds$metadata$study_desc) &&
        is.list(ds$metadata$study_desc$study_info)) {
        study_info <- ds$metadata$study_desc$study_info
      }
      id_str <- scalar_chr(ds$id)
      root <- .portal_root()
      url_val <- if (!is.na(id_str) && grepl("^[0-9]+$", id_str) && !is.null(root)) {
        paste0(root, "/catalog/", id_str)
      } else {
        NA_character_
      }
      structure(
        list(
          id = id_str,
          idno = scalar_chr(ds$idno),
          title = scalar_chr(ds$title),
          year_start = year_val(ds$year_start),
          year_end = year_val(ds$year_end),
          nation = scalar_chr(ds$nation),
          repository = scalar_chr(ds$repositoryid),
          abstract = if (is.list(study_info)) scalar_chr(study_info$abstract) else NA_character_,
          variables = scalar_int(ds$varcount),
          views = scalar_int(ds$total_views),
          downloads = scalar_int(ds$total_downloads),
          access_type = scalar_chr(ds$data_access_type),
          url = url_val
        ),
        class = "mospi_metadata"
      )
    },
    error = function(e) {
      message("Cannot get metadata for '", idno, "': ", conditionMessage(e))
      NULL
    }
  )
}

#' @export
print.mospi_metadata <- function(x, ...) {
  title_txt <- if (.is_nonempty_string(x$title)) x$title else "(untitled study)"
  sub_txt <- paste0(
    cli::col_cyan(if (.is_nonempty_string(x$idno)) x$idno else ""),
    if (.is_nonempty_string(x$id)) cli::col_silver(paste0("  (id: ", x$id, ")")) else ""
  )
  cat(.ui_banner(paste0("<mospi_metadata>  ", title_txt), sub_txt), "\n", sep = "")

  labels <- character(0)
  values <- character(0)
  if (!is.na(x$repository)) {
    labels <- c(labels, "Collection")
    values <- c(values, x$repository)
  }
  if (!is.na(x$year_start) || !is.na(x$year_end)) {
    yr_vals <- unique(c(x$year_start, x$year_end))
    yrs <- paste(yr_vals[!is.na(yr_vals)], collapse = "-")
    labels <- c(labels, "Years")
    values <- c(values, yrs)
  }
  if (!is.na(x$variables)) {
    labels <- c(labels, "Variables")
    values <- c(values, format(x$variables, big.mark = ","))
  }
  if (!is.na(x$downloads)) {
    labels <- c(labels, "Downloads")
    values <- c(values, format(x$downloads, big.mark = ","))
  }
  if (!is.na(x$access_type)) {
    labels <- c(labels, "Access")
    values <- c(values, x$access_type)
  }
  if (!is.na(x$url)) {
    labels <- c(labels, "URL")
    values <- c(values, cli::col_cyan(.ui_link(x$url, x$url)))
  }
  if (length(labels) > 0L) {
    cat(paste(.ui_kv(labels, values), collapse = "\n"), "\n", sep = "")
  }
  invisible(x)
}

#' List files available for a dataset
#'
#' @param dataset_id Dataset `idno` (for example `"DDI-IND-NSO-ASI-2020-21"`)
#'   or numeric portal `id` (for example `206`).
#' @param api_key MoSPI API key. If `NULL` (default), read from `MOSPI_KEY`
#'   (or `MOSPI_API_KEY`) via [mospi_api_key()].
#'
#' @return A data frame with the columns `name`, `base64`, `size`, and other
#'   columns. `NULL` if the request is not successful.
#' @export
#'
#' @examplesIf nzchar(Sys.getenv("MOSPI_KEY"))
#' files <- list_files("DDI-IND-NSO-ASI-2020-21")
#' files[, c("name", "size")]
list_files <- function(dataset_id, api_key = NULL) {
  idno <- .resolve_dataset_idno(dataset_id)
  if (is.null(idno)) {
    return(NULL)
  }
  seg <- .url_segment(idno)
  if (is.null(seg)) {
    message("dataset_id is not valid.")
    return(NULL)
  }
  base <- .base_url()
  if (is.null(base)) {
    return(NULL)
  }
  api_key <- .resolve_api_key(api_key)
  if (is.null(api_key)) {
    return(NULL)
  }
  url <- paste0(base, "/datasets/", seg, "/fileslist")
  tryCatch(
    {
      resp <- .request_with_retry(url, api_key)
      data <- .resp_json(resp)
      files <- if (is.list(data)) data$files else NULL
      if (length(files) == 0L) {
        return(data.frame())
      }
      .rows_to_df(files)
    },
    error = function(e) {
      message("Cannot get the file list for '", idno, "': ", conditionMessage(e))
      NULL
    }
  )
}

#' Download a single file from a dataset
#'
#' @param dataset_id Dataset `idno` or numeric portal `id`.
#' @param file_name File name from the `name` column of [list_files()].
#' @param folder_path Destination directory. The function makes the directory
#'   if it does not exist.
#' @param api_key MoSPI API key. If `NULL` (default), read from `MOSPI_KEY`
#'   (or `MOSPI_API_KEY`) via [mospi_api_key()].
#' @param .files_cache A file list from [list_files()]. If `NULL` (default),
#'   the function gets the file list from the portal. Use this argument when
#'   you download many files from one dataset. This prevents more API requests.
#' @param overwrite If `FALSE` (default), skip the download when a non-empty
#'   file already exists in `folder_path`.
#' @param manifest If `TRUE`, record the downloaded file in
#'   `mospi-manifest.csv` inside `folder_path`. You can also pass a custom
#'   manifest file name or path. Default is `FALSE`.
#' @param progress If `TRUE` (default), display a live download progress bar
#'   in interactive R sessions and terminal CLI runs. Set `FALSE` (or
#'   `options(mospiR.progress = FALSE)`) to disable.
#'
#' @return The path of the saved file, as an invisible value. `NULL` if the
#'   download is not successful.
#' @export
#'
#' @examplesIf nzchar(Sys.getenv("MOSPI_KEY"))
#' path <- download_file(
#'   "DDI-IND-NSO-ASI-2020-21", "DDI-IND-NSO-ASI-2020-21.xml",
#'   tempdir()
#' )
download_file <- function(dataset_id, file_name, folder_path, api_key = NULL,
                          .files_cache = NULL, overwrite = FALSE,
                          manifest = FALSE, progress = TRUE) {
  if (!.is_nonempty_string(folder_path)) {
    message("folder_path must be a single non-empty character string.")
    return(invisible(NULL))
  }
  safe_name <- .safe_filename(file_name)
  if (is.null(safe_name)) {
    return(invisible(NULL))
  }
  if (!isFALSE(manifest)) {
    mpath <- .resolve_manifest_path(folder_path, manifest)
    if (!is.null(mpath) &&
      identical(
        tolower(suppressWarnings(normalizePath(file.path(folder_path, safe_name), winslash = "/", mustWork = FALSE))),
        tolower(suppressWarnings(normalizePath(mpath, winslash = "/", mustWork = FALSE)))
      )) {
      message("Refusing to overwrite manifest file '", safe_name, "'.")
      return(invisible(NULL))
    }
  }

  dest <- file.path(folder_path, safe_name)
  if (!isTRUE(overwrite) && file.exists(dest) && !dir.exists(dest) && isTRUE(file.size(dest) > 0)) {
    message("SKIP (exists): ", dest)
    if (!isFALSE(manifest)) {
      ds_label <- if (.is_nonempty_string(dataset_id)) {
        dataset_id
      } else if (length(dataset_id) >= 1L && !is.na(dataset_id[[1L]])) {
        as.character(dataset_id[[1L]])
      } else {
        NA_character_
      }
      .update_manifest_for_file(folder_path, ds_label, dest, manifest)
    }
    return(invisible(dest))
  }

  idno <- .resolve_dataset_idno(dataset_id)
  if (is.null(idno)) {
    return(invisible(NULL))
  }
  api_key <- .resolve_api_key(api_key)
  if (is.null(api_key)) {
    return(invisible(NULL))
  }

  dir.create(folder_path, showWarnings = FALSE, recursive = TRUE)

  files <- .files_cache
  if (is.null(files)) {
    files <- list_files(idno, api_key)
  }
  if (is.null(files) || !is.data.frame(files) || !all(c("name", "base64") %in% names(files))) {
    message("Cannot get a valid file list.")
    return(invisible(NULL))
  }

  idx <- which(files$name == file_name)
  if (length(idx) == 0L) {
    message("File '", file_name, "' is not in dataset '", idno, "'.")
    message("Available files: ", paste(files$name, collapse = ", "))
    return(invisible(NULL))
  }

  expected <- if ("size" %in% names(files)) files$size[idx[1L]] else NULL
  out <- .download_one_file(
    idno, file_name, files$base64[idx[1L]], folder_path, api_key,
    expected_size = expected,
    progress = progress
  )
  if (!is.null(out) && !isFALSE(manifest)) {
    .update_manifest_for_file(folder_path, idno, out, manifest)
  }
  invisible(out)
}

#' Download all files for a dataset
#'
#' @param dataset_id Dataset `idno` or numeric portal `id`.
#' @param folder_path Destination directory. The function makes the directory
#'   if it does not exist.
#' @param api_key MoSPI API key. If `NULL` (default), read from `MOSPI_KEY`
#'   (or `MOSPI_API_KEY`) via [mospi_api_key()].
#' @param overwrite If `FALSE` (default), the function does not download the
#'   files that are already in `folder_path`.
#' @param pattern Optional regular expression to select file names to download
#'   (for example `"Csv\\\\.zip$"`). Upper case and lower case letters are
#'   equal.
#' @param manifest If `TRUE`, record downloaded files in `mospi-manifest.csv`
#'   inside `folder_path`. You can also pass a custom manifest file name or
#'   path. Default is `FALSE`.
#' @param progress If `TRUE` (default), display a live download progress bar
#'   for each file in interactive R sessions and terminal CLI runs. Set `FALSE`
#'   (or `options(mospiR.progress = FALSE)`) to disable.
#'
#' @return A character vector of the paths of the saved files, as an
#'   invisible value.
#' @export
#'
#' @examplesIf nzchar(Sys.getenv("MOSPI_KEY"))
#' \donttest{
#' # This dataset is approximately 270 MB.
#' paths <- download_dataset("DDI-IND-NSO-ASI-2020-21", tempdir())
#' }
download_dataset <- function(dataset_id, folder_path, api_key = NULL,
                             overwrite = FALSE, pattern = NULL,
                             manifest = FALSE, progress = TRUE) {
  if (!.is_nonempty_string(folder_path)) {
    message("folder_path must be a single non-empty character string.")
    return(invisible(character(0)))
  }
  if (!is.null(pattern) && !.is_nonempty_string(pattern)) {
    message("pattern must be a single non-empty character string.")
    return(invisible(character(0)))
  }
  idno <- .resolve_dataset_idno(dataset_id)
  if (is.null(idno)) {
    return(invisible(character(0)))
  }
  api_key <- .resolve_api_key(api_key)
  if (is.null(api_key)) {
    return(invisible(character(0)))
  }

  dir.create(folder_path, showWarnings = FALSE, recursive = TRUE)

  files <- list_files(idno, api_key)
  if (is.null(files) || !is.data.frame(files)) {
    message("Cannot get the file list.")
    return(invisible(character(0)))
  }
  if (nrow(files) == 0L) {
    message("Dataset '", idno, "' has no files.")
    return(invisible(character(0)))
  }
  if (!all(c("name", "base64") %in% names(files))) {
    message("File list for dataset '", idno, "' is missing required columns.")
    return(invisible(character(0)))
  }

  if (!is.null(pattern)) {
    keep <- tryCatch(
      grepl(pattern, files$name, ignore.case = TRUE),
      error = function(e) {
        message("Invalid regular expression in pattern: ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(keep)) {
      return(invisible(character(0)))
    }
    files <- files[keep, , drop = FALSE]
    if (nrow(files) == 0L) {
      message("No files in dataset '", idno, "' match pattern '", pattern, "'.")
      return(invisible(character(0)))
    }
  }

  message("Dataset '", idno, "': ", nrow(files), " files to download")

  mpath_norm <- if (!isFALSE(manifest)) {
    mp <- .resolve_manifest_path(folder_path, manifest)
    if (!is.null(mp)) tolower(suppressWarnings(normalizePath(mp, winslash = "/", mustWork = FALSE))) else NULL
  } else {
    NULL
  }

  seen_names <- character(0)
  results <- vector("list", nrow(files))
  for (i in seq_len(nrow(files))) {
    safe_name <- .safe_filename(files$name[i])
    if (is.null(safe_name)) {
      next
    }
    low_name <- tolower(safe_name)
    if (low_name %in% seen_names) {
      message("Skipping duplicate file name '", safe_name, "'.")
      next
    }
    seen_names <- c(seen_names, low_name)

    dest <- file.path(folder_path, safe_name)
    if (!is.null(mpath_norm) &&
      identical(tolower(suppressWarnings(normalizePath(dest, winslash = "/", mustWork = FALSE))), mpath_norm)) {
      message("Skipping file that collides with manifest: '", safe_name, "'.")
      next
    }

    if (!isTRUE(overwrite) && file.exists(dest) && !dir.exists(dest) && isTRUE(file.size(dest) > 0)) {
      message("  [", i, "/", nrow(files), "] SKIP (exists): ", safe_name)
      if (!isFALSE(manifest)) {
        .update_manifest_for_file(folder_path, idno, dest, manifest)
      }
      results[[i]] <- dest
      next
    }
    expected <- if ("size" %in% names(files)) files$size[i] else NULL
    pb_lbl <- paste0("[", i, "/", nrow(files), "] ", safe_name)
    out <- .download_one_file(
      idno, files$name[i], files$base64[i], folder_path, api_key,
      expected_size = expected,
      progress = progress,
      progress_label = pb_lbl
    )
    if (!is.null(out) && !isFALSE(manifest)) {
      .update_manifest_for_file(folder_path, idno, out, manifest)
    }
    results[[i]] <- out
  }

  invisible(as.character(unlist(Filter(Negate(is.null), results))))
}
