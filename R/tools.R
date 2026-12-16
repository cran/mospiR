#' Search across both MoSPI Microdata and eSankhyiki portals
#'
#' Searches both [list_datasets()] (`microdata.gov.in`) and
#' [esankhyiki_datasets()] (`esankhyiki.mospi.gov.in`) in one call and returns
#' a combined data frame showing matching datasets from each portal.
#' No API key is necessary.
#'
#' @param query Search text (for example `"PLFS"`, `"HCES"`, `"inflation"`,
#'   `"ASI"`). Upper case and lower case letters are equal.
#' @param refresh If `TRUE`, bypass the cache and reload both catalogs.
#'   Default is `FALSE`.
#'
#' @return A data frame with columns `portal` (`"esankhyiki"` or
#'   `"microdata"`), `id`, `title`, and `collection`, or `NULL` if `query` is
#'   invalid.
#' @export
#'
#' @examplesIf nzchar(Sys.getenv("MOSPI_KEY"))
#' mospi_search("PLFS")
mospi_search <- function(query, refresh = FALSE) {
  if (!.is_nonempty_string(query)) {
    message("query must be a single non-empty character string.")
    return(NULL)
  }

  parts <- list()

  es <- esankhyiki_datasets(query = query, refresh = refresh)
  if (is.data.frame(es) && nrow(es) > 0L) {
    parts[[length(parts) + 1L]] <- data.frame(
      portal = rep("esankhyiki", nrow(es)),
      id = as.character(es$dataset),
      title = as.character(es$name),
      collection = as.character(es$use_for),
      stringsAsFactors = FALSE
    )
  }

  md <- list_datasets(query = query, refresh = refresh)
  if (is.data.frame(md) && nrow(md) > 0L) {
    id_col <- if ("idno" %in% names(md)) as.character(md$idno) else as.character(md$id)
    title_col <- if ("title" %in% names(md)) as.character(md$title) else rep(NA_character_, nrow(md))
    repo_col <- if ("repo_title" %in% names(md)) as.character(md$repo_title) else rep(NA_character_, nrow(md))
    parts[[length(parts) + 1L]] <- data.frame(
      portal = rep("microdata", nrow(md)),
      id = id_col,
      title = title_col,
      collection = repo_col,
      stringsAsFactors = FALSE
    )
  }

  if (is.null(es) && is.null(md)) {
    return(NULL)
  }
  if (length(parts) == 0L) {
    return(data.frame(
      portal = character(0),
      id = character(0),
      title = character(0),
      collection = character(0),
      stringsAsFactors = FALSE
    ))
  }
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out
}

#' Inspect mospiR configuration, optional backends, and CLI status
#'
#' Prints a concise situation report covering `mospiR` version, masked API key
#' status, CLI availability, disk cache status, and installed optional
#' backends (`xml2`, `archive`, `unar`, `nanoparquet`, `arrow`, `duckdb`,
#' `DBI`, `readxl`, `nesstarR`). Safe to paste into bug reports because the
#' API key value is never displayed.
#'
#' @param check_network If `TRUE`, also test live connectivity to the public
#'   NADA catalog and eSankhyiki MCP endpoints. Default is `FALSE`.
#'
#' @return A `mospi_sitrep` list invisibly.
#' @export
#'
#' @examples
#' mospi_sitrep()
mospi_sitrep <- function(check_network = FALSE) {
  ver <- tryCatch(as.character(utils::packageVersion("mospiR")), error = function(e) "dev")
  key_primary <- Sys.getenv("MOSPI_KEY", unset = "")
  key_alt <- Sys.getenv("MOSPI_API_KEY", unset = "")
  key_source <- if (nzchar(key_primary)) {
    "MOSPI_KEY (set)"
  } else if (nzchar(key_alt)) {
    "MOSPI_API_KEY (set)"
  } else {
    "not set (public endpoints still work)"
  }

  cli_script <- mospi_cli_path()
  cli_on_path <- Sys.which("mospi")

  cache_dir <- mospi_cache_dir()
  cache_files <- if (dir.exists(cache_dir)) {
    cf <- list.files(cache_dir, pattern = "\\.rds$", full.names = TRUE)
    cf[!dir.exists(cf)]
  } else {
    character(0)
  }
  cache_bytes <- if (length(cache_files) > 0L) {
    sum(as.numeric(file.info(cache_files)$size), na.rm = TRUE)
  } else {
    0
  }
  cache_status <- list(
    enabled = .disk_cache_enabled(),
    dir = cache_dir,
    files = length(cache_files),
    bytes = cache_bytes
  )

  opt_pkgs <- c("xml2", "archive", "nanoparquet", "arrow", "duckdb", "DBI", "readxl", "nesstarR")
  pkg_avail <- vapply(opt_pkgs, requireNamespace, logical(1), quietly = TRUE)
  sys_tools <- c(
    unar = nzchar(Sys.which("unar")),
    lsar = nzchar(Sys.which("lsar"))
  )

  network <- NULL
  if (isTRUE(check_network)) {
    ping_get <- function(u) {
      tryCatch(
        {
          r <- request(u) |>
            req_user_agent(.package_user_agent()) |>
            req_options(connecttimeout = 10L, timeout = 15L) |>
            req_error(is_error = function(resp) FALSE) |>
            req_perform()
          paste0("HTTP ", resp_status(r))
        },
        error = function(e) paste0("error: ", conditionMessage(e))
      )
    }
    ping_mcp <- function(u) {
      tryCatch(
        {
          r <- request(u) |>
            req_user_agent(.package_user_agent()) |>
            req_headers(Accept = "application/json, text/event-stream") |>
            req_options(connecttimeout = 10L, timeout = 15L) |>
            req_body_json(list(
              jsonrpc = "2.0",
              id = 1L,
              method = "initialize",
              params = list(
                protocolVersion = "2025-03-26",
                capabilities = .empty_json_object(),
                clientInfo = list(name = "mospiR", version = ver)
              )
            ), auto_unbox = TRUE) |>
            req_error(is_error = function(resp) FALSE) |>
            req_perform()
          paste0("HTTP ", resp_status(r))
        },
        error = function(e) paste0("error: ", conditionMessage(e))
      )
    }
    b <- .base_url()
    m <- .mcp_url()
    network <- list(
      microdata = if (!is.null(b)) ping_get(paste0(b, "/catalog/search?ps=1")) else "invalid url",
      esankhyiki = if (!is.null(m)) ping_mcp(m) else "invalid url"
    )
  }

  out <- structure(
    list(
      version = ver,
      r_version = R.version.string,
      api_key = key_source,
      cli_script = cli_script,
      cli_on_path = if (nzchar(cli_on_path)) unname(cli_on_path) else NA_character_,
      cache = cache_status,
      packages = pkg_avail,
      tools = sys_tools,
      network = network
    ),
    class = "mospi_sitrep"
  )
  print(out)
  invisible(out)
}

#' @export
print.mospi_sitrep <- function(x, ...) {
  cat(
    .ui_banner(
      paste0("<mospi_sitrep>  mospiR ", x$version),
      cli::col_silver(x$r_version)
    ),
    "\n",
    sep = ""
  )

  home_dir <- sub("/+$", "", path.expand("~"))
  shorten_home <- function(p) {
    if (.is_nonempty_string(home_dir) && startsWith(p, paste0(home_dir, "/"))) {
      paste0("~", substring(p, nchar(home_dir) + 1L))
    } else {
      p
    }
  }

  key_badge <- if (grepl("\\(set\\)$", x$api_key)) {
    .ui_badge(x$api_key, "ok")
  } else {
    .ui_badge(x$api_key, "warn")
  }
  cli_badge <- if (!is.na(x$cli_on_path)) {
    .ui_badge(shorten_home(x$cli_on_path), "ok")
  } else {
    .ui_badge("not on PATH (run mospiR::install_cli())", "warn")
  }
  cache_meta <- cli::col_silver(sprintf(
    "[%d files, %s bytes] %s",
    x$cache$files, format(x$cache$bytes, big.mark = ","), shorten_home(x$cache$dir)
  ))
  cache_badge <- paste(
    if (isTRUE(x$cache$enabled)) {
      .ui_badge("enabled", "ok")
    } else {
      .ui_badge("disabled (MOSPI_CACHE=true)", "dim")
    },
    cache_meta
  )

  pkg_badges <- vapply(names(x$packages), function(nm) {
    if (isTRUE(x$packages[[nm]])) .ui_badge(nm, "ok") else .ui_badge(nm, "dim")
  }, character(1))
  tool_badges <- vapply(names(x$tools), function(nm) {
    if (isTRUE(x$tools[[nm]])) .ui_badge(nm, "ok") else .ui_badge(nm, "dim")
  }, character(1))

  labels <- c("API key", "CLI", "Disk cache", "Packages", "Tools")
  values <- c(
    key_badge,
    cli_badge,
    cache_badge,
    paste(pkg_badges, collapse = "  "),
    paste(tool_badges, collapse = "  ")
  )

  if (!is.null(x$network)) {
    fmt_net <- function(label, url, status) {
      kind <- if (grepl("^HTTP 2[0-9][0-9]$", status)) "ok" else "err"
      paste0(.ui_link(label, url), " ", .ui_badge(status, kind))
    }
    net_str <- paste(
      fmt_net("microdata.gov.in", "https://microdata.gov.in", x$network$microdata),
      fmt_net("esankhyiki", "https://esankhyiki.mospi.gov.in", x$network$esankhyiki),
      sep = "   "
    )
    labels <- c(labels, "Network")
    values <- c(values, net_str)
  }

  cat(paste(.ui_kv(labels, values), collapse = "\n"), "\n", sep = "")
  invisible(x)
}

.html_escape <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x <- gsub("'", "&#39;", x, fixed = TRUE)
  x
}

#' Generate a searchable HTML codebook view for a DDI object
#'
#' Creates a self-contained HTML codebook (requiring no external CDN or
#' internet connection) with live filtering across variable names, labels,
#' questions, and category value labels, and optionally opens it in your
#' browser or RStudio Viewer.
#'
#' @param ddi A `mospi_ddi` object from [get_ddi()] or [read_ddi()].
#' @param file Optional data file name or `file_id` to display. `NULL`
#'   (default) includes all files in the codebook.
#' @param output Optional path to write the HTML file. Defaults to a temporary
#'   `.html` file.
#' @param browse If `TRUE` (default in interactive sessions), open the HTML
#'   page via [utils::browseURL()].
#'
#' @return The path to the generated HTML file invisibly, or `NULL` on invalid
#'   input.
#' @export
#'
#' @examplesIf requireNamespace("xml2", quietly = TRUE)
#' ddi <- read_ddi(system.file("extdata", "sample-ddi.xml", package = "mospiR"))
#' html <- view_ddi(ddi, browse = FALSE)
#' file.exists(html)
#' unlink(html)
view_ddi <- function(ddi, file = NULL, output = NULL, browse = interactive()) {
  if (!inherits(ddi, "mospi_ddi")) {
    message("ddi must be a mospi_ddi object from get_ddi() or read_ddi().")
    return(invisible(NULL))
  }
  vars <- ddi$variables
  vals <- ddi$values
  if (!is.null(file)) {
    fid <- .resolve_ddi_file(ddi, file)
    if (is.null(fid)) {
      return(invisible(NULL))
    }
    vars <- vars[vars$file_id %in% fid, , drop = FALSE]
    vals <- vals[vals$file_id %in% fid, , drop = FALSE]
  }

  out_path <- if (is.null(output)) {
    tempfile("mospi-ddi-", fileext = ".html")
  } else {
    if (!.is_nonempty_string(output)) {
      message("output must be a single non-empty file path.")
      return(invisible(NULL))
    }
    if (dir.exists(output)) {
      message("Output path is an existing directory: '", output, "'")
      return(invisible(NULL))
    }
    dir.create(dirname(output), showWarnings = FALSE, recursive = TRUE)
    output
  }

  # Pre-group category value labels by (file_id, name)
  val_map <- list()
  if (nrow(vals) > 0L) {
    vkeys <- paste(vals$file_id, vals$name, sep = "\r")
    val_map <- split(vals, vkeys)
  }

  row_html <- vapply(seq_len(nrow(vars)), function(i) {
    k <- paste(vars$file_id[i], vars$name[i], sep = "\r")
    vsub <- val_map[[k]]
    cat_html <- if (!is.null(vsub) && nrow(vsub) > 0L) {
      items <- paste0(
        "<code>", .html_escape(vsub$value), "</code>: ", .html_escape(vsub$label),
        collapse = "<br/>"
      )
      paste0("<details><summary>", nrow(vsub), " codes</summary><div class='codes'>", items, "</div></details>")
    } else {
      ""
    }
    pos_txt <- if (!is.na(vars$start[i]) && !is.na(vars$end[i])) {
      paste0(vars$start[i], "-", vars$end[i], " (", vars$width[i], ")")
    } else if (!is.na(vars$width[i])) {
      paste0("w=", vars$width[i])
    } else {
      ""
    }
    paste0(
      "<tr>",
      "<td>", .html_escape(vars$file[i]), "</td>",
      "<td><code>", .html_escape(vars$name[i]), "</code></td>",
      "<td>", .html_escape(vars$label[i]),
      if (!is.na(vars$question[i]) && nzchar(vars$question[i])) {
        paste0("<div class='q'>", .html_escape(vars$question[i]), "</div>")
      } else {
        ""
      },
      "</td>",
      "<td>", .html_escape(vars$type[i]), "</td>",
      "<td>", .html_escape(pos_txt), "</td>",
      "<td>", cat_html, "</td>",
      "</tr>"
    )
  }, character(1))

  title_txt <- if (.is_nonempty_string(ddi$title)) ddi$title else "MoSPI DDI Codebook"
  idno_txt <- if (.is_nonempty_string(ddi$idno)) ddi$idno else ""

  html <- c(
    "<!DOCTYPE html><html lang='en'><head><meta charset='utf-8'/>",
    paste0("<title>", .html_escape(title_txt), "</title>"),
    "<style>",
    "body{font-family:system-ui,-apple-system,sans-serif;max-width:1200px;margin:24px auto;padding:0 16px;color:#171923;background:#f8f7f9}",
    "h1{font-size:1.35rem;margin:0 0 4px} .meta{color:#555;font-size:.9rem;margin-bottom:14px}",
    "input{width:100%;max-width:460px;padding:8px 12px;font-size:.95rem;border:1px solid #ccc;border-radius:6px;margin-bottom:14px}",
    "table{width:100%;border-collapse:collapse;background:#fff;border-radius:6px;overflow:hidden;box-shadow:0 1px 3px rgba(0,0,0,.06)}",
    "th,td{text-align:left;padding:8px 10px;border-bottom:1px solid #eceaf0;vertical-align:top;font-size:.9rem}",
    "th{background:#f1eff5;font-weight:600} code{background:#f3f1f6;padding:1px 4px;border-radius:3px;font-size:.85rem}",
    ".q{color:#5a6270;font-size:.82rem;margin-top:3px} .codes{margin-top:4px;font-size:.82rem;line-height:1.45}",
    "</style></head><body>",
    paste0("<h1>", .html_escape(title_txt), "</h1>"),
    paste0("<div class='meta'><code>", .html_escape(idno_txt), "</code> &middot; ", nrow(vars), " variables &middot; ", nrow(vals), " value labels</div>"),
    "<input id='q' type='search' placeholder='Filter variables by name, label, question, or category...' oninput='flt()'/>",
    "<table id='tbl'><thead><tr><th>File</th><th>Variable</th><th>Label / Question</th><th>Type</th><th>Pos (Width)</th><th>Values</th></tr></thead><tbody>",
    row_html,
    "</tbody></table>",
    "<script>function flt(){var q=document.getElementById('q').value.toLowerCase();var rows=document.querySelectorAll('#tbl tbody tr');for(var i=0;i<rows.length;i++){rows[i].style.display=rows[i].textContent.toLowerCase().indexOf(q)>-1?'':'none';}}</script>",
    "</body></html>"
  )

  tmp <- tempfile(pattern = ".mospi-html-", tmpdir = dirname(out_path), fileext = ".tmp")
  on.exit(unlink(tmp), add = TRUE)
  write_ok <- tryCatch(
    {
      writeLines(enc2utf8(html), con = tmp, useBytes = TRUE)
      TRUE
    },
    error = function(e) {
      message("Cannot write HTML codebook to '", out_path, "': ", conditionMessage(e))
      FALSE
    }
  )
  if (!isTRUE(write_ok) || !.atomic_rename(tmp, out_path)) {
    if (isTRUE(write_ok)) {
      message("Cannot write HTML codebook to '", out_path, "'.")
    }
    return(invisible(NULL))
  }
  if (isTRUE(browse)) {
    utils::browseURL(out_path)
  }
  invisible(out_path)
}
