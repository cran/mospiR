BASE_URL <- "https://microdata.gov.in/NADA/index.php/api"
MAX_RETRIES <- 6L
RETRY_DELAY <- 2

#' @importFrom httr2 request req_headers req_user_agent req_options
#'   req_url_query req_body_json req_throttle req_retry req_error
#'   req_perform resp_status resp_header resp_body_json resp_body_string
NULL

.mospi_cache <- new.env(parent = emptyenv())

.is_nonempty_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

.is_safe_http_url <- function(url) {
  .is_nonempty_string(url) &&
    (grepl("^https://[^[:space:]]+$", url) ||
      grepl("^http://(localhost|127\\.0\\.0\\.1)(:[0-9]+)?(/[^[:space:]]*)?$", url))
}

.base_url <- function() {
  raw <- getOption("mospiR.base_url", BASE_URL)
  if (!.is_safe_http_url(raw)) {
    message("Option mospiR.base_url must be an https:// URL (or http://localhost for local testing).")
    return(NULL)
  }
  sub("/+$", "", raw)
}

.portal_root <- function() {
  b <- .base_url()
  if (is.null(b)) {
    return(NULL)
  }
  sub("/api$", "", b)
}

.clear_cache <- function() {
  rm(list = ls(envir = .mospi_cache, all.names = TRUE), envir = .mospi_cache)
  invisible(NULL)
}

.atomic_rename <- function(from, to) {
  if (!file.exists(from)) {
    return(FALSE)
  }
  if (.Platform$OS.type == "windows" && file.exists(to)) {
    unlink(to)
  }
  file.rename(from, to)
}

#' Read the MoSPI API key from the environment
#'
#' Reads the API key from the `MOSPI_KEY` environment variable.
#' If `MOSPI_KEY` is not set, the function checks `MOSPI_API_KEY`.
#' Add `MOSPI_KEY=your-key-here` to `~/.Renviron` so you do not have to pass
#' the key in every function call.
#'
#' @return A single character string with the API key, or `NULL` if no key is
#'   set.
#' @export
#'
#' @examples
#' key <- mospi_api_key()
#' is.character(key) || is.null(key)
mospi_api_key <- function() {
  key <- Sys.getenv("MOSPI_KEY", unset = "")
  if (!nzchar(key)) {
    key <- Sys.getenv("MOSPI_API_KEY", unset = "")
  }
  if (!nzchar(key)) {
    message(
      "MoSPI API key is not set. Add MOSPI_KEY=your-key to ~/.Renviron ",
      "or pass api_key directly."
    )
    return(NULL)
  }
  key
}

.resolve_api_key <- function(api_key = NULL) {
  if (is.null(api_key)) {
    return(mospi_api_key())
  }
  if (!.is_nonempty_string(api_key)) {
    message("api_key must be a non-empty character string.")
    return(NULL)
  }
  api_key
}

.url_segment <- function(x) {
  s <- as.character(x)
  if (length(s) != 1L || is.na(s) || !nzchar(s) || s %in% c(".", "..") ||
    grepl("[\x01-\x1f\x7f]", s)) {
    return(NULL)
  }
  utils::URLencode(s, reserved = TRUE, repeated = TRUE)
}

.package_user_agent <- function() {
  ver <- tryCatch(
    as.character(utils::packageVersion("mospiR")),
    error = function(e) "dev"
  )
  paste0("mospiR/", ver, " (https://mospir.saketlab.org)")
}

# One rate limit per host name, shared across all requests
.mospi_request <- function(url, api_key = NULL) {
  connect_timeout <- suppressWarnings(as.integer(getOption("mospiR.connect_timeout", 30L)))
  low_speed_time <- suppressWarnings(as.integer(getOption("mospiR.low_speed_time", 60L)))
  req <- request(url) |>
    req_user_agent(.package_user_agent()) |>
    req_options(
      connecttimeout = if (length(connect_timeout) == 1L && !is.na(connect_timeout) && connect_timeout > 0L) connect_timeout else 30L,
      low_speed_limit = 1024L,
      low_speed_time = if (length(low_speed_time) == 1L && !is.na(low_speed_time) && low_speed_time > 0L) low_speed_time else 60L
    ) |>
    req_throttle(rate = getOption("mospiR.rate_limit", 10 / 60))

  if (!is.null(api_key) && nzchar(api_key)) {
    # Never forward X-API-KEY across HTTP redirects to third-party hosts
    req <- req |>
      req_headers("X-API-KEY" = api_key, .redact = "X-API-KEY") |>
      req_options(followlocation = FALSE)
  }
  req
}

.url_origin <- function(url) {
  tolower(sub("^(https?://[^/?#]+).*$", "\\1", url, ignore.case = TRUE))
}

.resolve_redirect_url <- function(base_url, loc) {
  if (grepl("^https?://", loc, ignore.case = TRUE)) {
    return(loc)
  }
  if (startsWith(loc, "//")) {
    scheme <- sub("://.*$", ":", base_url)
    return(paste0(scheme, loc))
  }
  origin <- sub("^(https?://[^/?#]+).*$", "\\1", base_url, ignore.case = TRUE)
  if (startsWith(loc, "/")) {
    return(paste0(origin, loc))
  }
  base_dir <- sub("/[^/?#]*([?#].*)?$", "/", base_url)
  paste0(base_dir, loc)
}

.fmt_bytes <- function(n) {
  if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 0) {
    return("0 B")
  }
  if (n >= 1024^3) {
    sprintf("%.2f GB", n / 1024^3)
  } else if (n >= 1024^2) {
    sprintf("%.1f MB", n / 1024^2)
  } else if (n >= 1024) {
    sprintf("%.1f KB", n / 1024)
  } else {
    sprintf("%.0f B", n)
  }
}

.show_progress <- function(progress = TRUE) {
  if (!isTRUE(progress)) {
    return(FALSE)
  }
  opt <- getOption("mospiR.progress", NULL)
  if (is.logical(opt) && length(opt) == 1L && !is.na(opt)) {
    return(opt)
  }
  if (identical(Sys.getenv("TESTTHAT"), "true") ||
    isTRUE(getOption("knitr.in.progress"))) {
    return(FALSE)
  }
  interactive() || isTRUE(cli::is_dynamic_tty())
}

.make_download_progress <- function(label = "Downloading",
                                    expected_bytes = NA_real_,
                                    offset_bytes = 0,
                                    env = parent.frame()) {
  lbl <- if (.is_nonempty_string(label)) label else "Downloading"
  safe_lbl <- gsub("([{}])", "\\1\\1", lbl)
  exp_b <- if (is.numeric(expected_bytes) && length(expected_bytes) == 1L &&
    !is.na(expected_bytes) && is.finite(expected_bytes) && expected_bytes > 0) {
    as.numeric(expected_bytes)
  } else {
    NA_real_
  }
  off_b <- if (is.numeric(offset_bytes) && length(offset_bytes) == 1L &&
    !is.na(offset_bytes) && offset_bytes > 0) {
    as.numeric(offset_bytes)
  } else {
    0
  }

  pb_id <- NULL
  pb_total <- NA_real_
  t0 <- proc.time()[[3L]]
  last_t <- 0

  close_pb <- function() {
    if (!is.null(pb_id)) {
      tryCatch(cli::cli_progress_done(id = pb_id, .envir = env), error = function(e) NULL)
      pb_id <<- NULL
    }
  }

  xfer <- function(down, up) {
    dltotal <- as.numeric(down[[1L]])
    dlnow <- as.numeric(down[[2L]])
    if (dltotal == 0 && dlnow == 0) {
      return(TRUE)
    }
    now_t <- proc.time()[[3L]]
    total_eff <- if (dltotal > 0) dltotal + off_b else exp_b
    cur <- dlnow + off_b
    done_now <- dltotal > 0 && dlnow >= dltotal

    if (is.null(pb_id)) {
      pb_total <<- total_eff
      elapsed <- max(now_t - t0, 0.05)
      rate <- paste0(.fmt_bytes(dlnow / elapsed), "/s")
      tryCatch(
        {
          if (!is.na(pb_total) && pb_total > 0) {
            st <- paste0(.fmt_bytes(cur), "/", .fmt_bytes(pb_total), " ", rate)
            pb_id <<- cli::cli_progress_bar(
              total = pb_total,
              status = st,
              format = paste0("{cli::pb_spin} ", safe_lbl, " {cli::pb_bar} {cli::pb_percent} {cli::pb_status} ETA:{cli::pb_eta}"),
              clear = TRUE,
              .envir = env
            )
          } else {
            st <- paste0(.fmt_bytes(cur), " (", rate, ")")
            pb_id <<- cli::cli_progress_bar(
              status = st,
              format = paste0("{cli::pb_spin} ", safe_lbl, " {cli::pb_status}"),
              clear = TRUE,
              .envir = env
            )
          }
        },
        error = function(e) {
          pb_id <<- NULL
        }
      )
      last_t <<- now_t
    }

    if (!is.null(pb_id) && (done_now || (now_t - last_t) >= 0.08)) {
      elapsed <- max(now_t - t0, 0.05)
      rate <- paste0(.fmt_bytes(dlnow / elapsed), "/s")
      tryCatch(
        {
          if (!is.na(pb_total) && pb_total > 0) {
            st <- paste0(.fmt_bytes(cur), "/", .fmt_bytes(pb_total), " ", rate)
            cli::cli_progress_update(
              id = pb_id,
              set = min(cur, pb_total),
              status = st,
              .envir = env
            )
          } else {
            st <- paste0(.fmt_bytes(cur), " (", rate, ")")
            cli::cli_progress_update(
              id = pb_id,
              status = st,
              .envir = env
            )
          }
        },
        error = function(e) NULL
      )
      last_t <<- now_t
    }

    if (done_now) {
      close_pb()
    }
    TRUE
  }

  list(xfer = xfer, close = close_pb)
}

.request_with_retry <- function(url, api_key = NULL, query = list(),
                                path = NULL, progress = FALSE,
                                progress_label = NULL,
                                expected_bytes = NA_real_) {
  retry_delay <- getOption("mospiR.retry_delay", RETRY_DELAY)
  cur_url <- url
  cur_key <- api_key
  cur_query <- query
  use_pb <- .show_progress(progress)

  if (use_pb && is.null(getOption("cli.progress_show_after"))) {
    old_after <- options(cli.progress_show_after = 0)
    on.exit(options(old_after), add = TRUE)
  }

  for (hop in 0L:3L) {
    pb <- NULL
    req <- .mospi_request(cur_url, cur_key) |>
      req_retry(
        max_tries = MAX_RETRIES,
        retry_on_failure = FALSE,
        is_transient = function(resp) {
          resp_status(resp) %in% c(401L, 429L, 500L, 502L, 503L, 504L)
        },
        backoff = function(attempt) retry_delay * (2^(attempt - 1))
      )

    if (length(cur_query) > 0L) {
      req <- do.call(req_url_query, c(list(req), cur_query))
    }

    if (use_pb) {
      pb <- .make_download_progress(
        label = if (.is_nonempty_string(progress_label)) progress_label else "Downloading",
        expected_bytes = expected_bytes
      )
      req <- req_options(req, noprogress = FALSE, xferinfofunction = pb$xfer)
    }

    resp <- tryCatch(
      req_perform(req, path = path),
      finally = if (!is.null(pb)) pb$close()
    )
    status <- resp_status(resp)
    if (!(status %in% c(301L, 302L, 303L, 307L, 308L))) {
      return(resp)
    }

    if (!is.null(path)) {
      unlink(path)
    }
    if (hop >= 3L) {
      stop("Too many HTTP redirects.", call. = FALSE)
    }
    loc <- trimws(resp_header(resp, "location", default = ""))
    if (!nzchar(loc)) {
      stop("HTTP ", status, " redirect did not include a Location header.", call. = FALSE)
    }
    next_url <- .resolve_redirect_url(cur_url, loc)
    if (!.is_safe_http_url(next_url)) {
      stop("Refusing unsafe redirect target.", call. = FALSE)
    }
    if (!identical(.url_origin(cur_url), .url_origin(next_url))) {
      cur_key <- NULL
    }
    cur_url <- next_url
    cur_query <- list()
  }
}

.resp_json <- function(resp) {
  resp_body_json(resp, check_type = FALSE)
}

.rows_to_df <- function(rows) {
  if (!is.list(rows) || length(rows) == 0L) {
    return(data.frame())
  }
  rows <- Filter(function(r) is.list(r) && !is.null(names(r)), rows)
  if (length(rows) == 0L) {
    return(data.frame())
  }
  keys <- unique(unlist(lapply(rows, names), use.names = FALSE))
  keys <- keys[!is.na(keys) & nzchar(keys)]
  if (length(keys) == 0L) {
    return(data.frame())
  }
  out <- lapply(keys, function(k) {
    vals <- lapply(rows, function(r) {
      v <- r[[k]]
      if (is.null(v) || length(v) == 0L) NA else v
    })
    is_scalar <- all(vapply(
      vals,
      function(v) is.atomic(v) && length(v) == 1L,
      logical(1)
    ))
    if (is_scalar) unlist(vals, use.names = FALSE) else I(vals)
  })
  names(out) <- keys
  as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE)
}

.MOSPI_SEARCH_ALIASES <- list(
  nhts  = c("national household travel survey"),
  hces  = c("household consumer expenditure", "household consumption expenditure"),
  plfs  = c("periodic labour force"),
  asi   = c("annual survey of industries"),
  tus   = c("time use survey"),
  aidis = c("debt and investment", "debt & investment"),
  asuse = c("unincorporated sector enterprises"),
  eus   = c("employment and unemployment"),
  dtes  = c("domestic tourism expenditure", "national household travel"),
  mis   = c("multiple indicator survey"),
  cms   = c("comprehensive modular survey"),
  sas   = c("situation assessment survey"),
  nhis  = c("national household income"),
  nfhs  = c("national family health"),
  ec    = c("economic census"),
  cpi   = c("consumer price index"),
  wpi   = c("wholesale price index"),
  iip   = c("index of industrial production"),
  nas   = c("national accounts"),
  gdp   = c("national accounts", "gross domestic product")
)

.title_initials <- function(titles) {
  stop_words <- c("of", "and", "in", "the", "for", "on", "to", "by", "a", "an", "at")
  vapply(titles, function(t) {
    if (is.na(t) || !nzchar(t)) {
      return("")
    }
    words <- unlist(strsplit(tolower(t), "[^a-z]+"))
    words <- words[nzchar(words) & !(words %in% stop_words)]
    if (length(words) == 0L) "" else paste(substr(words, 1L, 1L), collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

.match_catalog_query <- function(haystack, titles, query) {
  q <- tolower(trimws(query))
  if (!nzchar(q)) {
    return(rep(FALSE, length(haystack)))
  }
  hay <- tolower(haystack)
  inits <- .title_initials(titles)
  toks <- unlist(strsplit(q, "[[:space:]]+"))
  toks <- toks[nzchar(toks)]
  if (length(toks) == 0L) {
    return(rep(FALSE, length(haystack)))
  }
  match_one <- function(tok) {
    hit <- grepl(tok, hay, fixed = TRUE)
    if (tok %in% names(.MOSPI_SEARCH_ALIASES)) {
      for (alias in .MOSPI_SEARCH_ALIASES[[tok]]) {
        hit <- hit | grepl(alias, hay, fixed = TRUE)
      }
    }
    # Automatic initials match for 4-8 letter acronyms (e.g. NHTS -> National Household Travel Survey)
    if (grepl("^[a-z]{4,8}$", tok)) {
      hit <- hit | grepl(tok, inits, fixed = TRUE)
    }
    hit
  }
  Reduce(`&`, lapply(toks, match_one))
}
