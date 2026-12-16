.ui_use_utf8 <- function() {
  isTRUE(cli::is_utf8_output())
}

.ui_width <- function(min_w = 64L, max_w = 140L) {
  env_cols <- suppressWarnings(as.integer(Sys.getenv("COLUMNS", unset = "")))
  w <- if (length(env_cols) == 1L && !is.na(env_cols) && env_cols >= min_w) {
    env_cols
  } else {
    tryCatch(cli::console_width(), error = function(e) 100L)
  }
  if (!is.numeric(w) || length(w) != 1L || is.na(w) || w < min_w) {
    return(min_w)
  }
  as.integer(min(w, max_w))
}

.ui_box_chars <- function() {
  if (.ui_use_utf8()) {
    list(
      tl = intToUtf8(0x256dL),
      tr = intToUtf8(0x256eL),
      bl = intToUtf8(0x2570L),
      br = intToUtf8(0x256fL),
      h  = intToUtf8(0x2500L),
      v  = intToUtf8(0x2502L),
      tm = intToUtf8(0x252cL),
      mm = intToUtf8(0x253cL),
      bm = intToUtf8(0x2534L),
      ml = intToUtf8(0x251cL),
      mr = intToUtf8(0x2524L),
      el = intToUtf8(0x2026L)
    )
  } else {
    list(
      tl = "+", tr = "+", bl = "+", br = "+",
      h = "-", v = "|", tm = "+", mm = "+", bm = "+",
      ml = "+", mr = "+", el = "..."
    )
  }
}

.ui_sym <- function(name) {
  s <- cli::symbol[[name]]
  if (is.character(s) && length(s) == 1L && nzchar(s)) s else "*"
}

.ui_link <- function(text, url) {
  if (!.is_nonempty_string(url)) {
    return(text)
  }
  cli::style_hyperlink(text, url)
}

.ui_badge <- function(text, kind = c("ok", "warn", "err", "info", "accent", "dim")) {
  kind <- match.arg(kind)
  switch(kind,
    ok     = cli::col_green(paste0(.ui_sym("tick"), " ", text)),
    warn   = cli::col_yellow(paste0(.ui_sym("bullet"), " ", text)),
    err    = cli::col_red(paste0(.ui_sym("cross"), " ", text)),
    info   = cli::col_cyan(text),
    accent = cli::col_yellow(text),
    dim    = cli::col_silver(paste0(.ui_sym("bullet"), " ", text))
  )
}

.ui_banner <- function(title, subtitle = NULL) {
  lines <- cli::style_bold(cli::col_yellow(title))
  if (!is.null(subtitle) && length(subtitle) > 0L) {
    lines <- c(lines, subtitle)
  }
  bx <- cli::boxx(
    lines,
    border_style = if (.ui_use_utf8()) "round" else "classic",
    border_col = "silver",
    padding = c(0L, 2L, 0L, 2L)
  )
  paste(as.character(bx), collapse = "\n")
}

.ui_rule <- function(left, right = NULL) {
  as.character(cli::rule(
    left = cli::style_bold(left),
    right = if (!is.null(right)) cli::col_silver(right) else "",
    line_col = "silver",
    width = .ui_width()
  ))
}

.ui_kv <- function(labels, values) {
  if (length(labels) == 0L) {
    return(character(0))
  }
  pad_w <- max(nchar(labels))
  vapply(seq_along(labels), function(i) {
    lbl <- cli::col_silver(formatC(labels[i], width = pad_w, flag = "-"))
    paste0("  ", lbl, "  ", values[i])
  }, character(1))
}

.ui_truncate_plain <- function(x, width, el) {
  if (length(x) == 0L) {
    return(x)
  }
  w_vec <- rep_len(as.integer(width), length(x))
  nc <- nchar(x, type = "width", allowNA = TRUE)
  nc[is.na(nc)] <- nchar(x[is.na(nc)], type = "chars")
  over <- !is.na(x) & nc > w_vec
  if (!any(over)) {
    return(x)
  }
  el_w <- nchar(el, type = "width")
  for (i in which(over)) {
    wi <- w_vec[i]
    if (wi <= el_w) {
      x[i] <- substr(x[i], 1L, max(1L, wi))
    } else {
      x[i] <- paste0(cli::ansi_strtrim(x[i], width = wi - el_w, ellipsis = ""), el)
    }
  }
  x
}

.ui_table <- function(df, max_rows = Inf, styled = TRUE) {
  if (!is.data.frame(df) || ncol(df) == 0L) {
    txt <- "(0 rows)"
    return(if (isTRUE(styled)) cli::col_silver(txt) else txt)
  }
  total_rows <- nrow(df)
  if (total_rows == 0L) {
    txt <- paste0("(0 rows, ", ncol(df), " columns: ", paste(names(df), collapse = ", "), ")")
    return(if (isTRUE(styled)) cli::col_silver(txt) else txt)
  }

  truncated_rows <- is.finite(max_rows) && total_rows > max_rows
  show_df <- if (truncated_rows) df[seq_len(as.integer(max_rows)), , drop = FALSE] else df
  n_rows <- nrow(show_df)
  n_cols <- ncol(show_df)
  headers <- names(show_df)
  if (is.null(headers)) headers <- paste0("V", seq_len(n_cols))
  headers_low <- tolower(headers)

  box <- .ui_box_chars()
  tick <- .ui_sym("tick")
  cross <- .ui_sym("cross")

  # Prepare plain text display matrix, alignment, and semantic role per column
  is_num <- vapply(show_df, is.numeric, logical(1))
  aligns <- ifelse(is_num, "right", "left")
  plain_cols <- vector("list", n_cols)
  raw_na <- vector("list", n_cols)

  for (j in seq_len(n_cols)) {
    col <- show_df[[j]]
    if (is.list(col)) {
      vals <- vapply(col, function(el) {
        if (is.null(el) || length(el) == 0L) NA_character_ else paste(unlist(el, use.names = FALSE), collapse = ";")
      }, character(1))
    } else if (is.numeric(col)) {
      vals <- rep(NA_character_, n_rows)
      ok <- !is.na(col)
      if (any(ok)) {
        vals[ok] <- trimws(format(col[ok], scientific = FALSE, trim = TRUE, digits = 6L))
      }
    } else {
      vals <- as.character(col)
    }
    na_mask <- is.na(vals) | !nzchar(trimws(vals))
    vals[na_mask] <- "-"
    vals[!na_mask] <- trimws(gsub("[\r\n\t]+", " ", vals[!na_mask]))
    if (headers_low[j] == "status") {
      low <- tolower(vals)
      vals <- ifelse(
        low == "ok", paste0(tick, " ok"),
        ifelse(low %in% c("modified", "missing", "unsafe"), paste0(cross, " ", vals), vals)
      )
    }
    plain_cols[[j]] <- vals
    raw_na[[j]] <- na_mask
  }

  # Compute natural visible column widths
  col_w <- vapply(seq_len(n_cols), function(j) {
    cw <- nchar(plain_cols[[j]], type = "width", allowNA = TRUE)
    cw[is.na(cw)] <- nchar(plain_cols[[j]][is.na(cw)], type = "chars")
    hw <- nchar(headers[j], type = "width")
    max(c(hw, cw, 1L), na.rm = TRUE)
  }, integer(1))

  # Fit table inside terminal width while NEVER truncating id / idno columns
  term_w <- .ui_width(min_w = 64L, max_w = 140L)
  chrome_w <- 3L * n_cols + 1L
  avail <- max(20L, term_w - chrome_w)
  if (sum(col_w) > avail) {
    is_no_trunc <- headers_low %in% c("portal", "id", "idno")
    is_compact <- headers_low %in% c("portal", "dataset", "status", "size", "file_id", "year", "value", "index", "start", "end", "values")
    is_primary <- headers_low %in% c("title", "label", "name", "examples")
    is_secondary <- headers_low %in% c("collection", "repo_title", "use_for", "description", "notes")
    floor_w <- ifelse(is_compact, 10L, ifelse(is_primary, 20L, ifelse(is_secondary, 10L, 16L)))
    min_w <- pmin(col_w, pmax(nchar(headers, type = "width"), floor_w))
    min_w[is_no_trunc] <- col_w[is_no_trunc]
    shrinkable <- !is_no_trunc
    while (sum(col_w) > avail && any(shrinkable)) {
      slack <- (col_w - min_w) * as.integer(shrinkable)
      if (all(slack <= 0L)) {
        cand <- which(shrinkable & col_w > 8L)
        if (length(cand) == 0L) break
        idx <- cand[which.max(col_w[cand])]
        col_w[idx] <- col_w[idx] - 1L
      } else {
        # Shrink secondary columns (collection/description) first, then other shrinkable columns
        sec_slack <- slack * as.integer(is_secondary)
        non_compact_slack <- slack * as.integer(!is_compact)
        idx <- if (any(sec_slack > 0L)) {
          which.max(sec_slack)
        } else if (any(non_compact_slack > 0L)) {
          which.max(non_compact_slack)
        } else {
          which.max(slack)
        }
        col_w[idx] <- col_w[idx] - 1L
      }
    }
  }

  # Truncate and apply optional ANSI styling
  fmt_headers <- .ui_truncate_plain(headers, col_w, box$el)
  styled_headers <- vapply(seq_len(n_cols), function(j) {
    cell <- cli::ansi_align(fmt_headers[j], width = col_w[j], align = aligns[j])
    if (isTRUE(styled)) cli::style_bold(cell) else cell
  }, character(1))

  styled_cols <- vector("list", n_cols)
  for (j in seq_len(n_cols)) {
    trunc_vals <- .ui_truncate_plain(plain_cols[[j]], col_w[j], box$el)
    if (!isTRUE(styled)) {
      styled_cols[[j]] <- cli::ansi_align(trunc_vals, width = col_w[j], align = aligns[j])
    } else {
      nm <- headers_low[j]
      styled_vals <- trunc_vals
      for (i in seq_len(n_rows)) {
        v <- trunc_vals[i]
        if (isTRUE(raw_na[[j]][i])) {
          styled_vals[i] <- cli::col_silver(v)
        } else if (nm == "portal") {
          styled_vals[i] <- if (tolower(v) == "esankhyiki") cli::col_cyan(v) else cli::col_yellow(v)
        } else if (nm == "status") {
          styled_vals[i] <- if (grepl("ok$", v)) cli::col_green(v) else cli::col_red(v)
        } else if (nm %in% c("id", "idno", "dataset", "file_id")) {
          styled_vals[i] <- cli::col_cyan(v)
        } else if (nm == "size") {
          styled_vals[i] <- cli::col_silver(v)
        }
      }
      styled_cols[[j]] <- cli::ansi_align(styled_vals, width = col_w[j], align = aligns[j])
    }
  }

  paint_border <- function(s) if (isTRUE(styled)) cli::col_silver(s) else s
  segs <- vapply(col_w, function(w) strrep(box$h, w + 2L), character(1))
  top_line <- paint_border(paste0(box$tl, paste(segs, collapse = box$tm), box$tr))
  mid_line <- paint_border(paste0(box$ml, paste(segs, collapse = box$mm), box$mr))
  bot_line <- paint_border(paste0(box$bl, paste(segs, collapse = box$bm), box$br))
  sep_v <- paint_border(box$v)

  hdr_line <- paste0(sep_v, " ", paste(styled_headers, collapse = paste0(" ", sep_v, " ")), " ", sep_v)
  body_lines <- vapply(seq_len(n_rows), function(i) {
    row_cells <- vapply(styled_cols, `[`, character(1), i)
    paste0(sep_v, " ", paste(row_cells, collapse = paste0(" ", sep_v, " ")), " ", sep_v)
  }, character(1))

  out_lines <- c(top_line, hdr_line, mid_line, body_lines, bot_line)
  if (truncated_rows) {
    foot <- paste0("Showing ", n_rows, " of ", total_rows, " rows")
    out_lines <- c(out_lines, if (isTRUE(styled)) cli::col_silver(foot) else foot)
  }
  paste(out_lines, collapse = "\n")
}
