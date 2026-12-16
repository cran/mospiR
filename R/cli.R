#' Path to the mospi command-line executable
#'
#' Returns the file path to the `mospi` command-line script shipped with the
#' package. Run [install_cli()] to place `mospi` onto your `PATH`.
#'
#' @return A character string with the executable path.
#' @export
#'
#' @examples
#' mospi_cli_path()
mospi_cli_path <- function() {
  system.file("exec", "mospi", package = "mospiR")
}

#' Install the mospi command-line executable onto your PATH
#'
#' Links the `mospi` executable script shipped with `mospiR` into `dir` (a
#' symlink on macOS and Linux, or a `.cmd` wrapper on Windows) so you can run
#' `mospi` directly from a terminal without opening R or RStudio.
#'
#' @param dir Target directory on your `PATH`. Defaults to `"~/.local/bin"` on
#'   macOS/Linux, or `file.path(Sys.getenv("LOCALAPPDATA"), "mospiR", "bin")`
#'   on Windows.
#' @param name Executable name to create inside `dir`. Default is `"mospi"`.
#' @param force If `TRUE`, replace an existing file or symlink at the target
#'   location. Default is `FALSE`.
#'
#' @return The installed command path invisibly, or `NULL` if installation is
#'   not successful.
#' @export
#'
#' @examples
#' d <- tempfile("mospi-bin-")
#' install_cli(dir = d)
#' unlink(d, recursive = TRUE)
install_cli <- function(dir = NULL, name = "mospi", force = FALSE) {
  src <- mospi_cli_path()
  if (!nzchar(src) || !file.exists(src)) {
    message("Cannot locate the mospi CLI script inside the installed mospiR package.")
    return(invisible(NULL))
  }
  safe_cmd <- .safe_filename(name)
  if (is.null(safe_cmd) || safe_cmd != name) {
    message("name must be a plain command name without path separators.")
    return(invisible(NULL))
  }

  is_win <- identical(.Platform$OS.type, "windows")
  if (is.null(dir)) {
    dir <- if (is_win) {
      base_app <- Sys.getenv("LOCALAPPDATA", unset = "")
      if (nzchar(base_app)) file.path(base_app, "mospiR", "bin") else "~/.local/bin"
    } else {
      "~/.local/bin"
    }
  }
  if (!.is_nonempty_string(dir)) {
    message("dir must be a single non-empty directory path.")
    return(invisible(NULL))
  }
  dir <- path.expand(dir)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  if (!dir.exists(dir)) {
    message("Cannot create directory '", dir, "'.")
    return(invisible(NULL))
  }

  target <- if (is_win) {
    file.path(dir, paste0(sub("\\.(cmd|bat)$", "", safe_cmd, ignore.case = TRUE), ".cmd"))
  } else {
    file.path(dir, safe_cmd)
  }

  lnk <- if (is_win) NA_character_ else Sys.readlink(target)
  link_exists <- file.exists(target) || (!is.na(lnk) && nzchar(lnk))
  if (link_exists) {
    if (!isTRUE(force)) {
      message("CLI already exists at '", target, "'. Set force = TRUE to replace it.")
      return(invisible(target))
    }
    unlink(target)
  }

  ok <- if (is_win) {
    rscript_bin <- normalizePath(file.path(R.home("bin"), "Rscript.exe"), winslash = "\\", mustWork = FALSE)
    rscript_cmd <- gsub("%", "%%", rscript_bin, fixed = TRUE)
    shim <- c(
      "@echo off",
      paste0(
        '"', rscript_cmd,
        '" --no-init-file --no-restore --no-save -e "a<-commandArgs(trailingOnly=TRUE);if(length(a)>0L&&identical(a[1L],\'--\'))a<-a[-1L];quit(save=\'no\',status=mospiR:::.cli_main(a))" -- %*'
      )
    )
    tryCatch(
      {
        writeLines(shim, target)
        TRUE
      },
      error = function(e) {
        message("Cannot write CLI wrapper '", target, "': ", conditionMessage(e))
        FALSE
      }
    )
  } else {
    suppressWarnings(tryCatch(Sys.chmod(src, "0755"), error = function(e) NULL))
    suppressWarnings(file.symlink(normalizePath(src, mustWork = TRUE), target))
  }

  if (!isTRUE(ok)) {
    message("Cannot install CLI at '", target, "'.")
    return(invisible(NULL))
  }

  message("Installed mospi CLI at: ", target)

  path_entries <- strsplit(Sys.getenv("PATH", unset = ""), .Platform$path.sep, fixed = TRUE)[[1L]]
  norm_dir <- suppressWarnings(normalizePath(dir, mustWork = FALSE))
  norm_path <- vapply(path_entries[nzchar(path_entries)], function(p) {
    suppressWarnings(normalizePath(path.expand(p), mustWork = FALSE))
  }, character(1))
  if (!(norm_dir %in% norm_path)) {
    if (is_win) {
      message("Add '", norm_dir, "' to your PATH environment variable to run '", safe_cmd, "' from any terminal.")
    } else {
      message("Add '", dir, "' to your PATH (for example: export PATH=\"", dir, ":$PATH\").")
    }
  }

  invisible(target)
}

.cli_usage <- function() {
  ver <- tryCatch(as.character(utils::packageVersion("mospiR")), error = function(e) "dev")
  md_link <- .ui_link("microdata.gov.in", "https://microdata.gov.in")
  es_link <- .ui_link("esankhyiki.mospi.gov.in", "https://esankhyiki.mospi.gov.in")
  docs_link <- .ui_link("mospir.saketlab.org", "https://mospir.saketlab.org")

  cmd_row <- function(cmd, desc) {
    paste0("  ", cli::col_cyan(formatC(cmd, width = 44L, flag = "-")), " ", desc)
  }

  paste(
    c(
      .ui_banner(
        paste0("mospiR ", ver, "  ", .ui_sym("bullet"), "  MoSPI CLI"),
        paste0("Microdata (", md_link, ")  &  eSankhyiki (", es_link, ")")
      ),
      "",
      paste0(cli::style_bold("Usage: "), "mospi ", cli::col_cyan("<command>"), " [arguments] ", cli::col_silver("[options]")),
      "",
      .ui_rule("Microdata Portal", "microdata.gov.in"),
      cmd_row("search <query>", "Search both portals (supports acronyms like NHTS, HCES, AIDIS)"),
      cmd_row("datasets [--query TEXT] [--page N]", "List or filter the public microdata catalog (no key)"),
      cmd_row("info <dataset_id>", "Show study metadata card and portal link (no key)"),
      cmd_row("files <dataset_id>", "List downloadable files for a dataset (needs MOSPI_KEY)"),
      cmd_row("download <id_or_query> [dir]", "Download dataset files (defaults to ./<id>; --file, --pattern, --manifest)"),
      cmd_row("extract <archive> [--dir DIR]", "Extract .zip/.rar/.7z safely with unar fallback"),
      cmd_row("manifest <write|verify> <dir>", "Write or verify MD5 checksum manifests"),
      cmd_row("ddi <id_or_xml> [--save FILE.xml]", "Summarize or save a DDI-Codebook XML (no key)"),
      cmd_row("vars <id_or_xml> <pattern>", "Search DDI variables and category labels (--in-values)"),
      cmd_row("read <txt> --ddi <id_or_xml>", "Parse fixed-width microdata (--label, --apply-decimals, --stream)"),
      "",
      .ui_rule("eSankhyiki Aggregate Statistics", "no API key"),
      cmd_row("stats datasets [--query TEXT]", "List official macro, labour, price, and social datasets"),
      cmd_row("stats indicators <DATASET> [k=v ...]", "Inspect available indicators and required parameters"),
      cmd_row("stats filters <DATASET> [k=v ...]", "Show valid filter codes for a dataset / indicator"),
      cmd_row("stats data <DATASET> [k=v ...]", "Fetch statistical tables (--all-pages, --limit, --page)"),
      "",
      .ui_rule("Output, Diagnostics & Shell"),
      cmd_row("--format table|csv|tsv|json|parquet|duckdb", "Output format (auto-inferred from --out extension)"),
      cmd_row("--out FILE [--table NAME] [--append]", "Write output to file or append into a DuckDB table"),
      cmd_row("sitrep [--check-network]", "Inspect mospiR setup, backends, cache, and portal status"),
      cmd_row("completion <bash|zsh>", "Print shell tab-completion script"),
      cmd_row("--no-color | --help, -h | --version, -v", "Disable ANSI styling, show help, or print version"),
      "",
      cli::col_silver(paste0(
        "Tip: Set MOSPI_KEY in ~/.Renviron (or shell env) for downloads, MOSPI_CACHE=true for disk cache. Docs: ",
        docs_link
      ))
    ),
    collapse = "\n"
  )
}

.cli_parse_args <- function(args, boolean_flags = character(0), value_flags = character(0)) {
  opts <- list()
  pos <- character(0)
  known_flags <- c(boolean_flags, value_flags)
  i <- 1L
  n <- length(args)
  while (i <= n) {
    arg <- args[i]
    if (arg == "--") {
      if (i < n) pos <- c(pos, args[(i + 1L):n])
      break
    }
    if (startsWith(arg, "--")) {
      body <- substring(arg, 3L)
      eq <- regexpr("=", body, fixed = TRUE)
      if (eq == 1L || !nzchar(body)) {
        return(list(error = paste0("Invalid option: '", arg, "'.")))
      }
      if (eq > 0L) {
        key <- substring(body, 1L, eq - 1L)
        val <- substring(body, eq + 1L)
        if (length(known_flags) > 0L && !(key %in% known_flags)) {
          return(list(error = paste0("Unknown option '--", key, "'. Run 'mospi --help' for usage.")))
        }
        if (key %in% boolean_flags) {
          lv <- tolower(trimws(val))
          if (lv %in% c("true", "1", "yes")) {
            opts[[key]] <- TRUE
          } else if (lv %in% c("false", "0", "no")) {
            opts[[key]] <- FALSE
          } else {
            return(list(error = paste0("Option '--", key, "' expects true or false, got '", val, "'.")))
          }
        } else {
          opts[[key]] <- val
        }
      } else {
        key <- body
        if (length(known_flags) > 0L && !(key %in% known_flags)) {
          return(list(error = paste0("Unknown option '--", key, "'. Run 'mospi --help' for usage.")))
        }
        if (key %in% boolean_flags) {
          opts[[key]] <- TRUE
        } else {
          if (i >= n || startsWith(args[i + 1L], "--")) {
            return(list(error = paste0("Option '--", key, "' requires a value.")))
          }
          opts[[key]] <- args[i + 1L]
          i <- i + 1L
        }
      }
    } else if (arg %in% c("-h", "-v")) {
      opts[[sub("^-", "", arg)]] <- TRUE
    } else {
      pos <- c(pos, arg)
    }
    i <- i + 1L
  }
  list(positional = pos, options = opts, error = NULL)
}

.cli_parse_kv_pairs <- function(tokens) {
  out <- list()
  for (tok in tokens) {
    eq <- regexpr("=", tok, fixed = TRUE)
    if (eq <= 1L) {
      message("Ignoring argument without key=value format: '", tok, "'")
      next
    }
    key <- trimws(substring(tok, 1L, eq - 1L))
    if (!nzchar(key)) {
      message("Ignoring argument with empty key: '", tok, "'")
      next
    }
    val <- substring(tok, eq + 1L)
    # Coerce *_code, limit, and page integer strings within 32-bit int range; keep years/leading 0 as text
    is_int_key <- endsWith(key, "_code") || key %in% c("limit", "page")
    if (is_int_key && grepl("^(0|[1-9][0-9]*)$", val)) {
      iv <- suppressWarnings(as.integer(val))
      out[[key]] <- if (!is.na(iv)) iv else val
    } else {
      out[[key]] <- val
    }
  }
  out
}

.cli_infer_format <- function(format = NULL, out = NULL, default = "table") {
  if (.is_nonempty_string(format)) {
    fmt <- tolower(format)
    if (fmt == "pq") fmt <- "parquet"
    if (fmt == "ddb") fmt <- "duckdb"
    return(fmt)
  }
  if (.is_nonempty_string(out)) {
    inferred <- .infer_export_format(out)
    if (!is.null(inferred)) {
      return(inferred)
    }
  }
  default
}

.cli_preflight_output <- function(format = NULL, out = NULL,
                                  table = "mospi_data", append = FALSE,
                                  default_format = "table", tabular = TRUE) {
  fmt <- .cli_infer_format(format, out, default = default_format)
  if (!fmt %in% c("table", "csv", "tsv", "json", "parquet", "duckdb")) {
    message(
      "Unsupported --format '", fmt,
      "'. Choose table, csv, tsv, json, parquet, or duckdb."
    )
    return(FALSE)
  }
  if (isTRUE(append) && fmt != "duckdb") {
    message("--append is supported only with DuckDB output.")
    return(FALSE)
  }
  if (!isTRUE(tabular) && fmt %in% c("csv", "tsv", "parquet", "duckdb")) {
    message(toupper(fmt), " format requires tabular output; use --format json or table.")
    return(FALSE)
  }
  if (fmt %in% c("parquet", "duckdb") && !.is_nonempty_string(out)) {
    message("--format ", fmt, " requires --out FILE.")
    return(FALSE)
  }
  if (.is_nonempty_string(out)) {
    if (dir.exists(out)) {
      message("Output path is an existing directory: '", out, "'")
      return(FALSE)
    }
    if (fmt %in% c("csv", "tsv", "json", "parquet", "duckdb")) {
      pf <- .preflight_export(
        path = out, format = fmt, table = table,
        overwrite = !isTRUE(append), append = isTRUE(append)
      )
      if (is.null(pf)) {
        return(FALSE)
      }
    }
  }
  TRUE
}

.cli_emit <- function(obj, format = "table", out = NULL,
                      table = "mospi_data", append = FALSE) {
  fmt <- .cli_infer_format(format, out)
  if (!fmt %in% c("table", "csv", "tsv", "json", "parquet", "duckdb")) {
    message(
      "Unsupported --format '", fmt,
      "'. Choose table, csv, tsv, json, parquet, or duckdb."
    )
    return(1L)
  }
  if (isTRUE(append) && fmt != "duckdb") {
    message("--append is supported only with DuckDB output.")
    return(1L)
  }

  if (fmt %in% c("parquet", "duckdb")) {
    if (!.is_nonempty_string(out)) {
      message("--format ", fmt, " requires --out FILE.")
      return(1L)
    }
    if (!is.data.frame(obj)) {
      message(toupper(fmt), " format requires tabular output; use --format json or table.")
      return(1L)
    }
    written <- export_data(
      obj,
      path = out,
      format = fmt,
      table = table,
      overwrite = !isTRUE(append),
      append = isTRUE(append)
    )
    return(if (is.null(written)) 1L else 0L)
  }

  if (fmt %in% c("csv", "tsv") && !is.data.frame(obj)) {
    message(toupper(fmt), " format requires tabular output; use --format json or table.")
    return(1L)
  }

  if (.is_nonempty_string(out)) {
    if (fmt %in% c("csv", "tsv") || (fmt == "json" && is.data.frame(obj))) {
      written <- export_data(
        if (inherits(obj, "mospi_esankhyiki_indicators")) as.data.frame(obj) else obj,
        path = out,
        format = fmt,
        overwrite = TRUE
      )
      return(if (is.null(written)) 1L else 0L)
    }
    dir.create(dirname(out), showWarnings = FALSE, recursive = TRUE)
    tmp <- tempfile(pattern = ".mospi-cli-", tmpdir = dirname(out), fileext = ".tmp")
    on.exit(unlink(tmp), add = TRUE)
    ok <- tryCatch(
      {
        if (fmt == "json") {
          payload <- if (is.list(obj) && !is.data.frame(obj)) unclass(obj) else obj
          txt <- jsonlite::toJSON(payload, auto_unbox = TRUE, pretty = TRUE, na = "null")
          writeLines(enc2utf8(as.character(txt)), con = tmp, useBytes = TRUE)
        } else {
          lines <- if (is.data.frame(obj)) {
            strsplit(.ui_table(obj, styled = FALSE), "\n", fixed = TRUE)[[1L]]
          } else {
            cli::ansi_strip(utils::capture.output(print(obj)))
          }
          writeLines(enc2utf8(lines), con = tmp, useBytes = TRUE)
        }
        TRUE
      },
      error = function(e) {
        message("Cannot write '", out, "': ", conditionMessage(e))
        FALSE
      }
    )
    return(if (isTRUE(ok) && .atomic_rename(tmp, out)) 0L else 1L)
  }

  if (fmt == "json") {
    payload <- if (inherits(obj, "mospi_esankhyiki_indicators")) {
      as.data.frame(obj)
    } else if (is.list(obj) && !is.data.frame(obj)) {
      unclass(obj)
    } else {
      obj
    }
    txt <- jsonlite::toJSON(payload, auto_unbox = TRUE, pretty = TRUE, na = "null")
    writeLines(as.character(txt), con = stdout())
  } else if (fmt == "csv") {
    utils::write.csv(.prepare_tabular_export(obj), file = stdout(), row.names = FALSE)
  } else if (fmt == "tsv") {
    utils::write.table(
      .prepare_tabular_export(obj, sanitize_tsv = TRUE),
      file = stdout(), sep = "\t", row.names = FALSE, quote = FALSE
    )
  } else if (is.data.frame(obj)) {
    cat(.ui_table(obj, styled = TRUE), "\n", sep = "")
  } else {
    lines <- utils::capture.output(print(obj))
    writeLines(lines, con = stdout())
  }
  0L
}

.cli_load_ddi <- function(target, save_path = NULL) {
  if (file.exists(target) && !dir.exists(target)) {
    read_ddi(target)
  } else {
    get_ddi(target, dest_path = save_path)
  }
}

.cli_main <- function(args = commandArgs(trailingOnly = TRUE)) {
  if ("--no-color" %in% args) {
    old_colors <- options(cli.num_colors = 1L)
    on.exit(options(old_colors), add = TRUE)
    args <- setdiff(args, "--no-color")
  }
  if (length(args) == 0L || args[1L] %in% c("help", "--help", "-h")) {
    cat(.cli_usage(), "\n", sep = "")
    return(0L)
  }
  if (args[1L] %in% c("version", "--version", "-v")) {
    ver <- tryCatch(as.character(utils::packageVersion("mospiR")), error = function(e) "dev")
    cat("mospiR", ver, "\n")
    return(0L)
  }

  cmd <- tolower(args[1L])
  rest <- args[-1L]

  bool_flags <- c(
    "overwrite", "manifest", "in-values", "regex", "apply-decimals",
    "label", "all-pages", "refresh", "append", "stream", "check-network",
    "no-color", "no-progress", "help", "h"
  )
  val_flags <- c(
    "query", "page", "format", "out", "table", "api-key", "file",
    "pattern", "dir", "dataset", "save", "ddi", "columns", "n-max",
    "encoding", "limit", "max-pages"
  )
  parsed <- .cli_parse_args(rest, boolean_flags = bool_flags, value_flags = val_flags)
  if (!is.null(parsed$error)) {
    message(parsed$error)
    return(1L)
  }
  pos <- parsed$positional
  opts <- parsed$options

  if (isTRUE(opts$help) || isTRUE(opts$h)) {
    cat(.cli_usage(), "\n", sep = "")
    return(0L)
  }

  if (!is.null(opts[["api-key"]])) {
    message("Warning: passing --api-key on the command line may expose your key in process lists or shell history. Prefer setting MOSPI_KEY in ~/.Renviron.")
  }

  emit_tbl <- function(obj, default_table, default_format = "table") {
    tbl <- if (.is_nonempty_string(opts$table)) opts$table else default_table
    fmt <- .cli_infer_format(opts$format, opts$out, default = default_format)
    .cli_emit(obj, format = fmt, out = opts$out, table = tbl, append = isTRUE(opts$append))
  }

  preflight_tbl <- function(default_table, default_format = "table", tabular = TRUE) {
    tbl <- if (.is_nonempty_string(opts$table)) opts$table else default_table
    .cli_preflight_output(
      format = opts$format, out = opts$out, table = tbl,
      append = isTRUE(opts$append), default_format = default_format,
      tabular = tabular
    )
  }

  if (cmd == "sitrep") {
    mospi_sitrep(check_network = isTRUE(opts[["check-network"]]))
    return(0L)
  }

  if (cmd == "completion") {
    shell <- if (length(pos) >= 1L) tolower(pos[1L]) else ""
    if (shell == "bash") {
      cat(paste(c(
        "_mospi_completions() {",
        "  local cur prev cmds stats_cmds manifest_cmds",
        "  cur=\"${COMP_WORDS[COMP_CWORD]}\"",
        "  prev=\"${COMP_WORDS[COMP_CWORD-1]}\"",
        "  cmds=\"search datasets info files download extract manifest ddi vars read stats sitrep completion --help --version\"",
        "  stats_cmds=\"datasets indicators filters data\"",
        "  manifest_cmds=\"write verify\"",
        "  if [[ $COMP_CWORD -eq 1 ]]; then",
        "    COMPREPLY=($(compgen -W \"$cmds\" -- \"$cur\"))",
        "  elif [[ ${COMP_WORDS[1]} == stats && $COMP_CWORD -eq 2 ]]; then",
        "    COMPREPLY=($(compgen -W \"$stats_cmds\" -- \"$cur\"))",
        "  elif [[ ${COMP_WORDS[1]} == manifest && $COMP_CWORD -eq 2 ]]; then",
        "    COMPREPLY=($(compgen -W \"$manifest_cmds\" -- \"$cur\"))",
        "  elif [[ $prev == --format ]]; then",
        "    COMPREPLY=($(compgen -W \"table csv tsv json parquet duckdb\" -- \"$cur\"))",
        "  fi",
        "}",
        "complete -F _mospi_completions mospi"
      ), collapse = "\n"), "\n")
      return(0L)
    }
    if (shell == "zsh") {
      cat(paste(c(
        "#compdef mospi",
        "_mospi() {",
        "  local -a cmds stats_cmds manifest_cmds",
        "  cmds=('search:Search both portals' 'datasets:List microdata datasets' 'info:Show study metadata' 'files:List dataset files' 'download:Download dataset files' 'extract:Extract archive safely' 'manifest:Write or verify checksums' 'ddi:Inspect DDI codebook' 'vars:Search DDI variables' 'read:Read fixed-width microdata' 'stats:Query eSankhyiki statistics' 'sitrep:Show diagnostics' 'completion:Print shell completion')",
        "  stats_cmds=('datasets:List eSankhyiki datasets' 'indicators:List dataset indicators' 'filters:List valid filter codes' 'data:Fetch statistical data')",
        "  manifest_cmds=('write:Write checksum manifest' 'verify:Verify checksum manifest')",
        "  if (( CURRENT == 2 )); then _describe 'command' cmds",
        "  elif [[ $words[2] == stats ]] && (( CURRENT == 3 )); then _describe 'stats command' stats_cmds",
        "  elif [[ $words[2] == manifest ]] && (( CURRENT == 3 )); then _describe 'manifest command' manifest_cmds",
        "  fi",
        "}",
        "compdef _mospi mospi"
      ), collapse = "\n"), "\n")
      return(0L)
    }
    message("Usage: mospi completion <bash|zsh>")
    return(1L)
  }

  if (cmd == "search") {
    if (length(pos) < 1L) {
      message("Usage: mospi search <query> [--refresh] [--format table|csv|tsv|json|parquet|duckdb] [--out FILE]")
      return(1L)
    }
    if (!preflight_tbl("search_results")) {
      return(1L)
    }
    q_str <- paste(pos, collapse = " ")
    df <- mospi_search(q_str, refresh = isTRUE(opts$refresh))
    if (is.null(df)) {
      return(1L)
    }
    return(emit_tbl(df, "search_results"))
  }

  if (cmd == "datasets") {
    pg <- NULL
    if (!is.null(opts$page)) {
      pg <- suppressWarnings(as.integer(opts$page))
      if (is.na(pg) || pg < 1L) {
        message("--page must be a positive integer.")
        return(1L)
      }
    }
    if (!preflight_tbl("datasets")) {
      return(1L)
    }
    df <- list_datasets(
      api_key = opts[["api-key"]],
      page = pg,
      query = opts$query,
      refresh = isTRUE(opts$refresh)
    )
    if (is.null(df)) {
      return(1L)
    }
    fmt <- .cli_infer_format(opts$format, opts$out, default = "table")
    if (fmt == "table" && is.null(opts$out) && nrow(df) > 0L) {
      show <- intersect(c("id", "idno", "title", "repo_title"), names(df))
      return(.cli_emit(df[, show, drop = FALSE], format = "table"))
    }
    return(emit_tbl(df, "datasets"))
  }

  if (cmd == "info") {
    if (length(pos) < 1L) {
      message("Usage: mospi info <dataset_id> [--format table|json] [--out FILE]")
      return(1L)
    }
    if (!preflight_tbl("info", tabular = FALSE)) {
      return(1L)
    }
    meta <- get_metadata(pos[1L])
    if (is.null(meta)) {
      return(1L)
    }
    return(.cli_emit(meta, format = opts$format, out = opts$out))
  }

  if (cmd == "files") {
    if (length(pos) < 1L) {
      message("Usage: mospi files <dataset_id> [--format table|csv|tsv|json|parquet|duckdb] [--out FILE]")
      return(1L)
    }
    if (!preflight_tbl("files")) {
      return(1L)
    }
    df <- list_files(pos[1L], api_key = opts[["api-key"]])
    if (is.null(df)) {
      return(1L)
    }
    fmt <- .cli_infer_format(opts$format, opts$out, default = "table")
    if (fmt == "table" && is.null(opts$out) && nrow(df) > 0L) {
      show <- intersect(c("name", "size"), names(df))
      return(.cli_emit(df[, show, drop = FALSE], format = "table"))
    }
    return(emit_tbl(df, "files"))
  }

  if (cmd == "download") {
    if (length(pos) < 1L) {
      message("Usage: mospi download <dataset_id_or_query> [dir] [--dir DIR] [--file NAME] [--pattern REGEX] [--overwrite] [--manifest]")
      return(1L)
    }
    raw_target <- pos[1L]
    explicit_dir <- if (length(pos) >= 2L) pos[2L] else opts$dir

    show_matches <- function(hits, label) {
      show_cols <- intersect(c("idno", "title", "year_start", "year_end"), names(hits))
      tbl <- hits[, show_cols, drop = FALSE]
      for (yc in intersect(c("year_start", "year_end"), names(tbl))) {
        vals <- as.character(tbl[[yc]])
        vals[vals == "0"] <- NA_character_
        tbl[[yc]] <- vals
      }
      cat(.ui_table(tbl, max_rows = 25L, styled = TRUE), "\n", sep = "")
      example_id <- if ("idno" %in% names(hits)) hits$idno[1L] else hits$id[1L]
      message(
        "Found ", nrow(hits), " matching dataset(s) for '", label,
        "'. Re-run with a specific dataset ID, for example:\n  mospi download ", example_id
      )
    }

    ds_id <- raw_target
    looks_direct <- grepl("^[0-9]+$", raw_target) ||
      grepl("^(DDI|IND)-", raw_target, ignore.case = TRUE)

    if (!looks_direct) {
      hits <- suppressMessages(list_datasets(query = raw_target))
      if (is.data.frame(hits) && nrow(hits) > 0L && "idno" %in% names(hits)) {
        exact <- which(tolower(hits$idno) == tolower(raw_target))
        if (length(exact) == 1L) {
          ds_id <- hits$idno[exact]
        } else if (nrow(hits) == 1L) {
          ds_id <- hits$idno[1L]
          message("Matched dataset: ", ds_id, " (", hits$title[1L], ")")
        } else {
          show_matches(hits, raw_target)
          return(1L)
        }
      } else {
        message("No microdata dataset matched '", raw_target, "'. Run 'mospi search ", raw_target, "' to explore both portals.")
        return(1L)
      }
    }

    auto_dir <- is.null(explicit_dir)
    dest_dir <- if (!auto_dir) {
      explicit_dir
    } else {
      safe_d <- suppressMessages(.safe_filename(ds_id))
      if (!is.null(safe_d)) safe_d else "mospi-download"
    }
    dir_existed <- dir.exists(dest_dir)

    if (!is.null(opts$file)) {
      res <- download_file(
        dataset_id = ds_id,
        file_name = opts$file,
        folder_path = dest_dir,
        api_key = opts[["api-key"]],
        overwrite = isTRUE(opts$overwrite),
        manifest = isTRUE(opts$manifest),
        progress = !isTRUE(opts[["no-progress"]])
      )
      ok <- !is.null(res)
    } else {
      res <- download_dataset(
        dataset_id = ds_id,
        folder_path = dest_dir,
        api_key = opts[["api-key"]],
        overwrite = isTRUE(opts$overwrite),
        pattern = opts$pattern,
        manifest = isTRUE(opts$manifest),
        progress = !isTRUE(opts[["no-progress"]])
      )
      ok <- length(res) > 0L
    }

    if (!ok) {
      # Remove empty auto-created directory if nothing was downloaded
      if (auto_dir && !dir_existed && dir.exists(dest_dir) &&
        length(list.files(dest_dir, all.files = TRUE, no.. = TRUE)) == 0L) {
        unlink(dest_dir, recursive = TRUE)
      }
      if (looks_direct) {
        hits <- suppressMessages(list_datasets(query = raw_target))
        if (is.data.frame(hits) && nrow(hits) > 0L && "idno" %in% names(hits) &&
          !any(tolower(hits$idno) == tolower(raw_target))) {
          show_matches(hits, raw_target)
        }
      }
      return(1L)
    }
    return(0L)
  }

  if (cmd == "extract") {
    if (length(pos) < 1L) {
      message("Usage: mospi extract <archive> [--dir DIR]")
      return(1L)
    }
    target_dir <- if (!is.null(opts$dir)) opts$dir else tools::file_path_sans_ext(pos[1L])
    res <- extract_archive(pos[1L], dir = target_dir)
    if (is.null(res)) {
      return(1L)
    }
    cat(res, sep = "\n")
    return(0L)
  }

  if (cmd == "manifest") {
    if (length(pos) < 2L) {
      message("Usage: mospi manifest <write|verify> <dir> [--dataset ID] [--file NAME]")
      return(1L)
    }
    action <- tolower(pos[1L])
    folder <- pos[2L]
    mfile <- if (!is.null(opts$file)) opts$file else "mospi-manifest.csv"
    if (action == "write") {
      ds_val <- if (!is.null(opts$dataset)) opts$dataset else NA_character_
      res <- write_manifest(folder, dataset_id = ds_val, manifest_file = mfile)
      if (is.null(res)) {
        return(1L)
      }
      return(emit_tbl(res, "manifest"))
    }
    if (action == "verify") {
      res <- verify_manifest(folder, manifest_file = mfile)
      if (is.null(res)) {
        return(1L)
      }
      status <- emit_tbl(res, "manifest")
      if (status != 0L) {
        return(status)
      }
      return(if (any(is.na(res$status) | res$status != "ok")) 1L else 0L)
    }
    message("Unknown manifest action '", action, "'. Use write or verify.")
    return(1L)
  }

  if (cmd == "ddi") {
    if (length(pos) < 1L) {
      message("Usage: mospi ddi <dataset_id_or_xml> [--save FILE.xml] [--format table|json] [--out FILE]")
      return(1L)
    }
    if (!preflight_tbl("ddi", tabular = FALSE)) {
      return(1L)
    }
    ddi <- .cli_load_ddi(pos[1L], save_path = opts$save)
    if (is.null(ddi)) {
      return(1L)
    }
    return(.cli_emit(ddi, format = opts$format, out = opts$out))
  }

  if (cmd == "vars") {
    if (length(pos) < 2L) {
      message("Usage: mospi vars <dataset_id_or_xml> <pattern> [--file NAME] [--in-values] [--regex] [--format ...] [--out FILE]")
      return(1L)
    }
    if (!preflight_tbl("variables")) {
      return(1L)
    }
    ddi <- .cli_load_ddi(pos[1L])
    if (is.null(ddi)) {
      return(1L)
    }
    hits <- find_variables(
      ddi,
      pattern = pos[2L],
      file = opts$file,
      in_values = isTRUE(opts[["in-values"]]),
      fixed = !isTRUE(opts$regex)
    )
    if (is.null(hits)) {
      return(1L)
    }
    fmt <- .cli_infer_format(opts$format, opts$out, default = "table")
    if (fmt == "table" && is.null(opts$out) && nrow(hits) > 0L) {
      show <- intersect(c("file_id", "file", "name", "label", "start", "end"), names(hits))
      return(.cli_emit(hits[, show, drop = FALSE], format = "table"))
    }
    return(emit_tbl(hits, "variables"))
  }

  if (cmd == "read") {
    if (length(pos) < 1L || is.null(opts$ddi)) {
      message("Usage: mospi read <txt_file> --ddi <id_or_xml> [--file NAME] [--columns a,b] [--n-max N] [--apply-decimals] [--label] [--stream] [--format ...] [--out FILE] [--table NAME] [--append]")
      return(1L)
    }
    default_tbl <- if (!is.null(opts$file)) opts$file else "microdata"
    tbl <- if (.is_nonempty_string(opts$table)) opts$table else default_tbl
    if (!isTRUE(opts$stream) && !preflight_tbl(default_tbl, default_format = "csv")) {
      return(1L)
    }
    if (isTRUE(opts$stream) && !.is_nonempty_string(opts$out)) {
      message("--stream requires --out FILE.")
      return(1L)
    }
    n_max <- Inf
    if (!is.null(opts[["n-max"]])) {
      n_max <- suppressWarnings(as.numeric(opts[["n-max"]]))
      if (is.na(n_max) || n_max < 0) {
        message("--n-max must be a non-negative number.")
        return(1L)
      }
    }
    ddi <- .cli_load_ddi(opts$ddi)
    if (is.null(ddi)) {
      return(1L)
    }
    cols <- if (!is.null(opts$columns)) trimws(strsplit(opts$columns, ",", fixed = TRUE)[[1L]]) else NULL
    enc <- if (!is.null(opts$encoding)) opts$encoding else "UTF-8"
    if (isTRUE(opts$stream)) {
      written <- read_microdata(
        path = pos[1L],
        ddi = ddi,
        file = opts$file,
        columns = cols,
        n_max = n_max,
        encoding = enc,
        apply_decimals = isTRUE(opts[["apply-decimals"]]),
        output = opts$out,
        format = opts$format,
        table = tbl,
        overwrite = !isTRUE(opts$append),
        append = isTRUE(opts$append),
        labels = isTRUE(opts$label),
        stream = TRUE
      )
      return(if (is.null(written)) 1L else 0L)
    }
    df <- read_microdata(
      path = pos[1L],
      ddi = ddi,
      file = opts$file,
      columns = cols,
      n_max = n_max,
      encoding = enc,
      apply_decimals = isTRUE(opts[["apply-decimals"]]),
      labels = isTRUE(opts$label)
    )
    if (is.null(df)) {
      return(1L)
    }
    return(emit_tbl(df, default_tbl, default_format = "csv"))
  }

  if (cmd == "stats") {
    if (length(pos) < 1L) {
      message("Usage: mospi stats <datasets|indicators|filters|data> ...")
      return(1L)
    }
    subcmd <- tolower(pos[1L])
    subpos <- pos[-1L]

    if (subcmd == "datasets") {
      if (!preflight_tbl("esankhyiki_datasets")) {
        return(1L)
      }
      df <- esankhyiki_datasets(query = opts$query, refresh = isTRUE(opts$refresh))
      if (is.null(df)) {
        return(1L)
      }
      fmt <- .cli_infer_format(opts$format, opts$out, default = "table")
      if (fmt == "table" && is.null(opts$out) && nrow(df) > 0L) {
        return(.cli_emit(df[, c("dataset", "name", "use_for"), drop = FALSE], format = "table"))
      }
      return(emit_tbl(df, "esankhyiki_datasets"))
    }

    if (subcmd == "indicators") {
      if (length(subpos) < 1L) {
        message("Usage: mospi stats indicators <DATASET> [key=value ...] [--refresh] [--format ...] [--out FILE]")
        return(1L)
      }
      if (!preflight_tbl(paste0(tolower(subpos[1L]), "_indicators"))) {
        return(1L)
      }
      kv <- .cli_parse_kv_pairs(subpos[-1L])
      kv$dataset <- NULL
      kv$refresh <- NULL
      res <- do.call(esankhyiki_indicators, c(list(dataset = subpos[1L], refresh = isTRUE(opts$refresh)), kv))
      if (is.null(res)) {
        return(1L)
      }
      return(emit_tbl(res, paste0(tolower(subpos[1L]), "_indicators")))
    }

    if (subcmd == "filters") {
      if (length(subpos) < 1L) {
        message("Usage: mospi stats filters <DATASET> [key=value ...] [--refresh] [--format table|json] [--out FILE]")
        return(1L)
      }
      if (!preflight_tbl("filters", tabular = FALSE)) {
        return(1L)
      }
      kv <- .cli_parse_kv_pairs(subpos[-1L])
      kv$dataset <- NULL
      kv$refresh <- NULL
      res <- do.call(esankhyiki_filters, c(list(dataset = subpos[1L], refresh = isTRUE(opts$refresh)), kv))
      if (is.null(res)) {
        return(1L)
      }
      return(.cli_emit(res, format = opts$format, out = opts$out))
    }

    if (subcmd == "data") {
      if (length(subpos) < 1L) {
        message("Usage: mospi stats data <DATASET> [key=value ...] [--all-pages] [--limit N] [--page N] [--max-pages N] [--format ...] [--out FILE] [--table NAME] [--append]")
        return(1L)
      }
      if (!preflight_tbl(tolower(subpos[1L]))) {
        return(1L)
      }
      kv <- .cli_parse_kv_pairs(subpos[-1L])
      lim <- 100L
      if (!is.null(opts$limit)) {
        lim <- suppressWarnings(as.integer(opts$limit))
        if (is.na(lim) || lim < 1L) {
          message("--limit must be a positive integer.")
          return(1L)
        }
      }
      pg <- 1L
      if (!is.null(opts$page)) {
        pg <- suppressWarnings(as.integer(opts$page))
        if (is.na(pg) || pg < 1L) {
          message("--page must be a positive integer.")
          return(1L)
        }
      }
      max_pg <- 50L
      if (!is.null(opts[["max-pages"]])) {
        max_pg <- suppressWarnings(as.integer(opts[["max-pages"]]))
        if (is.na(max_pg) || max_pg < 1L) {
          message("--max-pages must be a positive integer.")
          return(1L)
        }
      }
      df <- esankhyiki_data(
        dataset = subpos[1L],
        filters = kv,
        all_pages = isTRUE(opts[["all-pages"]]),
        limit = lim,
        page = pg,
        max_pages = max_pg
      )
      if (is.null(df)) {
        return(1L)
      }
      return(emit_tbl(df, tolower(subpos[1L])))
    }

    message("Unknown stats command '", subcmd, "'. Use datasets, indicators, filters, or data.")
    return(1L)
  }

  message("Unknown command '", cmd, "'. Run 'mospi --help' for usage.")
  1L
}
