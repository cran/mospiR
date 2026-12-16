.require_xml2 <- function() {
  if (!requireNamespace("xml2", quietly = TRUE)) {
    message(
      "The xml2 package is necessary to read DDI files. ",
      "Install it with install.packages(\"xml2\")."
    )
    return(FALSE)
  }
  TRUE
}

.xml_first_text <- function(nodes, xpath) {
  if (length(nodes) == 0L) {
    return(character(0))
  }
  out <- trimws(xml2::xml_text(xml2::xml_find_first(nodes, xpath)))
  out[!nzchar(out)] <- NA_character_
  out
}

.xml_scalar_text <- function(doc, xpath) {
  node <- xml2::xml_find_first(doc, xpath)
  if (inherits(node, "xml_missing")) {
    return(NA_character_)
  }
  txt <- trimws(xml2::xml_text(node))
  if (nzchar(txt)) txt else NA_character_
}

.as_int_quiet <- function(x) {
  suppressWarnings(as.integer(x))
}

.as_num_quiet <- function(x) {
  suppressWarnings(as.numeric(x))
}

#' Download and parse a DDI codebook from the MoSPI portal
#'
#' Gets the DDI-Codebook XML for a dataset from the public NADA metadata
#' endpoint and parses it with [read_ddi()].
#' No API key is necessary for either a numeric portal `id` or a string `idno`.
#'
#' @param dataset_id Numeric portal `id` (for example `206`) or dataset `idno`
#'   (for example `"DDI-IND-CSO-PLFS-2020-21"`).
#' @param dest_path Optional local path to save the raw DDI XML file. If `NULL`
#'   (default), the XML is parsed from a temporary file and removed.
#'
#' @return A `mospi_ddi` object with study metadata and three data frames
#'   (`files`, `variables`, and `values`), or `NULL` if the download or parsing
#'   is not successful.
#' @export
#'
#' @examplesIf nzchar(Sys.getenv("MOSPI_KEY"))
#' ddi <- get_ddi("DDI-IND-CSO-PLFS-2020-21")
#' ddi
get_ddi <- function(dataset_id, dest_path = NULL) {
  if (!.require_xml2()) {
    return(NULL)
  }
  if (!is.null(dest_path) && !.is_nonempty_string(dest_path)) {
    message("dest_path must be a single non-empty character string.")
    return(NULL)
  }
  num_id <- .resolve_dataset_numeric_id(dataset_id)
  if (is.null(num_id)) {
    return(NULL)
  }
  root <- .portal_root()
  if (is.null(root)) {
    return(NULL)
  }

  url <- paste0(root, "/metadata/export/", num_id, "/ddi")

  if (!is.null(dest_path)) {
    dir.create(dirname(dest_path), showWarnings = FALSE, recursive = TRUE)
    part_path <- tempfile(pattern = ".mospi-ddi-", tmpdir = dirname(dest_path), fileext = ".tmp")
    on.exit(unlink(part_path), add = TRUE)
    ok <- tryCatch(
      {
        .request_with_retry(url, api_key = NULL, path = part_path)
        TRUE
      },
      error = function(e) {
        message("Cannot download DDI codebook for '", dataset_id, "': ", conditionMessage(e))
        FALSE
      }
    )
    if (!ok) {
      return(NULL)
    }
    ddi <- read_ddi(part_path)
    if (is.null(ddi)) {
      return(NULL)
    }
    if (!.atomic_rename(part_path, dest_path)) {
      message("Cannot save DDI XML to '", dest_path, "'.")
      return(NULL)
    }
    return(ddi)
  }

  tmp <- tempfile(fileext = ".xml")
  on.exit(unlink(tmp), add = TRUE)
  ok <- tryCatch(
    {
      .request_with_retry(url, api_key = NULL, path = tmp)
      TRUE
    },
    error = function(e) {
      message("Cannot download DDI codebook for '", dataset_id, "': ", conditionMessage(e))
      FALSE
    }
  )
  if (!ok) {
    return(NULL)
  }
  read_ddi(tmp)
}

.xml_has_entity_decl <- function(path) {
  con <- tryCatch(file(path, open = "rb"), error = function(e) NULL)
  if (is.null(con)) {
    return(TRUE)
  }
  on.exit(close(con), add = TRUE)
  carry <- ""
  repeat {
    chunk <- readBin(con, what = "raw", n = 65536L)
    if (length(chunk) == 0L) {
      break
    }
    chunk[chunk == as.raw(0L)] <- as.raw(0x20L)
    txt <- paste0(carry, rawToChar(chunk))
    if (grepl("<!ENTITY", txt, ignore.case = TRUE, useBytes = TRUE)) {
      return(TRUE)
    }
    n_bytes <- nchar(txt, type = "bytes")
    carry <- if (n_bytes > 16L) substr(txt, n_bytes - 15L, n_bytes) else txt
  }
  FALSE
}

.read_xml_safe <- function(path) {
  max_bytes <- getOption("mospiR.max_ddi_bytes", 100 * 1024^2)
  fsize <- file.size(path)
  if (!is.na(fsize) && is.numeric(max_bytes) && fsize > max_bytes) {
    message(
      "DDI file '", path, "' exceeds mospiR.max_ddi_bytes (",
      format(max_bytes, big.mark = ","), " bytes)."
    )
    return(NULL)
  }
  read_with_opts <- function(opts) {
    con <- file(path, open = "rb")
    on.exit(close(con), add = TRUE)
    xml2::read_xml(con, options = opts)
  }
  doc <- tryCatch(read_with_opts(c("NOBLANKS", "NONET")), error = function(e) e)
  if (inherits(doc, "error") && grepl("huge|Huge", conditionMessage(doc))) {
    if (.xml_has_entity_decl(path)) {
      message("Refusing to parse huge XML file '", path, "' containing entity declarations.")
      return(NULL)
    }
    doc <- tryCatch(read_with_opts(c("NOBLANKS", "NONET", "HUGE")), error = function(e) e)
  }
  if (inherits(doc, "error")) {
    message("Cannot read XML file '", path, "': ", conditionMessage(doc))
    return(NULL)
  }
  doc
}

#' Parse a local DDI-Codebook XML file
#'
#' Parses a MoSPI DDI-Codebook XML file into study metadata, data files,
#' variable descriptions, and category value labels.
#'
#' Many MoSPI DDI files omit explicit `StartPos` and `EndPos` attributes and
#' publish only field `width`. When a data file has no explicit start and end
#' positions, `read_ddi()` derives sequential `start` and `end` positions from
#' `width` and marks `files$position_source` as `"width"` (instead of
#' `"explicit"`).
#'
#' @param path Path to a DDI-Codebook XML file.
#'
#' @return A `mospi_ddi` object: a list with elements `idno`, `title`,
#'   `producer`, `time_period`, `abstract`, `keywords`, `files`, `variables`,
#'   and `values`. Returns `NULL` if the file cannot be read or is not a DDI
#'   codebook.
#' @export
#'
#' @examplesIf requireNamespace("xml2", quietly = TRUE)
#' xml_path <- system.file("extdata", "sample-ddi.xml", package = "mospiR")
#' ddi <- read_ddi(xml_path)
#' ddi
read_ddi <- function(path) {
  if (!.require_xml2()) {
    return(NULL)
  }
  if (!.is_nonempty_string(path) || !file.exists(path) || dir.exists(path)) {
    message("DDI file does not exist: '", path, "'")
    return(NULL)
  }

  doc <- .read_xml_safe(path)
  if (is.null(doc)) {
    return(NULL)
  }

  xml2::xml_ns_strip(doc)
  if (!identical(xml2::xml_name(doc), "codeBook")) {
    message("File '", path, "' is not a DDI codeBook XML document.")
    return(NULL)
  }

  idno <- .xml_scalar_text(doc, "./stdyDscr/citation/titlStmt/IDNo")
  if (is.na(idno)) {
    attr_id <- xml2::xml_attr(doc, "ID")
    if (!is.na(attr_id) && nzchar(trimws(attr_id))) {
      idno <- trimws(attr_id)
    }
  }
  title <- .xml_scalar_text(doc, "./stdyDscr/citation/titlStmt/titl")
  producer <- .xml_scalar_text(doc, "./stdyDscr/citation/prodStmt/producer")
  time_period <- .xml_scalar_text(doc, "./stdyDscr/method/dataColl/timeMeth")
  abstract <- .xml_scalar_text(doc, "./stdyDscr/stdyInfo/abstract")
  kw_nodes <- xml2::xml_find_all(doc, "./stdyDscr/stdyInfo/subject/keyword")
  keywords <- trimws(xml2::xml_text(kw_nodes))
  keywords <- unique(keywords[nzchar(keywords)])

  file_nodes <- xml2::xml_find_all(doc, "./fileDscr")
  if (length(file_nodes) == 0L) {
    files_df <- data.frame(
      file_id = character(0),
      name = character(0),
      description = character(0),
      cases = integer(0),
      variables = integer(0),
      record_length = integer(0),
      position_source = character(0),
      stringsAsFactors = FALSE
    )
  } else {
    raw_names <- .xml_first_text(file_nodes, "./fileTxt/fileName")
    clean_names <- sub("\\.NSDstat$", "", raw_names, ignore.case = TRUE)
    files_df <- data.frame(
      file_id = xml2::xml_attr(file_nodes, "ID"),
      name = clean_names,
      description = .xml_first_text(file_nodes, "./fileTxt/fileCont"),
      cases = .as_int_quiet(.xml_first_text(file_nodes, "./fileTxt/dimensns/caseQnty")),
      variables = .as_int_quiet(.xml_first_text(file_nodes, "./fileTxt/dimensns/varQnty")),
      record_length = .as_int_quiet(.xml_first_text(file_nodes, "./fileTxt/dimensns/logRecL")),
      position_source = rep("none", length(file_nodes)),
      stringsAsFactors = FALSE
    )
  }

  var_nodes <- xml2::xml_find_all(doc, "./dataDscr/var")
  if (length(var_nodes) == 0L) {
    vars_df <- data.frame(
      file_id = character(0),
      file = character(0),
      name = character(0),
      label = character(0),
      question = character(0),
      type = character(0),
      interval = character(0),
      start = integer(0),
      end = integer(0),
      width = integer(0),
      decimals = integer(0),
      valid_n = numeric(0),
      min = numeric(0),
      max = numeric(0),
      mean = numeric(0),
      sd = numeric(0),
      stringsAsFactors = FALSE
    )
    values_df <- data.frame(
      file_id = character(0),
      file = character(0),
      name = character(0),
      value = character(0),
      label = character(0),
      stringsAsFactors = FALSE
    )
  } else {
    loc_nodes <- xml2::xml_find_first(var_nodes, "./location")
    fmt_nodes <- xml2::xml_find_first(var_nodes, "./varFormat")
    v_file_id <- xml2::xml_attr(var_nodes, "files")
    if (nrow(files_df) == 1L && all(is.na(v_file_id))) {
      v_file_id <- rep(files_df$file_id[1L], length(var_nodes))
    }
    v_name <- xml2::xml_attr(var_nodes, "name")
    v_file <- if (nrow(files_df) > 0L) {
      files_df$name[match(v_file_id, files_df$file_id)]
    } else {
      rep(NA_character_, length(var_nodes))
    }

    start <- .as_int_quiet(xml2::xml_attr(loc_nodes, "StartPos"))
    end <- .as_int_quiet(xml2::xml_attr(loc_nodes, "EndPos"))
    width <- .as_int_quiet(xml2::xml_attr(loc_nodes, "width"))

    # Fill missing start, end, or width when the other two are explicitly present
    start <- ifelse(is.na(start) & !is.na(end) & !is.na(width), end - width + 1L, start)
    end <- ifelse(is.na(end) & !is.na(start) & !is.na(width), start + width - 1L, end)
    width <- ifelse(is.na(width) & !is.na(start) & !is.na(end), end - start + 1L, width)

    # Per file: track explicit positions, or infer contiguous offsets from width
    if (nrow(files_df) > 0L) {
      for (i in seq_len(nrow(files_df))) {
        fid <- files_df$file_id[i]
        idx <- which(v_file_id == fid)
        if (length(idx) == 0L) {
          next
        }
        has_explicit <- !anyNA(start[idx]) && !anyNA(end[idx]) &&
          all(start[idx] >= 1L) && all(end[idx] >= start[idx])
        if (has_explicit) {
          files_df$position_source[i] <- "explicit"
        } else if (all(is.na(start[idx])) && all(is.na(end[idx])) &&
          !anyNA(width[idx]) && all(width[idx] >= 1L)) {
          ends_num <- cumsum(as.numeric(width[idx]))
          if (max(ends_num) <= .Machine$integer.max) {
            ends_w <- as.integer(ends_num)
            start[idx] <- ends_w - width[idx] + 1L
            end[idx] <- ends_w
            files_df$position_source[i] <- "width"
          }
        }
      }
    }

    vars_df <- data.frame(
      file_id = v_file_id,
      file = v_file,
      name = v_name,
      label = .xml_first_text(var_nodes, "./labl"),
      question = .xml_first_text(var_nodes, "./qstn/qstnLit"),
      type = xml2::xml_attr(fmt_nodes, "type"),
      interval = xml2::xml_attr(var_nodes, "intrvl"),
      start = as.integer(start),
      end = as.integer(end),
      width = as.integer(width),
      decimals = .as_int_quiet(xml2::xml_attr(var_nodes, "dcml")),
      valid_n = .as_num_quiet(.xml_first_text(var_nodes, "./sumStat[@type='vald']")),
      min = .as_num_quiet(.xml_first_text(var_nodes, "./sumStat[@type='min']")),
      max = .as_num_quiet(.xml_first_text(var_nodes, "./sumStat[@type='max']")),
      mean = .as_num_quiet(.xml_first_text(var_nodes, "./sumStat[@type='mean']")),
      sd = .as_num_quiet(.xml_first_text(var_nodes, "./sumStat[@type='stdev']")),
      stringsAsFactors = FALSE
    )

    # Extract category value labels; skip unlabelled frequency-only <catgry> nodes
    cat_counts <- as.integer(xml2::xml_find_num(var_nodes, "count(./catgry)"))
    cat_nodes <- xml2::xml_find_all(doc, "./dataDscr/var/catgry")
    if (length(cat_nodes) == 0L || sum(cat_counts) == 0L ||
      length(cat_nodes) != sum(cat_counts)) {
      values_df <- data.frame(
        file_id = character(0),
        file = character(0),
        name = character(0),
        value = character(0),
        label = character(0),
        stringsAsFactors = FALSE
      )
    } else {
      owner <- rep(seq_along(var_nodes), cat_counts)
      val_txt <- .xml_first_text(cat_nodes, "./catValu")
      lab_txt <- .xml_first_text(cat_nodes, "./labl")
      keep <- !is.na(val_txt) & !is.na(lab_txt) & !is.na(v_name[owner])
      values_df <- data.frame(
        file_id = v_file_id[owner[keep]],
        file = v_file[owner[keep]],
        name = v_name[owner[keep]],
        value = val_txt[keep],
        label = lab_txt[keep],
        stringsAsFactors = FALSE
      )
      rownames(values_df) <- NULL
    }
  }

  structure(
    list(
      idno = idno,
      title = title,
      producer = producer,
      time_period = time_period,
      abstract = abstract,
      keywords = keywords,
      files = files_df,
      variables = vars_df,
      values = values_df
    ),
    class = "mospi_ddi"
  )
}

#' @export
print.mospi_ddi <- function(x, ...) {
  title_txt <- if (.is_nonempty_string(x$title)) paste0(" ", x$title) else ""
  meta_parts <- c(
    if (.is_nonempty_string(x$idno)) cli::col_cyan(x$idno) else NULL,
    cli::col_silver(paste0(
      nrow(x$files), " files  ", .ui_sym("bullet"), "  ",
      format(nrow(x$variables), big.mark = ","), " variables  ", .ui_sym("bullet"), "  ",
      format(nrow(x$values), big.mark = ","), " value labels"
    ))
  )
  cat(.ui_banner(paste0("<mospi_ddi>", title_txt), paste(meta_parts, collapse = "   ")), "\n", sep = "")
  if (nrow(x$files) > 0L) {
    show_cols <- intersect(
      c("file_id", "name", "cases", "variables", "position_source"),
      names(x$files)
    )
    cat(.ui_table(x$files[, show_cols, drop = FALSE], styled = TRUE), "\n", sep = "")
  }
  invisible(x)
}

.resolve_ddi_file <- function(ddi, file = NULL) {
  if (!inherits(ddi, "mospi_ddi")) {
    message("ddi must be a mospi_ddi object from get_ddi() or read_ddi().")
    return(NULL)
  }
  files <- ddi$files
  if (nrow(files) == 0L) {
    message("This DDI codebook does not list any data files.")
    return(NULL)
  }
  choices <- paste0(files$name, " (", files$file_id, ")", collapse = ", ")
  if (is.null(file)) {
    if (nrow(files) == 1L) {
      return(files$file_id[1L])
    }
    message("Specify `file` as one of: ", choices)
    return(NULL)
  }
  if (!.is_nonempty_string(file)) {
    message("file must be a single non-empty character string.")
    return(NULL)
  }
  # Prefer exact file_id match before falling back to file name
  hit <- which(tolower(files$file_id) == tolower(file))
  if (length(hit) == 0L) {
    hit <- which(tolower(files$name) == tolower(file))
  }
  if (length(hit) == 0L) {
    message("File '", file, "' was not found. Choose one of: ", choices)
    return(NULL)
  }
  if (length(hit) > 1L) {
    message("File '", file, "' matches multiple files. Use file_id from: ", choices)
    return(NULL)
  }
  files$file_id[hit]
}

#' Search variables in one or more DDI codebooks
#'
#' Searches variable names, variable labels, question texts, and optionally
#' category value labels. Pass a named list of `mospi_ddi` objects to compare
#' variables across survey rounds.
#'
#' @param ddi A `mospi_ddi` object from [get_ddi()] or [read_ddi()], or a list
#'   of `mospi_ddi` objects.
#' @param pattern Search text (or regular expression if `fixed = FALSE`).
#'   Upper case and lower case letters are equal.
#' @param file Optional data file name or `file_id` to restrict the search
#'   when `ddi` is a single codebook.
#' @param in_values If `TRUE`, also match variables whose category value labels
#'   contain `pattern`. Default is `FALSE`.
#' @param fixed If `TRUE` (default), match `pattern` as literal text. If
#'   `FALSE`, interpret `pattern` as a regular expression.
#'
#' @return A data frame of matching variables (with a leading `source` column
#'   when `ddi` is a list of codebooks), or `NULL` on invalid input.
#' @export
#'
#' @examplesIf requireNamespace("xml2", quietly = TRUE)
#' xml_path <- system.file("extdata", "sample-ddi.xml", package = "mospiR")
#' ddi <- read_ddi(xml_path)
#' find_variables(ddi, "expenditure")
#' find_variables(ddi, "urban", in_values = TRUE)
find_variables <- function(ddi, pattern, file = NULL, in_values = FALSE,
                           fixed = TRUE) {
  if (!.is_nonempty_string(pattern)) {
    message("pattern must be a single non-empty character string.")
    return(NULL)
  }

  if (!inherits(ddi, "mospi_ddi")) {
    if (!is.list(ddi) || length(ddi) == 0L ||
      !all(vapply(ddi, inherits, logical(1), "mospi_ddi"))) {
      message("ddi must be a mospi_ddi object or a non-empty list of mospi_ddi objects.")
      return(NULL)
    }
    src_names <- names(ddi)
    if (is.null(src_names)) {
      src_names <- as.character(seq_along(ddi))
    } else {
      empty <- !nzchar(src_names)
      src_names[empty] <- as.character(which(empty))
    }
    pieces <- lapply(seq_along(ddi), function(i) {
      res <- find_variables(
        ddi[[i]], pattern,
        file = NULL, in_values = in_values, fixed = fixed
      )
      if (is.null(res)) {
        return(list(.err = TRUE))
      }
      if (nrow(res) == 0L) {
        return(NULL)
      }
      cbind(source = rep(src_names[i], nrow(res)), res, stringsAsFactors = FALSE)
    })
    if (any(vapply(pieces, function(p) is.list(p) && isTRUE(p$.err), logical(1)))) {
      return(NULL)
    }
    pieces <- Filter(Negate(is.null), pieces)
    if (length(pieces) == 0L) {
      base_cols <- ddi[[1L]]$variables[0L, , drop = FALSE]
      return(cbind(source = character(0), base_cols, stringsAsFactors = FALSE))
    }
    out <- do.call(rbind, pieces)
    rownames(out) <- NULL
    return(out)
  }

  vars <- ddi$variables
  vals <- ddi$values
  if (!is.null(file)) {
    fid <- .resolve_ddi_file(ddi, file)
    if (is.null(fid)) {
      return(NULL)
    }
    vars <- vars[vars$file_id %in% fid, , drop = FALSE]
    vals <- vals[vals$file_id %in% fid, , drop = FALSE]
  }
  if (nrow(vars) == 0L) {
    return(vars)
  }

  clean_col <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    x
  }
  corpus <- paste(
    clean_col(vars$name),
    clean_col(vars$label),
    clean_col(vars$question),
    sep = "\n"
  )
  match_vec <- function(txt) {
    tryCatch(
      if (isTRUE(fixed)) {
        grepl(tolower(pattern), tolower(txt), fixed = TRUE)
      } else {
        grepl(pattern, txt, ignore.case = TRUE)
      },
      error = function(e) {
        message("Invalid regular expression in pattern: ", conditionMessage(e))
        NULL
      }
    )
  }
  hit <- match_vec(corpus)
  if (is.null(hit)) {
    return(NULL)
  }

  if (isTRUE(in_values) && nrow(vals) > 0L) {
    val_hit <- match_vec(clean_col(vals$label))
    if (is.null(val_hit)) {
      return(NULL)
    }
    if (any(val_hit)) {
      matched_keys <- paste(vals$file_id[val_hit], vals$name[val_hit], sep = "\r")
      var_keys <- paste(vars$file_id, vars$name, sep = "\r")
      hit <- hit | (var_keys %in% matched_keys)
    }
  }

  out <- vars[hit, , drop = FALSE]
  rownames(out) <- NULL
  out
}
