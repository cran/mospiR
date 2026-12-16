.find_col_ci <- function(data, candidates) {
  nms <- names(data)
  nms_low <- tolower(nms)
  for (cand in candidates) {
    idx <- match(tolower(cand), nms_low)
    if (!is.na(idx)) {
      return(nms[idx])
    }
  }
  NULL
}

.to_num_safe <- function(x) {
  if (is.factor(x)) {
    x <- as.character(x)
  }
  suppressWarnings(as.numeric(x))
}

#' Compute official MoSPI survey sampling multipliers
#'
#' Computes household or person sampling weights from standard MoSPI survey
#' columns using published National Statistics Office (NSO) formulas and prints
#' the exact formula applied:
#'
#' * `survey = "nss"`: `ifelse(nss == nsc, mult / 100, mult / 200)` (or
#'   `mult / 100` when `nss`/`nsc` are absent or `subsample = TRUE`).
#' * `survey = "plfs"`: same `nss == nsc` rule, additionally divided by
#'   `no_qtr` (number of quarters contributing to the stratum) when
#'   `period = "annual"` and `no_qtr` is present. Set `period = "quarterly"` or
#'   `period = "monthly"` for single-quarter / monthly PLFS estimates.
#' * `survey = "hces"`: uses the `nss == nsc` rule when `NSS`/`NSC` columns are
#'   present (historical NSS HCES rounds), otherwise `mult / 100` (HCES 2022-23
#'   and 2023-24 convention).
#' * `survey = "asi"`: `mult` (ASI factory multiplier is already scaled).
#' * Pre-combined weight columns (such as `WGT_SS_Combined` in NSS 61-68 CSV
#'   exports) are detected automatically and returned without dividing by
#'   100/200 a second time.
#'
#' Set `person_weight = TRUE` to multiply household weights by household size
#' (for example when estimating per capita indicators such as MPCE from a
#' household-level table).
#'
#' @param data A data frame of MoSPI unit-level microdata.
#' @param survey Survey convention: `"nss"`, `"plfs"`, `"hces"`, or `"asi"`.
#' @param mult_col Optional name of the multiplier column. Auto-detected when
#'   `NULL`.
#' @param nss_col Optional name of the sub-sample FSU count (`NSS`) column.
#'   Auto-detected when `NULL`.
#' @param nsc_col Optional name of the combined FSU count (`NSC`) column.
#'   Auto-detected when `NULL`.
#' @param qtr_col Optional name of the contributing-quarters column (`NO_QTR` /
#'   `no_qtr_*`) for pooled annual PLFS tables. Auto-detected when `NULL`; pass
#'   `FALSE` to skip quarter division.
#' @param hh_size_col Optional name of the household size column used when
#'   `person_weight = TRUE`. Auto-detected when `NULL`.
#' @param person_weight If `TRUE`, multiply the household multiplier by
#'   household size. Default is `FALSE`.
#' @param verbose If `TRUE` (default), print the exact formula applied.
#' @param period Estimation period for PLFS: `"annual"` (default, divides by
#'   `no_qtr` when present), `"quarterly"`, or `"monthly"` (no quarter
#'   division).
#' @param subsample If `TRUE`, compute single sub-sample weights (`mult / 100`)
#'   instead of combined sub-sample weights. Default is `FALSE`.
#'
#' @return A numeric vector of sampling weights with attribute `"formula"`, or
#'   `NULL` if required columns cannot be found.
#' @export
#'
#' @examples
#' df <- data.frame(MULT = c(25000, 40000), NSS = c(4, 2), NSC = c(4, 4))
#' compute_multiplier(df, survey = "nss")
compute_multiplier <- function(data, survey = c("nss", "plfs", "hces", "asi"),
                               mult_col = NULL, nss_col = NULL, nsc_col = NULL,
                               qtr_col = NULL, hh_size_col = NULL,
                               person_weight = FALSE, verbose = TRUE,
                               period = c("annual", "quarterly", "monthly"),
                               subsample = FALSE) {
  if (!is.data.frame(data)) {
    message("data must be a data frame.")
    return(NULL)
  }
  survey <- tryCatch(
    match.arg(tolower(as.character(survey)[1L]), c("nss", "plfs", "hces", "asi")),
    error = function(e) NULL
  )
  if (is.null(survey)) {
    message("survey must be one of 'nss', 'plfs', 'hces', or 'asi'.")
    return(NULL)
  }
  period <- tryCatch(
    match.arg(tolower(as.character(period)[1L]), c("annual", "quarterly", "monthly")),
    error = function(e) NULL
  )
  if (is.null(period)) {
    message("period must be one of 'annual', 'quarterly', or 'monthly'.")
    return(NULL)
  }

  check_explicit_col <- function(col, arg_name) {
    if (!.is_nonempty_string(col) || !(col %in% names(data))) {
      message(arg_name, " '", as.character(col)[1L], "' was not found in data.")
      return(FALSE)
    }
    TRUE
  }

  raw_mult_cands <- c(
    "mult", "mlt", "multiplier", "multilplier", "wgt",
    "mult_hhrv", "mult_hhv1", "mult_perrv", "mult_perv1"
  )
  precombined_cands <- c(
    "wgt_ss_combined", "combined_multiplier", "mult_combined", "weight_combined"
  )

  if (!is.null(mult_col)) {
    if (!check_explicit_col(mult_col, "mult_col")) {
      return(NULL)
    }
  } else {
    mult_col <- .find_col_ci(data, raw_mult_cands)
    if (is.null(mult_col)) {
      mult_col <- .find_col_ci(data, precombined_cands)
    }
  }
  if (is.null(mult_col)) {
    message("Cannot find multiplier column. Specify `mult_col` explicitly.")
    return(NULL)
  }

  explicit_nss <- !is.null(nss_col)
  explicit_nsc <- !is.null(nsc_col)
  if (explicit_nss && !check_explicit_col(nss_col, "nss_col")) {
    return(NULL)
  }
  if (explicit_nsc && !check_explicit_col(nsc_col, "nsc_col")) {
    return(NULL)
  }
  if (!is.null(qtr_col) && !isFALSE(qtr_col) && !check_explicit_col(qtr_col, "qtr_col")) {
    return(NULL)
  }
  if (!is.null(hh_size_col) && !check_explicit_col(hh_size_col, "hh_size_col")) {
    return(NULL)
  }

  mult <- .to_num_safe(data[[mult_col]])
  is_precombined <- tolower(mult_col) %in% precombined_cands

  if (is_precombined) {
    w <- as.numeric(mult)
    formula_str <- paste0(mult_col, " (pre-combined weight; not divided by 100/200)")
  } else if (survey %in% c("nss", "plfs", "hces")) {
    if (isTRUE(subsample)) {
      w <- as.numeric(mult) / 100
      formula_str <- paste0(mult_col, " / 100 (single sub-sample)")
    } else {
      if (!explicit_nss) {
        nss_col <- .find_col_ci(data, c("nss", "nss_hhrv", "nss_hhv1", "nss_perrv", "nss_perv1"))
      }
      if (!explicit_nsc) {
        nsc_col <- .find_col_ci(data, c("nsc", "nsc_hhrv", "nsc_hhv1", "nsc_perrv", "nsc_perv1"))
      }
      if (xor(explicit_nss, explicit_nsc) && (is.null(nss_col) || is.null(nsc_col))) {
        message("Both nss_col and nsc_col are required when specifying NSS/NSC columns.")
        return(NULL)
      }
      has_ns <- !is.null(nss_col) && !is.null(nsc_col)
      if (has_ns) {
        nss <- .to_num_safe(data[[nss_col]])
        nsc <- .to_num_safe(data[[nsc_col]])
        w <- rep(NA_real_, nrow(data))
        ok_ns <- !is.na(nss) & !is.na(nsc) & nss > 0 & nsc > 0 & nss <= nsc
        if (any(ok_ns)) {
          w[ok_ns] <- ifelse(nss[ok_ns] == nsc[ok_ns], mult[ok_ns] / 100, mult[ok_ns] / 200)
        }
        bad_ns <- !is.na(mult) & !ok_ns
        if (any(bad_ns)) {
          warning(
            sum(bad_ns),
            " row(s) have missing, non-positive, or invalid NSS/NSC (NSS > NSC); returning NA weight.",
            call. = FALSE
          )
        }
        formula_str <- paste0("ifelse(", nss_col, " == ", nsc_col, ", ", mult_col, " / 100, ", mult_col, " / 200)")
      } else {
        w <- as.numeric(mult) / 100
        formula_str <- if (survey == "hces") {
          paste0(mult_col, " / 100")
        } else {
          paste0(mult_col, " / 100 (NSS/NSC columns not found)")
        }
      }
    }

    if (survey == "plfs") {
      if (period == "annual" && !isFALSE(qtr_col)) {
        if (is.null(qtr_col)) {
          qtr_col <- .find_col_ci(data, c("no_qtr", "no_qtr_hhrv", "no_qtr_hhv1", "no_qtr_perrv", "no_qtr_perv1"))
        }
        if (!is.null(qtr_col)) {
          no_qtr <- .to_num_safe(data[[qtr_col]])
          q_id_col <- .find_col_ci(data, c("qtr", "quarter", "qtr_hhrv", "qtr_hhv1", "qtr_perrv", "qtr_perv1"))
          if (!is.null(q_id_col) && nrow(data) > 0L) {
            u_q <- unique(data[[q_id_col]][!is.na(data[[q_id_col]])])
            if (length(u_q) == 1L && any(!is.na(no_qtr) & no_qtr > 1)) {
              warning(
                "Data contains only 1 quarter ('", as.character(u_q[1L]),
                "'), but period = 'annual' divides by ", qtr_col,
                ". Set period = 'quarterly' for single-quarter estimates.",
                call. = FALSE
              )
            }
          }
          valid_q <- !is.na(no_qtr) & no_qtr > 0
          bad_q <- !is.na(w) & !valid_q
          w[valid_q] <- w[valid_q] / no_qtr[valid_q]
          w[!valid_q] <- NA_real_
          if (any(bad_q)) {
            warning(
              sum(bad_q), " row(s) have missing or non-positive ", qtr_col,
              "; returning NA weight.",
              call. = FALSE
            )
          }
          formula_str <- paste0("(", formula_str, ") / ", qtr_col)
        }
      } else if (period != "annual") {
        formula_str <- paste0(formula_str, " (", period, " period; no quarter division)")
      }
    }
  } else {
    w <- as.numeric(mult)
    formula_str <- mult_col
  }

  if (isTRUE(person_weight)) {
    if (survey == "asi") {
      warning("person_weight = TRUE is unusual for factory-level ASI data.", call. = FALSE)
    }
    looks_person <- grepl("(perv1|perrv|person)", mult_col, ignore.case = TRUE) ||
      any(tolower(names(data)) %in% c("person_serial_no", "person_key", "b4q1_perv1", "b4q1_perrv", "pid", "person_id"))
    if (looks_person) {
      warning(
        "Data appears to be a person-level table; multiplying by household size may over-weight each person.",
        call. = FALSE
      )
    }
    if (is.null(hh_size_col)) {
      hh_size_col <- .find_col_ci(data, c(
        "hh_size", "hhsize", "hh_size_fdq", "b2q2pt1",
        "b3_q1", "b3q1_hhrv", "b3q1_hhv1", "household_size"
      ))
    }
    if (is.null(hh_size_col)) {
      message("Cannot find household size column. Specify `hh_size_col` explicitly.")
      return(NULL)
    }
    hh_sz <- .to_num_safe(data[[hh_size_col]])
    if (any(!is.na(hh_sz) & hh_sz <= 0)) {
      warning("Non-positive household size value(s) found in '", hh_size_col, "'.", call. = FALSE)
    }
    w <- w * hh_sz
    formula_str <- paste0("(", formula_str, ") * ", hh_size_col)
  }

  w <- as.numeric(w)
  if (isTRUE(verbose)) {
    message("Multiplier (", survey, "): ", formula_str)
  }
  attr(w, "formula") <- formula_str
  w
}

#' Build a composite MoSPI household identifier
#'
#' Zero-pads and concatenates the composite key columns used across NSS, PLFS,
#' and HCES schedules (such as panel/quarter/visit, FSU, sector, stratum,
#' sub-stratum, hamlet group/sub-block, second-stage stratum, and sample
#' household number) into a single canonical household ID.
#'
#' @param data A data frame of MoSPI microdata.
#' @param cols Character vector of key column names in order. If `NULL`,
#'   auto-detects common MoSPI household key columns present in `data`.
#' @param widths Optional positive integer vector of fixed padding widths
#'   matching `cols`. If `NULL` (default), each column is left-padded with
#'   `"0"` to its maximum observed character width.
#' @param sep Separator between components. Default is `""` (standard MoSPI
#'   concatenated HHID).
#' @param include_visit If `TRUE` (default), include panel, quarter, month, and
#'   visit columns during auto-detection (needed to distinguish revisits in
#'   rotational-panel PLFS tables). Set `FALSE` to construct a household key
#'   stable across visits.
#' @param verbose If `TRUE` (default), print the auto-detected key columns when
#'   `cols = NULL`.
#'
#' @return A character vector of household IDs (with attributes `"n_unique"`
#'   and `"cols"`), or `NULL` if no key columns are found or arguments are
#'   invalid.
#' @export
#'
#' @examples
#' df <- data.frame(FSU = c(101, 101), Sector = c(1, 1), HH_No = c(2, 12))
#' build_hhid(df, cols = c("FSU", "Sector", "HH_No"))
build_hhid <- function(data, cols = NULL, widths = NULL, sep = "",
                       include_visit = TRUE, verbose = TRUE) {
  if (!is.data.frame(data)) {
    message("data must be a data frame.")
    return(NULL)
  }
  if (!is.character(sep) || length(sep) != 1L || is.na(sep)) {
    message("sep must be a single non-NA character string.")
    return(NULL)
  }

  auto_detected <- is.null(cols)
  if (auto_detected) {
    visit_groups <- if (isTRUE(include_visit)) {
      list(
        c("panel", "panel_hhrv", "panel_hhv1", "panel_perrv", "panel_perv1"),
        c("quarter", "qtr", "qtr_hhrv", "qtr_hhv1", "qtr_perrv", "qtr_perv1"),
        c("month", "month_code"),
        c("visit", "visit_no", "visit_hhrv", "visit_hhv1", "visit_perrv", "visit_perv1")
      )
    } else {
      list()
    }
    fsu_cands <- c(
      "fsu", "fsu_serial_no", "fsu_no", "mfsu", "vill_blk_slno", "b1q1pt7",
      "b1q1_hhrv", "b1q1_hhv1", "b1q1_perrv", "b1q1_perv1"
    )
    hh_cands <- c(
      "sample_hh_no", "sample_household_no", "sample_hhld_no", "sample_hhld",
      "hhold_no", "hh_no", "ssu", "b1q1pt12",
      "b1q15_hhrv", "b1q15_hhv1", "b1q15_perrv", "b1q15_perv1"
    )
    std_groups <- c(
      visit_groups,
      list(
        fsu_cands,
        c("sector", "sec", "b1q3_hhrv", "b1q3_hhv1", "b1q3_perrv", "b1q3_perv1"),
        c("stratum", "strm", "b1q5_hhrv", "b1q5_hhv1", "b1q5_perrv", "b1q5_perv1"),
        c("sub_stratum", "sub_stratum_no", "substratum", "sstrm", "b1q6_hhrv", "b1q6_hhv1", "b1q6_perrv", "b1q6_perv1"),
        c("sub_round", "subround", "sr"),
        c("sub_sample", "subsample"),
        c("b1q11_hhrv", "b1q11_hhv1", "b1q11_perrv", "b1q11_perv1"),
        c(
          "sample_su_no", "segment_no", "segmentno", "hamlet_group",
          "hamlet_group_sub_stratum_no", "hamlet_sub_block", "hg_sb", "b1q1pt10",
          "b1q13_hhrv", "b1q13_hhv1", "b1q13_perrv", "b1q13_perv1"
        ),
        c("sample_sub_division_no"),
        c(
          "second_stage_stratum", "second_stage_stratum_no", "stage2_stratum",
          "sss", "b1q1pt11",
          "b1q14_hhrv", "b1q14_hhv1", "b1q14_perrv", "b1q14_perv1"
        ),
        hh_cands
      )
    )
    cols <- unique(unlist(lapply(std_groups, function(g) .find_col_ci(data, g)), use.names = FALSE))
    if (length(cols) > 0L) {
      if (isTRUE(verbose)) {
        message("build_hhid(): using columns ", paste(cols, collapse = ", "))
      }
      has_fsu <- any(tolower(cols) %in% fsu_cands)
      has_hh <- any(tolower(cols) %in% hh_cands)
      if (!has_fsu || !has_hh) {
        warning(
          "Auto-detected columns may not uniquely identify households (FSU or household number column missing). Pass `cols` explicitly.",
          call. = FALSE
        )
      }
    }
  } else {
    if (!is.character(cols) || length(cols) == 0L || anyNA(cols) || any(!nzchar(cols))) {
      message("cols must be a non-empty character vector of column names.")
      return(NULL)
    }
    if (anyDuplicated(cols) > 0L) {
      dups <- unique(cols[duplicated(cols)])
      message("cols contains duplicate column names: ", paste(dups, collapse = ", "))
      return(NULL)
    }
  }

  if (length(cols) == 0L) {
    message("No standard household key columns found. Pass `cols` explicitly.")
    return(NULL)
  }
  missing_cols <- setdiff(cols, names(data))
  if (length(missing_cols) > 0L) {
    message("Key columns not in data: ", paste(missing_cols, collapse = ", "))
    return(NULL)
  }
  if (!is.null(widths) && (
    !is.numeric(widths) || length(widths) != length(cols) || anyNA(widths) ||
      any(!is.finite(widths)) || any(widths < 1) || any(widths != floor(widths))
  )) {
    message("widths must be a positive integer vector of the same length as cols.")
    return(NULL)
  }

  parts <- lapply(seq_along(cols), function(i) {
    raw <- .format_code_text(data[[cols[i]]])
    raw[!is.na(raw) & !nzchar(raw)] <- NA_character_
    non_na <- raw[!is.na(raw)]
    w <- if (!is.null(widths)) as.integer(widths[i]) else if (length(non_na) > 0L) max(nchar(non_na)) else 1L
    out <- rep(NA_character_, length(raw))
    ok <- !is.na(raw)
    if (any(ok)) {
      pad <- pmax(0L, w - nchar(raw[ok]))
      out[ok] <- paste0(strrep("0", pad), raw[ok])
    }
    out
  })

  any_na <- Reduce(`|`, lapply(parts, is.na))
  hhid <- do.call(paste, c(parts, list(sep = sep)))
  hhid[any_na] <- NA_character_
  attr(hhid, "n_unique") <- length(unique(hhid[!is.na(hhid)]))
  attr(hhid, "cols") <- cols
  hhid
}

#' Official Indian State and Union Territory codes used by MoSPI microdata
#'
#' Returns the standard 2-digit Census 2011 / LGD / NSS microdata State and
#' Union Territory reference table (plus `"99"` for All India), with current
#' ISO 3166-2:IN codes and an `active` flag marking the pre-2020 Union
#' Territories (`"25"` Daman and Diu and `"26"` Dadra and Nagar Haveli, merged
#' into `"38"` on 26 January 2020).
#'
#' Note: eSankhyiki API datasets do not share a single numeric `state_code`
#' scheme (for example PLFS, HCES, CPI 2024, ASI, and ASUSE each use their own
#' dataset-specific `state_code` numbering). Always inspect eSankhyiki state
#' codes with [esankhyiki_filters()], and call [standardize_states()] on the
#' text state names returned by [esankhyiki_data()].
#'
#' @return A data frame with columns `code` (2-digit character), `name`, `iso`
#'   (ISO 3166-2:IN), `type` (`"State"`, `"Union Territory"`, or `"Aggregate"`),
#'   and `active` (logical).
#' @export
#'
#' @examples
#' head(mospi_states())
mospi_states <- function() {
  data.frame(
    code = c(
      "01", "02", "03", "04", "05", "06", "07", "08", "09", "10",
      "11", "12", "13", "14", "15", "16", "17", "18", "19", "20",
      "21", "22", "23", "24", "25", "26", "27", "28", "29", "30",
      "31", "32", "33", "34", "35", "36", "37", "38", "99"
    ),
    name = c(
      "Jammu and Kashmir", "Himachal Pradesh", "Punjab", "Chandigarh",
      "Uttarakhand", "Haryana", "Delhi", "Rajasthan", "Uttar Pradesh", "Bihar",
      "Sikkim", "Arunachal Pradesh", "Nagaland", "Manipur", "Mizoram",
      "Tripura", "Meghalaya", "Assam", "West Bengal", "Jharkhand",
      "Odisha", "Chhattisgarh", "Madhya Pradesh", "Gujarat",
      "Daman and Diu", "Dadra and Nagar Haveli", "Maharashtra",
      "Andhra Pradesh", "Karnataka", "Goa", "Lakshadweep", "Kerala",
      "Tamil Nadu", "Puducherry", "Andaman and Nicobar Islands",
      "Telangana", "Ladakh",
      "Dadra and Nagar Haveli and Daman and Diu",
      "All India"
    ),
    iso = c(
      "IN-JK", "IN-HP", "IN-PB", "IN-CH", "IN-UK", "IN-HR", "IN-DL", "IN-RJ",
      "IN-UP", "IN-BR", "IN-SK", "IN-AR", "IN-NL", "IN-MN", "IN-MZ", "IN-TR",
      "IN-ML", "IN-AS", "IN-WB", "IN-JH", "IN-OD", "IN-CG", "IN-MP", "IN-GJ",
      "IN-DD", "IN-DN", "IN-MH", "IN-AP", "IN-KA", "IN-GA", "IN-LD", "IN-KL",
      "IN-TN", "IN-PY", "IN-AN", "IN-TS", "IN-LA", "IN-DH", "IN"
    ),
    type = c(
      "Union Territory", "State", "State", "Union Territory", "State", "State",
      "Union Territory", "State", "State", "State", "State", "State", "State",
      "State", "State", "State", "State", "State", "State", "State", "State",
      "State", "State", "State", "Union Territory", "Union Territory", "State",
      "State", "State", "State", "Union Territory", "State", "State",
      "Union Territory", "Union Territory", "State", "Union Territory",
      "Union Territory", "Aggregate"
    ),
    active = c(
      TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE,
      TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE,
      TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE,
      TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE
    ),
    stringsAsFactors = FALSE
  )
}

#' Standardize MoSPI Indian State and Union Territory names or codes
#'
#' Normalizes noisy MoSPI state spellings (such as `"Andhra Pardesh"`,
#' `"Gujrat"`, `"Maharastra"`, `"Orissa"`, `"Uttaranchal"`, `"Pondicherry"`,
#' `"NCT of Delhi"`, `"A & N Islands"`), current and legacy ISO 3166-2:IN codes,
#' and Census 2011 / NSS 2-digit state codes (`7`, `"07"`, `"99"`) to canonical
#' state names or 2-digit Census / NSS codes from [mospi_states()].
#'
#' Note: Do not pass numeric `state_code` columns from eSankhyiki datasets (such
#' as PLFS, HCES, or CPI 2024) because those datasets use dataset-specific
#' numeric codes. Pass their text state name column instead.
#'
#' @param x Character, factor, or numeric vector of state names or Census / NSS
#'   codes.
#' @param to Output representation: `"name"` (default) or `"code"`.
#' @param keep_unmatched If `TRUE` (default), preserve unmatched entries as
#'   trimmed strings instead of returning `NA`.
#'
#' @return A character vector of standardized state names or 2-digit codes, or
#'   `NULL` if `to` is invalid.
#' @export
#'
#' @examples
#' standardize_states(c("07", 27, "Gujrat", "Maharastra", "Andhra Pardesh"))
#' standardize_states(c("Delhi", "Orissa", "All India"), to = "code")
standardize_states <- function(x, to = c("name", "code"), keep_unmatched = TRUE) {
  to <- tryCatch(
    match.arg(tolower(as.character(to)[1L]), c("name", "code")),
    error = function(e) NULL
  )
  if (is.null(to)) {
    message("to must be either 'name' or 'code'.")
    return(NULL)
  }
  ref <- mospi_states()
  nbsp <- intToUtf8(0x00a0L)

  norm_key <- function(v) {
    v <- gsub(nbsp, " ", as.character(v), fixed = TRUE)
    v <- tolower(trimws(v))
    v <- gsub("&", " and ", v, fixed = TRUE)
    v <- gsub("[^a-z0-9]+", " ", v)
    v <- trimws(gsub("\\s+", " ", v))
    sub("^the ", "", v)
  }

  alias_map <- c(
    "jammu kashmir" = "01", "j and k" = "01", "jk" = "01",
    "himachal" = "02", "himachal pardesh" = "02", "hp" = "02",
    "uttaranchal" = "05", "uttranchal" = "05", "uttrakhand" = "05",
    "in ut" = "05", "in ul" = "05",
    "nct of delhi" = "07", "nct delhi" = "07", "delhi nct" = "07", "new delhi" = "07",
    "uttar pardesh" = "09", "up" = "09",
    "arunanchal pradesh" = "12", "arunachal pardesh" = "12",
    "west bengal" = "19", "wb" = "19",
    "orissa" = "21", "orrisa" = "21", "in or" = "21",
    "chattisgarh" = "22", "chhatisgarh" = "22", "chatisgarh" = "22",
    "chhatishgarh" = "22", "in ct" = "22",
    "madhya pardesh" = "23", "mp" = "23",
    "gujrat" = "24", "gujarath" = "24",
    "d and n haveli" = "26", "d n haveli" = "26", "dadra nagar haveli" = "26",
    "dadra and nagar havelli" = "26",
    "maharastra" = "27", "maharasthra" = "27",
    "andhra pardesh" = "28", "andhrapradesh" = "28", "ap" = "28",
    "karnatka" = "29",
    "lakshdweep" = "31", "lakshdeep" = "31", "lakshadweep islands" = "31",
    "tamilnadu" = "33", "tn" = "33",
    "pondicherry" = "34", "pondichery" = "34", "pondicheri" = "34", "puduchery" = "34",
    "a and n islands" = "35", "a and n island" = "35", "a n islands" = "35",
    "andaman nicobar" = "35", "andaman and nicobar" = "35",
    "andaman and nicobar island" = "35", "andaman and n islands" = "35",
    "andaman and nicober" = "35", "andaman and nicober islands" = "35",
    "telengana" = "36", "in tg" = "36",
    "dnh and dd" = "38", "dnh dd" = "38", "dnhdd" = "38",
    "d and n haveli and daman and diu" = "38",
    "dadra and nagar havelli and daman and diu" = "38",
    "daman and diu and dadra and nagar haveli" = "38",
    "all india" = "99", "india" = "99"
  )

  # Build lookup from normalized names, ISO codes, numeric codes, and aliases -> 2-digit code
  lookup <- structure(ref$code, names = norm_key(ref$name))
  iso_lookup <- structure(ref$code, names = norm_key(ref$iso))
  code_lookup <- structure(ref$code, names = ref$code)
  int_lookup <- structure(ref$code, names = as.character(as.integer(ref$code)))
  all_lookup <- c(code_lookup, int_lookup, lookup, iso_lookup, alias_map)

  raw_txt <- trimws(gsub(nbsp, " ", .format_code_text(x), fixed = TRUE))
  keys <- norm_key(raw_txt)
  # Normalize numeric inputs like "7.0" -> "7"
  num_like <- !is.na(raw_txt) & grepl("^[0-9]+(\\.0+)?$", raw_txt)
  keys[num_like] <- .normalize_code(raw_txt[num_like])

  matched_code <- unname(all_lookup[keys])
  target_vec <- if (to == "code") {
    matched_code
  } else {
    ref$name[match(matched_code, ref$code)]
  }

  unmatched <- is.na(target_vec) & !is.na(raw_txt)
  if (isTRUE(keep_unmatched) && any(unmatched)) {
    target_vec[unmatched] <- raw_txt[unmatched]
  }
  target_vec
}

#' Read a fixed-width layout table from a MoSPI Excel layout file
#'
#' Reads an `.xlsx` or `.xls` data layout spreadsheet shipped with MoSPI
#' surveys (such as NHTS, HCES, or PLFS layout documents) and converts it into
#' a `layout` data frame ready for [read_microdata()]. Requires the optional
#' `readxl` package.
#'
#' @param path Path to an Excel layout file (`.xlsx` or `.xls`).
#' @param sheet Sheet name or index passed to `readxl::read_excel()`. Default
#'   is `1`.
#' @param skip Optional non-negative integer number of header rows to skip
#'   before column headers. If `NULL` (default), scans the first 20 rows to
#'   locate the header row automatically.
#'
#' @return A `layout` data frame with columns `name`, `start`, `end`,
#'   `numeric`, `decimals`, and `label`, or `NULL` if the file cannot be read
#'   or parsed.
#' @export
#'
#' @examples
#' if (file.exists("Data_Layout_NHTS_202526.xlsx")) {
#'   layout <- read_layout_excel("Data_Layout_NHTS_202526.xlsx", sheet = 1)
#'   df <- read_microdata("NHTS_HH.txt", layout = layout)
#' }
read_layout_excel <- function(path, sheet = 1, skip = NULL) {
  if (!requireNamespace("readxl", quietly = TRUE)) {
    message("Reading Excel layouts requires the readxl package: install.packages(\"readxl\").")
    return(NULL)
  }
  if (!.is_nonempty_string(path) || !file.exists(path) || dir.exists(path)) {
    message("Excel layout file does not exist: '", path, "'")
    return(NULL)
  }
  if (!is.null(skip) && (
    !is.numeric(skip) || length(skip) != 1L || is.na(skip) ||
      !is.finite(skip) || skip < 0 || skip != floor(skip) ||
      skip > .Machine$integer.max
  )) {
    message("skip must be a single non-negative integer.")
    return(NULL)
  }

  raw <- tryCatch(
    if (is.null(skip)) {
      suppressMessages(readxl::read_excel(path, sheet = sheet, col_names = FALSE))
    } else {
      suppressMessages(readxl::read_excel(path, sheet = sheet, skip = as.integer(skip)))
    },
    error = function(e) {
      message("Cannot read Excel layout '", path, "': ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(raw) || nrow(raw) == 0L) {
    return(NULL)
  }
  df <- as.data.frame(raw, stringsAsFactors = FALSE)

  if (is.null(skip)) {
    # Locate first row where name and position keywords appear in distinct columns
    max_scan <- min(20L, nrow(df))
    hdr_row <- NA_integer_
    for (r in seq_len(max_scan)) {
      cells <- tolower(trimws(as.character(unlist(df[r, ], use.names = FALSE))))
      cells[is.na(cells)] <- ""
      name_cols <- which(grepl("\\b(var|variable|field|item|column|name)\\b|var.*name|field.*name", cells))
      pos_cols <- which(grepl("\\b(start|byte|pos|position|length|width|len)\\b|byte.*pos", cells))
      if (length(name_cols) > 0L && length(pos_cols) > 0L &&
        length(unique(c(name_cols, pos_cols))) >= 2L) {
        hdr_row <- r
        break
      }
    }
    if (is.na(hdr_row) || hdr_row >= nrow(df)) {
      message("Cannot detect header row in '", path, "'. Specify `skip` explicitly.")
      return(NULL)
    }
    new_names <- trimws(as.character(unlist(df[hdr_row, ], use.names = FALSE)))
    empty_hdr <- is.na(new_names) | !nzchar(new_names)
    new_names[empty_hdr] <- paste0("col_", which(empty_hdr))
    df <- df[(hdr_row + 1L):nrow(df), , drop = FALSE]
    names(df) <- make.unique(new_names)
  }

  nms_low <- tolower(trimws(names(df)))
  find_pat <- function(patterns, exclude = integer(0)) {
    for (pat in patterns) {
      hit <- setdiff(which(grepl(pat, nms_low)), exclude)
      if (length(hit) > 0L) {
        return(hit[1L])
      }
    }
    NA_integer_
  }

  i_name <- find_pat(c(
    "var.*name|field.*name|col.*name|^name$|^variable$|^field$",
    "\\bitem\\b|\\bdescription\\b|\\blabel\\b"
  ))
  if (is.na(i_name)) {
    message("Cannot identify variable name column in '", path, "'.")
    return(NULL)
  }
  i_label <- find_pat(c("description|\\blabel\\b|particular|\\bitem\\b"), exclude = i_name)
  if (is.na(i_label)) {
    i_label <- find_pat(c("description|\\blabel\\b|particular"))
  }
  i_start <- find_pat(c("start.*pos|\\bstart\\b|\\bfrom\\b|\\bbegin\\b"), exclude = i_name)
  i_end <- find_pat(c("end.*pos|\\bend\\b|^to$"), exclude = c(i_name, i_start))
  i_byte <- find_pat(c("byte.*pos|\\bposition\\b|\\brange\\b|\\bbyte\\b|\\bcols\\b"), exclude = c(i_name, i_start, i_end))
  i_width <- find_pat(c("\\bwidth\\b|\\blength\\b|^len$|field.*size|byte.*size"), exclude = c(i_name, i_start, i_end))
  i_type <- find_pat(c("data.*type|\\btype\\b|\\bformat\\b"), exclude = i_name)
  i_dec <- find_pat(c("\\bdecimals?\\b|\\bdec\\b|\\bdcml\\b"), exclude = i_name)

  var_names <- trimws(as.character(df[[i_name]]))
  start <- rep(NA_integer_, nrow(df))
  end <- rep(NA_integer_, nrow(df))
  width <- if (!is.na(i_width)) suppressWarnings(as.integer(df[[i_width]])) else rep(NA_integer_, nrow(df))

  if (!is.na(i_start)) {
    start <- suppressWarnings(as.integer(df[[i_start]]))
  }
  if (!is.na(i_end)) {
    end <- suppressWarnings(as.integer(df[[i_end]]))
  }
  if (!is.na(i_byte) && all(is.na(start))) {
    bp <- trimws(as.character(df[[i_byte]]))
    dash_pat <- paste0("^([0-9]+)\\s*[-", intToUtf8(0x2013L), intToUtf8(0x2014L), ":]\\s*([0-9]+)$")
    m <- regexec(dash_pat, bp)
    parsed <- regmatches(bp, m)
    for (k in seq_along(parsed)) {
      if (length(parsed[[k]]) == 3L) {
        start[k] <- as.integer(parsed[[k]][2L])
        end[k] <- as.integer(parsed[[k]][3L])
      } else if (!is.na(bp[k]) && grepl("^[0-9]+$", bp[k])) {
        start[k] <- as.integer(bp[k])
        end[k] <- as.integer(bp[k])
      }
    }
  }

  # Drop summary/subtotal rows such as "Total" that only carry a total record width
  is_summary <- !is.na(var_names) &
    grepl("^(total|grand total|record length|total length|sum)$", tolower(var_names)) &
    is.na(start) & is.na(end)

  # Fill missing end from start + width, or derive sequential positions from width
  end <- ifelse(is.na(end) & !is.na(start) & !is.na(width), start + width - 1L, end)
  keep <- !is.na(var_names) & nzchar(var_names) & !is_summary &
    ((!is.na(start) & !is.na(end)) | (!is.na(width) & width >= 1L))
  if (!any(keep)) {
    message("No usable variable rows found in '", path, "'.")
    return(NULL)
  }

  clean_names <- gsub("[^A-Za-z0-9_]+", "_", var_names[keep])
  clean_names <- sub("^_+|_+$", "", clean_names)
  clean_names[!nzchar(clean_names)] <- "var"
  var_names <- make.unique(clean_names, sep = "_")
  start <- start[keep]
  end <- end[keep]
  width <- width[keep]

  if (all(is.na(start)) && all(is.na(end)) && !anyNA(width)) {
    ends_num <- cumsum(as.numeric(width))
    if (max(ends_num) > .Machine$integer.max) {
      message("Summed layout width exceeds integer range in '", path, "'.")
      return(NULL)
    }
    end <- as.integer(ends_num)
    start <- end - width + 1L
  }

  is_num <- if (!is.na(i_type)) {
    grepl("num|int|float|double|dec", as.character(df[[i_type]][keep]), ignore.case = TRUE)
  } else {
    rep(FALSE, length(var_names))
  }
  decs <- if (!is.na(i_dec)) {
    d <- suppressWarnings(as.integer(df[[i_dec]][keep]))
    d[is.na(d) | d < 0L] <- 0L
    d
  } else {
    rep(0L, length(var_names))
  }
  lbl <- if (!is.na(i_label)) {
    trimws(as.character(df[[i_label]][keep]))
  } else {
    rep(NA_character_, length(var_names))
  }

  out <- data.frame(
    name = var_names,
    start = as.integer(start),
    end = as.integer(end),
    numeric = is_num,
    decimals = as.integer(decs),
    label = lbl,
    stringsAsFactors = FALSE
  )
  .validate_layout(out)
}
