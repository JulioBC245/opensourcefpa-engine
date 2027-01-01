# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-read.R — Read declared files, apply column_map, pivot wide on period_end
# LAST CHANGE: 2026-12-31 — mapped financial reads reused within one process
# Grain honesty: never interpolate annual into monthly.

# Parsed workbook grids, reused until the file size or modification time changes.
# The directory is outside the project, so a cache file is never written beside the books.
.fpa_excel_mem <- new.env(parent = emptyenv())

fpa_excel_cache_on <- function() !isFALSE(getOption("fpa.excel.cache", TRUE))

fpa_excel_cache_dir <- function() {
  override <- getOption("fpa.excel.cache_dir", "")
  if (is.character(override) && length(override) == 1L && nzchar(override)) {
    dir.create(override, recursive = TRUE, showWarnings = FALSE)
    return(override)
  }
  root <- Sys.getenv("LOCALAPPDATA", unset = "")
  if (!nzchar(root)) root <- tempdir()
  d <- file.path(root, "opensourcefpa", "read-cache")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

fpa_excel_cache_stats <- function() {
  e <- getOption("fpa.excel.cache_stats")
  if (!is.environment(e)) {
    e <- new.env(parent = emptyenv())
    e$hit <- 0L
    e$miss <- 0L
    options(fpa.excel.cache_stats = e)
  }
  e
}

fpa_excel_cache_key <- function(path, kind, extra = "") {
  info <- suppressWarnings(file.info(path, extra_cols = FALSE))
  if (!nrow(info) || is.na(info$size[[1]])) return("")
  paste(
    kind,
    normalizePath(path, winslash = "/", mustWork = FALSE),
    sprintf("%.0f", info$size[[1]]),
    sprintf("%.0f", as.numeric(info$mtime[[1]]) * 1000),
    extra,
    sep = "|"
  )
}

fpa_excel_cache_file <- function(key) {
  tmp <- tempfile("fpa-key-")
  writeLines(key, tmp, useBytes = TRUE)
  on.exit(unlink(tmp), add = TRUE)
  id <- unname(tools::md5sum(tmp))
  file.path(fpa_excel_cache_dir(), paste0(id, ".rds"))
}

fpa_excel_cache_get <- function(key) {
  if (!nzchar(key) || !fpa_excel_cache_on()) return(NULL)
  stats <- fpa_excel_cache_stats()
  if (exists(key, envir = .fpa_excel_mem, inherits = FALSE)) {
    stats$hit <- stats$hit + 1L
    return(.fpa_excel_mem[[key]])
  }
  rds <- fpa_excel_cache_file(key)
  if (!file.exists(rds)) {
    stats$miss <- stats$miss + 1L
    return(NULL)
  }
  got <- tryCatch(readRDS(rds), error = function(e) NULL)
  if (is.null(got) || !is.list(got) || !identical(got$key, key)) {
    stats$miss <- stats$miss + 1L
    return(NULL)
  }
  .fpa_excel_mem[[key]] <- got$value
  stats$hit <- stats$hit + 1L
  got$value
}

fpa_excel_cache_put <- function(key, value) {
  if (!nzchar(key) || !fpa_excel_cache_on()) return(invisible(value))
  .fpa_excel_mem[[key]] <- value
  tryCatch(
    saveRDS(list(key = key, value = value), fpa_excel_cache_file(key), compress = FALSE),
    error = function(e) NULL
  )
  invisible(value)
}

#' Sheet names, cached with the file size and modification time.
fpa_excel_sheets <- function(path) {
  key <- if (fpa_excel_cache_on()) fpa_excel_cache_key(path, "sheets") else ""
  if (nzchar(key)) {
    hit <- fpa_excel_cache_get(key)
    if (!is.null(hit)) return(hit)
  }
  sheets <- readxl::excel_sheets(path)
  if (nzchar(key)) fpa_excel_cache_put(key, sheets)
  sheets
}

#' Quiet only the readxl column-name repair note. Every other warning and message still surfaces.
fpa_excel_muffle_new_names <- function(w) {
  repair <- inherits(w, "rlib_message_name_repair") || grepl("New names", conditionMessage(w), fixed = TRUE)
  if (!repair) return(invisible(NULL))
  if (inherits(w, "message")) invokeRestart("muffleMessage")
  invokeRestart("muffleWarning")
}

#' One grid from readxl. Blank column names stay quiet. Any other warning, and every error, still surfaces.
#' The grid is reused until the file size or modification time changes.
fpa_read_excel <- function(path, ...) {
  args <- list(...)
  args$.name_repair <- "minimal"
  extra <- paste(
    paste(as.character(args$sheet %||% ""), collapse = ","),
    paste(as.character(args$n_max %||% ""), collapse = ","),
    paste(as.character(args$col_names %||% TRUE), collapse = ","),
    paste(as.character(args$col_types %||% ""), collapse = ","),
    sep = "#"
  )
  key <- if (fpa_excel_cache_on()) fpa_excel_cache_key(path, "grid", extra) else ""
  if (nzchar(key)) {
    hit <- fpa_excel_cache_get(key)
    if (!is.null(hit)) return(hit)
  }
  args$path <- path
  val <- withCallingHandlers(
    do.call(readxl::read_excel, args),
    warning = fpa_excel_muffle_new_names,
    message = fpa_excel_muffle_new_names
  )
  if (nzchar(key)) fpa_excel_cache_put(key, val)
  val
}

#' CSV vs Excel from the filename, then from the first bytes.
#' The wizard no longer asks for a format: .xlsx/.xls/.xlsm -> Excel, else CSV.
#' If the extension is wrong, PKZIP or OLE magic still picks Excel.
fpa_sniff_kind <- function(path) {
  ext <- tolower(tools::file_ext(path))
  bytes <- "unknown"
  if (file.exists(path)) {
    raw <- tryCatch({
      con <- file(path, "rb")
      on.exit(close(con), add = TRUE)
      readBin(con, what = "raw", n = 8L)
    }, error = function(e) raw(0))
    if (length(raw) >= 2L && identical(raw[1:2], as.raw(c(0x50, 0x4b)))) {
      bytes <- "excel"
    } else if (length(raw) >= 4L && identical(raw[1:4], as.raw(c(0xd0, 0xcf, 0x11, 0xe0)))) {
      bytes <- "excel"
    } else if (length(raw) > 0L) {
      bytes <- "csv"
    }
  }
  if (ext %in% c("xlsx", "xls", "xlsm") || identical(bytes, "excel")) return("excel")
  "csv"
}

fpa_header_expect <- function(src) {
  if (is.null(src)) return(character())
  cmap <- src$column_map %||% list()
  declared <- src$headers_declared %||% character()
  out <- unique(trimws(c(names(cmap), as.character(declared))))
  out[!is.na(out) & nzchar(out)]
}

fpa_excel_norm <- function(x) {
  x <- gsub("\u00a0", " ", as.character(x), fixed = TRUE)
  tolower(trimws(gsub("\\s+", " ", x)))
}

fpa_excel_header_text <- function(cells) {
  out <- as.character(cells)
  out[is.na(out)] <- ""
  num <- suppressWarnings(as.numeric(out))
  serial <- grepl("^[0-9]{5}(\\.0+)?$", trimws(out)) & is.finite(num) & num > 20000 & num < 80000
  if (any(serial)) {
    d <- as.Date(num[serial], origin = "1899-12-30")
    out[serial] <- sprintf(
      "%s-%s-%s", month.abb[as.integer(format(d, "%m"))], format(d, "%d"), format(d, "%Y")
    )
  }
  trimws(gsub("\\s+", " ", gsub("\u00a0", " ", out, fixed = TRUE)))
}

fpa_excel_row_hits <- function(cells, expect) {
  got <- fpa_excel_norm(fpa_excel_header_text(cells))
  got <- got[nzchar(got)]
  sum(unique(fpa_excel_norm(expect)) %in% got)
}

#' The sheet and the row that carry the headers named in the JSON.
fpa_excel_locate <- function(path, expect) {
  sheets <- tryCatch(fpa_excel_sheets(path), error = function(e) character())
  if (!length(sheets)) return(NULL)
  best <- NULL
  for (sh in sheets) {
    preview <- tryCatch(
      as.data.frame(
        fpa_read_excel(path, sheet = sh, col_names = FALSE, n_max = 40, col_types = "text"),
        stringsAsFactors = FALSE
      ),
      error = function(e) NULL
    )
    if (is.null(preview) || !nrow(preview)) next
    for (i in seq_len(nrow(preview))) {
      n <- fpa_excel_row_hits(unlist(preview[i, , drop = TRUE], use.names = FALSE), expect)
      if (is.null(best) || n > best$n) best <- list(n = n, sheet = sh, row = i)
    }
  }
  if (is.null(best) || best$n < 2L) return(NULL)
  full <- tryCatch(
    as.data.frame(
        fpa_read_excel(path, sheet = best$sheet, col_names = FALSE, col_types = "text"),
      stringsAsFactors = FALSE
    ),
    error = function(e) NULL
  )
  if (is.null(full) || best$row > nrow(full)) return(NULL)
  hdr <- fpa_excel_header_text(unlist(full[best$row, , drop = TRUE], use.names = FALSE))
  want <- fpa_excel_norm(expect)
  hit <- match(fpa_excel_norm(hdr), want)
  hdr[!is.na(hit)] <- expect[hit[!is.na(hit)]]
  keep <- nzchar(hdr)
  if (!any(keep)) return(NULL)
  body <- full[-seq_len(best$row), keep, drop = FALSE]
  names(body) <- hdr[keep]
  if (any(duplicated(names(body)))) names(body) <- make.unique(names(body), sep = " ")
  rownames(body) <- NULL
  body
}

fpa_amount_num <- function(x) {
  s <- trimws(as.character(x))
  s[is.na(s)] <- ""
  s <- gsub("[ \u00a0\u202f\u20ac$\u00a3]", "", s, perl = TRUE)
  s <- sub("^\\((.*)\\)$", "-\\1", s)
  comma <- regexpr(",[^,]*$", s)
  dot <- regexpr("\\.[^.]*$", s)
  both <- comma > 0 & dot > 0
  both[is.na(both)] <- FALSE
  eu <- both & comma > dot
  eu[is.na(eu)] <- FALSE
  s[eu] <- gsub(".", "", s[eu], fixed = TRUE)
  s[both & !eu] <- gsub(",", "", s[both & !eu], fixed = TRUE)
  s <- gsub(",", ".", s, fixed = TRUE)
  s[!nzchar(s)] <- NA_character_
  suppressWarnings(as.numeric(s))
}

fpa_scale_from_text <- function(text) {
  t <- tolower(paste(as.character(text %||% ""), collapse = " "))
  if (grepl("in millions|en millions", t)) return(1e6)
  if (grepl("in thousands|en milliers", t)) return(1e3)
  1
}

#' Banner printed on the sheet. 1 when the first rows do not say thousands or millions.
#' This does not change a number. The confirmed unit does.
fpa_source_header_scale <- function(path) {
  path <- as.character(path %||% "")
  if (length(path) != 1L || !nzchar(path) || !file.exists(path)) return(1)
  if (!grepl("\\.(xls|xlsx|xlsm)$", path, ignore.case = TRUE)) return(1)
  if (!requireNamespace("readxl", quietly = TRUE)) return(1)
  sheets <- tryCatch(fpa_excel_sheets(path), error = function(e) character())
  for (sh in sheets) {
    preview <- tryCatch(
      as.data.frame(
        fpa_read_excel(path, sheet = sh, n_max = 8, col_names = FALSE, col_types = "text"),
        stringsAsFactors = FALSE
      ),
      error = function(e) NULL
    )
    if (is.null(preview) || !nrow(preview)) next
    scale <- fpa_scale_from_text(unlist(preview[seq_len(min(8L, nrow(preview))), , drop = FALSE]))
    if (scale > 1) return(scale)
  }
  1
}

fpa_source_fold <- function(x) {
  raw <- tolower(paste(as.character(x %||% ""), collapse = " "))
  fold <- iconv(raw, to = "ASCII//TRANSLIT")
  if (is.na(fold) || !nzchar(fold)) fold <- raw
  fold
}

#' kWh, days, rates, headcount and unit prices are never multiplied.
fpa_source_is_exempt <- function(source) {
  if (is.null(source)) return(FALSE)
  blob <- fpa_source_fold(c(
    source$source_name, source$source_id, source$file_role
  ))
  grepl(
    "kwh|\\bheures\\b|\\bhours\\b|\\btonnes\\b|effectif|headcount|\\bdso\\b|\\bdpo\\b|\\bdio\\b|\\btaux\\b|\\brates\\b|\\bmarge\\b|\\bmargin\\b|prix unitaire|unit price|\\btarif\\b",
    blob
  )
}

#' Euro statement, capex, debt, or a fixed-charge file. An exempt driver stays out.
fpa_source_is_monetary <- function(source) {
  if (is.null(source)) return(FALSE)
  role <- tolower(as.character(source$file_role %||% ""))
  if (role %in% c("pnl_actuals", "pnl_monthly", "opening_bs", "budget")) return(TRUE)
  blob <- fpa_source_fold(c(source$source_name, source$source_id, source$file_role))
  named <- grepl("capex|dette|debt|investiss|charges fixes|fixed charge|fixed_monthly|loyer", blob)
  if (isTRUE(fpa_source_is_exempt(source)) && !named &&
      !role %in% c("pnl_actuals", "pnl_monthly", "opening_bs", "budget", "decisions")) {
    return(FALSE)
  }
  if (named) return(TRUE)
  identical(role, "decisions")
}

#' 1, 1 000 or 1 000 000 from amount_scale, else from source_unit. Never from the banner.
fpa_source_configured_scale <- function(source) {
  if (is.null(source)) return(1)
  unit <- toupper(gsub("[^A-Z]", "", as.character(source$source_unit %||% "")))
  from_unit <- if (identical(unit, "EUR")) {
    1
  } else if (identical(unit, "KEUR")) {
    1000
  } else if (identical(unit, "MEUR")) {
    1e6
  } else {
    NA_real_
  }
  declared <- suppressWarnings(as.numeric(source$amount_scale %||% NA_real_))
  if (length(declared) == 1L && is.finite(declared) && declared %in% c(1, 1000, 1e6)) {
    return(declared)
  }
  if (is.finite(from_unit)) return(from_unit)
  1
}

fpa_source_has_explicit_scale <- function(source) {
  if (is.null(source)) return(FALSE)
  unit <- toupper(gsub("[^A-Z]", "", as.character(source$source_unit %||% "")))
  if (unit %in% c("EUR", "KEUR", "MEUR")) return(TRUE)
  declared <- suppressWarnings(as.numeric(source$amount_scale %||% NA_real_))
  length(declared) == 1L && is.finite(declared) && declared %in% c(1, 1000, 1e6)
}

#' The factor this source is allowed to apply. Exempt drivers stay at 1.
fpa_source_amount_scale <- function(source, path = NULL) {
  if (!isTRUE(fpa_source_is_monetary(source))) return(1)
  fpa_source_configured_scale(source)
}

fpa_scale_unit_label <- function(scale) {
  if (is.finite(scale) && scale >= 1e6) return(fpa_txt("scale_unit_meur"))
  if (is.finite(scale) && scale >= 1000) return(fpa_txt("scale_unit_keur"))
  fpa_txt("scale_unit_eur")
}

fpa_scale_banner_label <- function(scale) {
  if (is.finite(scale) && scale >= 1e6) return(fpa_txt("scale_banner_millions"))
  fpa_txt("scale_banner_thousands")
}

#' A fixed charge is euros. A day count, a rate, a price or a quantity is not.
fpa_param_is_euro <- function(id) {
  id <- fpa_source_fold(id)
  if (!nzchar(id)) return(FALSE)
  if (grepl("dso|dpo|dio|taux|rate|marge|margin|effectif|headcount|prix|price|kwh|heure|hour|tonne|pct|pourcent|util|quantit|\\bqty\\b", id)) {
    return(FALSE)
  }
  grepl("charge\\.fixe|charges\\.fixes|charges fixes|^loyer$|fixed.?charge", id)
}

fpa_column_is_euro <- function(name) {
  nm <- fpa_source_fold(name)
  if (!nzchar(nm)) return(FALSE)
  if (grepl("periode|period|date|jour|\\bday\\b|libelle|label|type|taux|rate|marge|margin|dso|dpo|dio|kwh|heure|hour|tonne|effectif|headcount|prix|price|tarif|quantit|\\bqty\\b|volume|pct|pourcent|util|interest", nm)) {
    return(FALSE)
  }
  grepl("montant|amount|valeur|charge|loyer|\\beur\\b|euro", nm)
}

fpa_scale_euro_frame <- function(df, scale) {
  if (is.null(df) || !ncol(df) || !is.finite(scale) || scale == 1) return(df)
  for (nm in names(df)) {
    if (!isTRUE(fpa_column_is_euro(nm))) next
    df[[nm]] <- suppressWarnings(as.numeric(df[[nm]])) * scale
  }
  df
}

#' Warning when the sheet banner and the confirmed unit disagree. Numbers stay.
fpa_scale_conflict_findings <- function(config, paths = NULL) {
  findings <- fpa_findings_empty()
  i <- 0L
  for (source in config$sources %||% list()) {
    i <- i + 1L
    if (!isTRUE(fpa_source_is_monetary(source))) next
    label <- as.character(source$source_name %||% "")
    if (!nzchar(label)) label <- as.character(source$file_role %||% "fichier")
    declared <- suppressWarnings(as.numeric(source$amount_scale %||% NA_real_))
    unit <- toupper(gsub("[^A-Z]", "", as.character(source$source_unit %||% "")))
    from_unit <- if (identical(unit, "EUR")) 1 else if (identical(unit, "KEUR")) 1000 else if (identical(unit, "MEUR")) 1e6 else NA_real_
    if (length(declared) == 1L && is.finite(declared) && declared %in% c(1, 1000, 1e6) &&
        is.finite(from_unit) && declared != from_unit) {
      findings <- rbind(findings, fpa_finding(
        "scale_unit_conflict", "warning",
        fpa_txt("scale_unit_conflict", label, unit, format(declared, scientific = FALSE, trim = TRUE))
      ))
    }
    path <- tryCatch(fpa_chain_source_path(config, source), error = function(e) "")
    if (!nzchar(path %||% "") && !is.null(paths)) {
      role <- as.character(source$file_role %||% "")
      path <- tryCatch(fpa_resolve_path(config, role, paths), error = function(e) "")
    }
    header <- fpa_source_header_scale(path)
    applied <- fpa_source_configured_scale(source)
    if (header > 1 && header != applied) {
      findings <- rbind(findings, fpa_finding(
        "scale_conflict", "warning",
        fpa_txt(
          "scale_conflict", label,
          fpa_scale_banner_label(header),
          fpa_scale_unit_label(applied)
        )
      ))
    }
  }
  findings
}

fpa_try_excel <- function(path, expect = NULL) {
  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("readxl manquant")
  }
  expect <- unique(trimws(as.character(expect %||% character())))
  expect <- expect[!is.na(expect) & nzchar(expect)]
  if (length(expect) >= 2L) {
    found <- fpa_excel_locate(path, expect)
    if (!is.null(found)) return(found)
  }
  as.data.frame(fpa_read_excel(path), stringsAsFactors = FALSE)
}

#' One header cell, as the wizard stored it.
#' Newlines collapse to a space. An Excel date serial in a header becomes Dec-31-2021.
fpa_header_one <- function(x) {
  if (length(x) != 1L) {
    if (!length(x)) return("")
    x <- x[[1]]
  }
  if (inherits(x, "POSIXt") || inherits(x, "Date")) {
    d <- as.Date(x)
    if (is.na(d)) return("")
    mo <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
    return(paste0(mo[as.integer(format(d, "%m"))], "-", format(d, "%d-%Y")))
  }
  if (is.numeric(x)) {
    if (!is.finite(x)) return("")
    if (x >= 20000 && x <= 80000 && abs(x - round(x)) < 1e-4) {
      d <- as.Date(round(x), origin = "1899-12-30")
      if (!is.na(d)) {
        mo <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
        return(paste0(mo[as.integer(format(d, "%m"))], "-", format(d, "%d-%Y")))
      }
    }
    return(trimws(as.character(x)))
  }
  if (is.null(x) || length(x) == 0L || is.na(x)) return("")
  x <- as.character(x)
  if (is.na(x) || !nzchar(x)) return("")
  x <- gsub("[\r\n\t]+", " ", x, perl = TRUE)
  x <- gsub("[ ]{2,}", " ", x)
  x <- trimws(x)
  if (grepl("^[0-9]+$", x)) {
    n <- suppressWarnings(as.numeric(x))
    if (is.finite(n) && n >= 20000 && n <= 80000) {
      d <- as.Date(n, origin = "1899-12-30")
      if (!is.na(d)) {
        mo <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
        return(paste0(mo[as.integer(format(d, "%m"))], "-", format(d, "%d-%Y")))
      }
    }
  }
  x
}

fpa_row_headers <- function(raw, i) {
  vapply(seq_len(ncol(raw)), function(j) fpa_header_one(raw[[j]][[i]]), character(1))
}

#' Promote the row that carries the declared headers. Title rows above it are dropped.
#' Returns NULL when fewer than two declared headers sit on the same row.
fpa_frame_declared_header <- function(raw, wanted, max_scan = 40L) {
  if (is.null(raw) || !nrow(raw) || !ncol(raw)) return(NULL)
  wanted <- unique(vapply(wanted, fpa_header_one, character(1)))
  wanted <- wanted[nzchar(wanted)]
  if (!length(wanted)) return(NULL)
  best_n <- 0L
  best_i <- NA_integer_
  last <- min(nrow(raw), as.integer(max_scan))
  for (i in seq_len(last)) {
    n <- sum(wanted %in% fpa_row_headers(raw, i))
    if (n > best_n) {
      best_n <- n
      best_i <- i
    }
  }
  if (!is.finite(best_i) || best_n < 2L || best_i >= nrow(raw)) return(NULL)
  hdr <- fpa_row_headers(raw, best_i)
  blank <- !nzchar(hdr)
  if (any(blank)) hdr[blank] <- paste0("...", seq_len(sum(blank)))
  body <- raw[(best_i + 1L):nrow(raw), , drop = FALSE]
  names(body) <- make.unique(hdr, sep = " ")
  body
}

#' Workbook whose first sheet is a cover. Pick the sheet whose header matches the declaration.
#' A workbook with no fitting sheet returns ok = FALSE and a message. It does not return the cover.
fpa_excel_sheet_choice <- function(path, wanted) {
  fail <- function(msg) {
    list(ok = FALSE, sheet = "", columns = character(), rows = 0L, message = msg, data = NULL)
  }
  if (!requireNamespace("readxl", quietly = TRUE)) return(fail("readxl manquant"))
  if (!nzchar(path %||% "") || !file.exists(path)) return(fail(fpa_txt("sheet_stop", basename(path %||% ""), "")))
  key <- ""
  if (fpa_excel_cache_on()) {
    key <- fpa_excel_cache_key(path, "choice", paste(unique(as.character(wanted %||% "")), collapse = "\t"))
    hit <- fpa_excel_cache_get(key)
    if (!is.null(hit)) return(hit)
  }
  store <- function(out) {
    if (nzchar(key)) fpa_excel_cache_put(key, out)
    out
  }
  sheets <- tryCatch(fpa_excel_sheets(path), error = function(e) character(0))
  need <- unique(vapply(wanted, fpa_header_one, character(1)))
  need <- need[nzchar(need)]
  if (!length(sheets) || !length(need)) {
    return(store(fail(fpa_txt("sheet_stop", basename(path), paste(need, collapse = ", ")))))
  }
  best <- NULL
  for (sh in sheets) {
    raw <- tryCatch(
      as.data.frame(
        fpa_read_excel(path, sheet = sh, col_names = FALSE, n_max = 40),
        stringsAsFactors = FALSE
      ),
      error = function(e) NULL
    )
    if (is.null(raw) || !nrow(raw)) next
    for (i in seq_len(nrow(raw))) {
      n <- sum(need %in% fpa_row_headers(raw, i))
      if (is.null(best) || n > best$n) best <- list(n = n, sheet = sh, row = i)
    }
  }
  if (is.null(best) || best$n < 2L) {
    return(store(fail(fpa_txt("sheet_stop", basename(path), paste(need, collapse = ", ")))))
  }
  raw <- tryCatch(
    as.data.frame(
      fpa_read_excel(path, sheet = best$sheet, col_names = FALSE),
      stringsAsFactors = FALSE
    ),
    error = function(e) NULL
  )
  frame <- if (is.null(raw)) NULL else fpa_frame_declared_header(raw, wanted, max_scan = nrow(raw))
  if (is.null(frame)) {
    return(store(fail(fpa_txt("sheet_stop", basename(path), paste(need, collapse = ", ")))))
  }
  cols <- names(frame)
  cols <- cols[!grepl("^\\.{3}", cols)]
  store(list(
    ok = TRUE, sheet = best$sheet, columns = cols, rows = nrow(frame),
    message = "", data = frame
  ))
}

fpa_excel_declared_frame <- function(path, wanted) {
  choice <- fpa_excel_sheet_choice(path, wanted)
  if (!isTRUE(choice$ok)) return(NULL)
  choice$data
}

fpa_try_csv <- function(path) {
  key <- if (fpa_excel_cache_on()) fpa_excel_cache_key(path, "csv", "try") else ""
  if (nzchar(key)) {
    hit <- fpa_excel_cache_get(key)
    if (!is.null(hit)) return(hit)
  }
  val <- tryCatch(
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8"),
    error = function(e) {
      utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "latin1")
    }
  )
  if (nzchar(key) && is.data.frame(val)) fpa_excel_cache_put(key, val)
  val
}

#' CSV read that keeps the file's own separator and encoding.
#' The separator is sniffed from the header line (`;` when it outnumbers `,`).
#' Both are returned as attributes so a writer can save the file the way it came.
fpa_csv_read_sniff <- function(path, nrows = -1L) {
  if (!nzchar(path %||% "") || !file.exists(path)) return(NULL)
  raw <- tryCatch(readBin(path, what = "raw", n = min(file.info(path)$size, 262144)), error = function(e) raw(0))
  if (!length(raw)) return(NULL)
  raw <- raw[raw != as.raw(0)]
  enc <- if (validUTF8(rawToChar(raw))) "UTF-8" else "latin1"
  nl <- which(raw == as.raw(10L))
  head_raw <- if (length(nl)) raw[seq_len(nl[[1]] - 1L)] else raw
  n_semi <- sum(head_raw == as.raw(59L))
  n_comma <- sum(head_raw == as.raw(44L))
  sep <- if (n_semi > n_comma) ";" else ","
  extra <- paste(sep, enc, as.character(nrows), sep = "#")
  key <- if (fpa_excel_cache_on() && identical(as.integer(nrows), -1L)) {
    fpa_excel_cache_key(path, "csv-sniff", extra)
  } else {
    ""
  }
  if (nzchar(key)) {
    hit <- fpa_excel_cache_get(key)
    if (!is.null(hit)) return(hit)
  }
  df <- tryCatch(
    utils::read.csv(
      path, sep = sep, stringsAsFactors = FALSE, check.names = FALSE,
      fileEncoding = if (identical(enc, "UTF-8")) "UTF-8-BOM" else "latin1", nrows = nrows
    ),
    error = function(e) NULL
  )
  if (is.null(df)) return(NULL)
  attr(df, "fpa_sep") <- sep
  attr(df, "fpa_encoding") <- enc
  if (nzchar(key)) fpa_excel_cache_put(key, df)
  df
}

#' Write a data.frame back with the separator and encoding it was read with.
fpa_csv_write_same <- function(df, path, sep = attr(df, "fpa_sep") %||% ",",
                               encoding = attr(df, "fpa_encoding") %||% "UTF-8") {
  needs <- which(vapply(df, function(col) {
    is.character(col) && any(grepl(paste0("[", sep, "\"\n]"), col[!is.na(col)]))
  }, logical(1)))
  utils::write.table(
    df, path, sep = sep, dec = ".", row.names = FALSE, col.names = TRUE,
    quote = if (length(needs)) unname(needs) else FALSE, na = "", qmethod = "double",
    fileEncoding = if (identical(encoding, "latin1")) "latin1" else "UTF-8"
  )
  invisible(TRUE)
}

#' Read a CSV or Excel file into a data.frame.
fpa_read_raw_file <- function(path, expect = NULL) {
  if (!file.exists(path)) {
    return(structure(list(error = "missing", path = path, data = NULL), class = "fpa_read_result"))
  }
  kind <- fpa_sniff_kind(path)
  # An Excel file is never passed to read.table. A wrong sheet stops in the financial reader.
  if (identical(kind, "excel")) {
    df <- tryCatch(fpa_try_excel(path, expect), error = function(e) {
      structure(
        list(error = "read_fail", path = path, message = conditionMessage(e), data = NULL),
        class = "fpa_read_result"
      )
    })
    if (inherits(df, "fpa_read_result")) return(df)
    return(structure(list(error = NULL, path = path, data = df), class = "fpa_read_result"))
  }
  first <- fpa_try_csv
  second <- function(p) fpa_try_excel(p, expect)
  df <- tryCatch(
    first(path),
    error = function(e1) {
      tryCatch(
        second(path),
        error = function(e2) {
          structure(
            list(
              error = "read_fail",
              path = path,
              message = conditionMessage(e1),
              data = NULL
            ),
            class = "fpa_read_result"
          )
        }
      )
    }
  )
  if (inherits(df, "fpa_read_result")) return(df)
  structure(list(error = NULL, path = path, data = df), class = "fpa_read_result")
}

#' The row label is the first text cell. Numbers in that row are formatted from it.
fpa_file_row_label <- function(row) {
  if (!is.data.frame(row) || !ncol(row)) return("")
  for (j in seq_along(row)) {
    v <- row[[j]][[1]]
    if (is.character(v) && length(v) == 1L && !is.na(v) && nzchar(trimws(v))) return(as.character(v))
  }
  ""
}

#' One popup cell. Euro amounts are whole. Margins and growth are percents.
#' EPS, the share price and the exchange rate keep two decimals. Text stays as written.
fpa_file_cell_text <- function(label, v) {
  if (length(v) != 1L || is.na(v)) return("")
  if (is.character(v)) {
    raw <- trimws(v)
    if (!nzchar(raw) || identical(raw, "-")) return(as.character(v))
    num <- suppressWarnings(as.numeric(raw))
    if (!is.finite(num)) return(as.character(v))
    v <- num
  } else if (!is.numeric(v)) {
    return(as.character(v))
  }
  lab <- tolower(trimws(as.character(label %||% "")))
  num <- function(x, digits) {
    format(round(x, digits), nsmall = digits, decimal.mark = ",", big.mark = " ", scientific = FALSE, trim = TRUE)
  }
  if (grepl("growth|margin|marge|croissance", lab) || grepl("%$", lab)) {
    return(paste0(num(100 * v, 1), " %"))
  }
  if (grepl("eps|per share|bnpa|exchange rate|share price|taux de change", lab) || grepl("\\bfx\\b", lab)) {
    return(num(v, 2))
  }
  if (grepl("tev/|^p/|price/|shares out", lab)) return(num(v, 2))
  num(v, 0)
}

#' Frame shown in the raw-file popup. A CSV keeps its own separator.
#' fpa_try_csv stays comma-only; this preview does not use it for CSV.
fpa_raw_preview_frame <- function(path) {
  if (identical(tolower(tools::file_ext(path)), "csv")) {
    df <- fpa_csv_read_sniff(path)
    if (is.null(df)) {
      return(structure(
        list(error = "read_fail", path = path, message = "", data = NULL),
        class = "fpa_read_result"
      ))
    }
    return(structure(list(error = NULL, path = path, data = df), class = "fpa_read_result"))
  }
  fpa_read_raw_file(path)
}

#' Write edited cells back into a CSV, keeping its separator and encoding.
#' `values` names are "row_col" (1-based). A missing name is left untouched.
#' An empty cell in a numeric column is written blank, not as the word NA.
fpa_raw_edit_apply <- function(path, values) {
  df <- fpa_csv_read_sniff(path)
  if (is.null(df) || !length(values)) return(list(ok = !is.null(df), n = 0L))
  n <- 0L
  keys <- names(values)
  for (key in keys) {
    parts <- strsplit(key, "_", fixed = TRUE)[[1]]
    if (length(parts) != 2L) next
    i <- suppressWarnings(as.integer(parts[[1]]))
    j <- suppressWarnings(as.integer(parts[[2]]))
    if (!is.finite(i) || !is.finite(j) || i < 1L || j < 1L || i > nrow(df) || j > ncol(df)) next
    raw <- trimws(as.character(values[[key]] %||% ""))
    if (is.numeric(df[[j]])) {
      raw <- gsub(" ", "", raw, fixed = TRUE)
      if (!nzchar(raw)) {
        new <- NA_real_
      } else {
        num <- suppressWarnings(as.numeric(gsub(",", ".", raw, fixed = TRUE)))
        if (!is.finite(num)) {
          df[[j]] <- as.character(df[[j]])
          df[[j]][is.na(df[[j]])] <- ""
          new <- raw
        } else {
          new <- num
        }
      }
    } else if (!nzchar(raw)) {
      new <- ""
    } else {
      new <- raw
    }
    old <- df[[j]][[i]]
    same <- if (is.numeric(new) && is.numeric(old)) {
      (is.na(old) && is.na(new)) || (is.finite(old) && is.finite(new) && abs(old - new) < 1e-8)
    } else {
      old_txt <- if (length(old) != 1L || is.na(old)) "" else as.character(old)
      identical(old_txt, as.character(new))
    }
    if (same) next
    df[[j]][[i]] <- new
    n <- n + 1L
  }
  if (n > 0L) fpa_csv_write_same(df, path)
  list(ok = TRUE, n = n)
}

fpa_month_from_name <- function(folded) {
  keys <- c(
    fpa_txt("month_9"), "september", "decembre", "december", fpa_txt("month_11"), "november",
    fpa_txt("month_10"), "october", fpa_txt("month_1"), "january", "fevrier", "february",
    fpa_txt("month_7"), "august", fpa_txt("month_4"), "april", "march", fpa_txt("month_6"), "june", "july",
    fpa_txt("month_3"), "aout", "juil", "janv", "fevr", "sept", "oct", "nov", "dec",
    "apr", "avr", "aug", "fev", "feb", "jan", "mar", "may", fpa_txt("month_5"), "jun",
    "jul", "sep"
  )
  vals <- c(
    9, 9, 12, 12, 11, 11,
    10, 10, 1, 1, 2, 2,
    7, 8, 4, 4, 3, 6, 6, 7,
    3, 8, 7, 1, 2, 9, 10, 11, 12,
    4, 4, 8, 2, 2, 1, 3, 5, 5, 6,
    7, 9
  )
  tokens <- unlist(strsplit(folded, "\\s+"))
  for (i in seq_along(keys)) {
    if (keys[[i]] %in% tokens) return(vals[[i]])
  }
  NA_integer_
}

fpa_month_end <- function(year, month) {
  n <- max(length(year), length(month))
  if (!n) return(as.Date(character(0)))
  year <- rep_len(as.integer(year), n)
  month <- rep_len(as.integer(month), n)
  out <- as.Date(rep(NA, n))
  for (i in seq_len(n)) {
    if (is.na(year[[i]]) || is.na(month[[i]])) next
    d0 <- as.Date(sprintf("%04d-%02d-01", year[[i]], month[[i]]))
    out[[i]] <- seq(d0, by = "month", length.out = 2)[[2]] - 1
  }
  out
}

fpa_expand_year <- function(yy) {
  yy <- as.integer(yy)
  if (is.na(yy)) return(NA_integer_)
  if (yy >= 100L) return(yy)
  if (yy >= 90L) 1900L + yy else 2000L + yy
}

#' Parse a period label: YYYY-MM, YYYYMM, YYMM, 01, Janvier, janv-24, 01/2024.
fpa_parse_period_one <- function(s, year_hint = NA_integer_) {
  s <- trimws(as.character(s))
  if (!nzchar(s)) return(as.Date(NA))
  if (grepl("^\\d{4}-\\d{2}-\\d{2}$", s)) return(as.Date(s))
  if (grepl("^\\d{4}-\\d{2}$", s)) {
    d0 <- as.Date(paste0(s, "-01"))
    return(seq(d0, by = "month", length.out = 2)[[2]] - 1)
  }
  if (grepl("^20\\d{2}$", s)) return(as.Date(paste0(s, "-12-31")))
  if (grepl("^20\\d{2}(0[1-9]|1[0-2])$", s)) {
    year <- as.integer(substr(s, 1, 4))
    month <- as.integer(substr(s, 5, 6))
    return(fpa_month_end(year, month))
  }
  if (grepl("^\\d{2}(0[1-9]|1[0-2])$", s) && nchar(s) == 4L) {
    yy <- as.integer(substr(s, 1, 2))
    month <- as.integer(substr(s, 3, 4))
    if (!is.na(yy) && yy > 12L) return(fpa_month_end(fpa_expand_year(yy), month))
  }
  folded <- fpa_fold_header(s)
  compact <- gsub("\\s+", "", folded)
  m <- regmatches(folded, regexpr("20[0-9]{2}", folded, perl = TRUE))
  year_from_text <- if (length(m) && nzchar(m)) as.integer(m) else NA_integer_
  month <- fpa_month_from_name(folded)
  if (!is.na(month)) {
    year <- year_from_text
    if (is.na(year)) {
      trail <- sub("^.*?([0-9]{2})$", "\\1", compact)
      if (grepl("^[0-9]{2}$", trail) && nchar(compact) > 2L) {
        tval <- as.integer(trail)
        if (!is.na(tval) && tval > 12L) year <- fpa_expand_year(tval)
      }
    }
    if (is.na(year)) year <- year_hint
    if (is.na(year)) return(as.Date(NA))
    return(fpa_month_end(year, month))
  }
  if (grepl("^(0?[1-9]|1[0-2])$", compact)) {
    if (is.na(year_hint)) return(as.Date(NA))
    return(fpa_month_end(year_hint, as.integer(compact)))
  }
  if (grepl("^(20[0-9]{2})[-/. ](0?[1-9]|1[0-2])", folded)) {
    parts <- regmatches(folded, regexec("(20[0-9]{2})[-/. ](0?[1-9]|1[0-2])", folded))[[1]]
    return(fpa_month_end(as.integer(parts[[2]]), as.integer(parts[[3]])))
  }
  if (grepl("^(0?[1-9]|1[0-2])[-/. ](20[0-9]{2})", folded)) {
    parts <- regmatches(folded, regexec("(0?[1-9]|1[0-2])[-/. ](20[0-9]{2})", folded))[[1]]
    return(fpa_month_end(as.integer(parts[[3]]), as.integer(parts[[2]])))
  }
  as.Date(NA)
}

#' Parse YYYY-MM, YYYY-MM-DD, month names, YYMM, or MM to Date (month-end).
fpa_parse_period <- function(x) {
  x <- as.character(x)
  out <- as.Date(rep(NA, length(x)))
  years <- integer(0)
  for (i in seq_along(x)) {
    out[[i]] <- fpa_parse_period_one(x[[i]])
    if (!is.na(out[[i]])) years <- c(years, as.integer(format(out[[i]], "%Y")))
  }
  hint <- if (length(years)) max(years) else as.integer(format(Sys.Date(), "%Y"))
  for (i in seq_along(x)) {
    if (!is.na(out[[i]])) next
    out[[i]] <- fpa_parse_period_one(x[[i]], year_hint = hint)
  }
  out
}

#' Month start Date from period_end Date.
fpa_month_key <- function(period_end) {
  format(as.Date(period_end), "%Y-%m")
}

#' Apply column_map for a long layout: rename known roles to engine names.
fpa_apply_long_map <- function(df, column_map) {
  if (is.null(column_map) || !length(column_map)) return(df)
  ren <- character(0)
  for (hdr in names(column_map)) {
    role <- as.character(column_map[[hdr]])
    if (role %in% c("IGNORE", "commentaire", "")) next
    if (hdr %in% names(df)) {
      ren[[hdr]] <- role
    }
  }
  # Avoid duplicate target names by keeping first
  for (old in names(ren)) {
    new <- ren[[old]]
    if (old == new) next
    if (new %in% names(df) && new != old) {
      # keep engine name already present
      next
    }
    names(df)[names(df) == old] <- new
  }
  df
}

#' Pivot wide amount columns to long using compiled periods[].
#' Joins on period_end, never on user label N alone.
fpa_pivot_wide <- function(df, source) {
  cmap <- source$column_map %||% list()
  periods <- source$periods %||% list()
  # Find libelle column
  label_hdr <- NULL
  for (hdr in names(cmap)) {
    if (identical(cmap[[hdr]], "libelle") && hdr %in% names(df)) {
      label_hdr <- hdr
      break
    }
  }
  if (is.null(label_hdr)) {
    # Heuristic
    for (c in names(df)) {
      if (grepl("libelle|poste|label|ligne", c, ignore.case = TRUE)) {
        label_hdr <- c
        break
      }
    }
  }
  if (is.null(label_hdr)) {
    stop(fpa_txt("loc_label_col_missing"))
  }
  rows <- list()
  if (length(periods)) {
    for (p in periods) {
      hdr <- as.character(p$header %||% "")
      if (!nzchar(hdr) || !(hdr %in% names(df))) next
      pe <- p$period_end
      if (is.null(pe) || !nzchar(as.character(pe))) {
        # Cannot use without period_end
        next
      }
      grain <- as.character(p$grain %||% "year")
      for (i in seq_len(nrow(df))) {
        amt <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df[[hdr]][[i]]))))
        rows[[length(rows) + 1]] <- data.frame(
          libelle = as.character(df[[label_hdr]][[i]]),
          period_end = as.character(pe),
          grain = grain,
          montant = amt,
          user_label = as.character(p$user_label %||% ""),
          stringsAsFactors = FALSE
        )
      }
    }
  } else {
    # Fall back: columns mapped to periode_montant
    for (hdr in names(cmap)) {
      if (!identical(cmap[[hdr]], "periode_montant")) next
      if (!(hdr %in% names(df))) next
      pe_guess <- NA_character_
      parsed_hdr <- fpa_parse_period_one(hdr)
      if (!is.na(parsed_hdr)) {
        pe_guess <- as.character(parsed_hdr)
      } else {
        m <- regmatches(hdr, regexpr("20[0-9]{2}", hdr))
        if (length(m) && nzchar(m)) pe_guess <- paste0(m, "-12-31")
      }
      grain_guess <- if (grepl("^20[0-9]{2}$", gsub("[^0-9]", "", hdr))) "year" else "month"
      for (i in seq_len(nrow(df))) {
        amt <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df[[hdr]][[i]]))))
        rows[[length(rows) + 1]] <- data.frame(
          libelle = as.character(df[[label_hdr]][[i]]),
          period_end = pe_guess,
          grain = grain_guess,
          montant = amt,
          user_label = hdr,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  if (!length(rows)) {
    return(data.frame(
      libelle = character(), period_end = character(), grain = character(),
      montant = numeric(), user_label = character(), stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, rows)
}

#' Map libelle to functional_label and aggregate.
fpa_map_amounts <- function(long_df, line_map) {
  if (!nrow(long_df)) {
    return(data.frame(
      functional_label = character(), period_end = character(), grain = character(),
      montant = numeric(), stringsAsFactors = FALSE
    ))
  }
  fl <- fpa_lookup_lines(long_df$libelle, line_map)
  long_df$functional_label <- ifelse(is.na(fl) | !nzchar(fl), NA_character_, as.character(fl))
  long_df <- long_df[!is.na(long_df$functional_label), , drop = FALSE]
  if (!nrow(long_df)) {
    return(data.frame(
      functional_label = character(), period_end = character(), grain = character(),
      montant = numeric(), stringsAsFactors = FALSE
    ))
  }
  # A subtotal is a control total. It must not be added on top of the lines it already contains.
  long_df <- fpa_pnl_align_net_sign(long_df)
  flipped <- isTRUE(attr(long_df, "fpa_sign_flipped"))
  is_control <- long_df$functional_label %in% c("SUBTOTAL", "SECTION", "IGNORE")
  controls <- long_df[is_control, c("libelle", "functional_label", "period_end", "montant"), drop = FALSE]
  long_df <- long_df[!is_control, , drop = FALSE]
  if (!nrow(long_df)) {
    empty <- data.frame(
      functional_label = character(), period_end = character(), grain = character(),
      montant = numeric(), stringsAsFactors = FALSE
    )
    attr(empty, "fpa_controls") <- controls
    return(empty)
  }
  agg <- aggregate(
    montant ~ functional_label + period_end + grain,
    data = long_df,
    FUN = function(x) sum(x, na.rm = TRUE)
  )
  attr(agg, "fpa_controls") <- controls
  if (flipped) attr(agg, "fpa_sign_flipped") <- TRUE
  agg
}

#' Fold a header for annual-P&L / amount detection.
fpa_fold_header <- function(x) {
  fpa_fold_label(x)
}

#' TRUE when a header is an amount column (Montant, Montant N, Amount).
fpa_header_is_amount <- function(nm) {
  f <- fpa_fold_header(nm)
  grepl("montant|amount|valeur", f) && !grepl("explication|commentaire|note", f)
}

#' TRUE when the raw table looks like a French annual P&L (one row per account,
#' years as amount columns), not a month-by-month long file.
fpa_looks_like_liasse <- function(df, src = NULL) {
  nms <- names(df)
  if (!length(nms)) return(FALSE)
  folds <- vapply(nms, fpa_fold_header, character(1), USE.NAMES = FALSE)
  has_label <- any(grepl("poste|libelle|intitule|compte", folds))
  has_month_col <- any(
    folds %in% c("periode", "period", "mois", "date") |
      grepl("^mois | mois$|^periode |^period ", folds)
  )
  amount_n <- sum(vapply(nms, fpa_header_is_amount, logical(1)))
  yearish <- any(grepl("montant n| n 1|n 1|20[0-9]{2}", folds))
  amount_as_periode <- FALSE
  cmap <- if (!is.null(src)) src$column_map else NULL
  if (!is.null(cmap) && length(cmap)) {
    for (hdr in names(cmap)) {
      if (identical(as.character(cmap[[hdr]]), "periode") && fpa_header_is_amount(hdr)) {
        amount_as_periode <- TRUE
      }
    }
  }
  if (isTRUE(amount_as_periode) && !has_month_col) return(TRUE)
  if (has_label && !has_month_col && yearish) return(TRUE)
  # Annual P&L / budget with a single Montant column is this shape.
  # Opening BS is the same shape on purpose (snapshot, no month column).
  role <- if (!is.null(src)) as.character(src$file_role %||% "") else ""
  if (!identical(role, "opening_bs") && has_label && !has_month_col && amount_n >= 1L) {
    return(TRUE)
  }
  FALSE
}

fpa_liasse_schema_message <- function() {
  paste0(
    fpa_txt("loc_annual_pnl"),
    fpa_txt("loc_not_month_rows_sp"),
    fpa_txt("loc_assistant_amount_period"),
    "\"Montants d'une periode\" et indiquez la date de fin d'exercice (N, 2026, mois…). ",
    fpa_txt("loc_period_not_always_month"),
    fpa_txt("loc_dont_period_on_amount")
  )
}

#' Schema error copy: annual P&L shape in French, otherwise the missing-column line.
fpa_read_schema_message <- function(df, src, kind = c("montant", "periode")) {
  kind <- match.arg(kind)
  if (isTRUE(fpa_looks_like_liasse(df, src))) {
    return(fpa_liasse_schema_message())
  }
  if (identical(kind, "periode")) {
    return("Colonnes attendues manquantes (libelle, periode, montant).")
  }
  "Colonnes attendues manquantes (libelle, montant)."
}

#' Detect dominant grain from a mapped amount table.
fpa_detect_grain <- function(mapped) {
  if (!nrow(mapped)) return("unknown")
  g <- unique(mapped$grain)
  g <- g[!is.na(g) & nzchar(g)]
  if ("snapshot" %in% g) return("snapshot")
  if ("month" %in% g) return("month")
  if ("year" %in% g) return("year")
  # Infer from period_end spacing (skip non-dates)
  raw <- as.character(mapped$period_end)
  ok <- grepl("^\\d{4}-\\d{2}-\\d{2}$", raw)
  pe <- as.Date(raw[ok])
  pe <- sort(unique(pe[!is.na(pe)]))
  if (length(pe) >= 2) {
    gaps <- as.numeric(diff(pe))
    if (median(gaps, na.rm = TRUE) <= 40) return("month")
  }
  if (length(pe) >= 1) return("year")
  "unknown"
}

# Mapped reads reused within one start until the source content, periods, column map, line map or amount scale changes.
.fpa_mapped_read_mem <- new.env(parent = emptyenv())
.fpa_mapped_read_stats <- new.env(parent = emptyenv())
.fpa_mapped_read_stats$hits <- 0L
.fpa_mapped_read_stats$misses <- 0L

fpa_mapped_read_reset <- function() {
  rm(list = ls(envir = .fpa_mapped_read_mem), envir = .fpa_mapped_read_mem)
  .fpa_mapped_read_stats$hits <- 0L
  .fpa_mapped_read_stats$misses <- 0L
  invisible(NULL)
}

fpa_mapped_read_key <- function(config, role, paths) {
  src <- fpa_source_for_role(config, role)
  path <- as.character(fpa_resolve_path(config, role, paths) %||% "")
  stamp <- if (nzchar(path) && file.exists(path)) {
    info <- suppressWarnings(file.info(path, extra_cols = FALSE))
    paste(
      normalizePath(path, winslash = "/", mustWork = FALSE),
      sprintf("%.0f", info$size[[1]]),
      unname(tools::md5sum(path)),
      sep = "|"
    )
  } else {
    paste(path, "missing", sep = "|")
  }
  cmap <- src$column_map %||% list()
  cmap_txt <- if (length(cmap)) {
    paste(names(cmap), vapply(cmap, function(v) paste(as.character(v), collapse = ","), character(1)), sep = "=", collapse = ";")
  } else {
    ""
  }
  kind <- if (identical(role, "opening_bs")) "bs" else if (identical(role, "budget")) "budget" else "pnl"
  line_map <- tryCatch(fpa_line_map(config, kind), error = function(e) list())
  map_txt <- if (length(line_map)) {
    paste(names(line_map), vapply(line_map, function(v) paste(as.character(v), collapse = ","), character(1)), sep = "=", collapse = ";")
  } else {
    ""
  }
  scale <- tryCatch(fpa_source_amount_scale(src), error = function(e) NA_real_)
  periods <- src$periods %||% list()
  per_txt <- if (length(periods)) {
    paste(vapply(periods, function(p) {
      paste(
        as.character(p$header %||% ""),
        as.character(p$period_end %||% ""),
        as.character(p$grain %||% ""),
        as.character(p$user_label %||% ""),
        sep = ":"
      )
    }, character(1)), collapse = ";")
  } else {
    ""
  }
  paste(
    as.character(role %||% ""),
    stamp,
    as.character(src$file_layout %||% ""),
    cmap_txt,
    map_txt,
    as.character(scale),
    per_txt,
    sep = "||"
  )
}

#' Read one financial source (pnl_actuals, opening_bs, budget) into mapped long form.
#' The mapped result is reused in this process while the file fingerprint is unchanged.
fpa_read_financial_source <- function(config, role, paths = fpa_paths(config)) {
  key <- tryCatch(fpa_mapped_read_key(config, role, paths), error = function(e) "")
  if (nzchar(key) && exists(key, envir = .fpa_mapped_read_mem, inherits = FALSE)) {
    .fpa_mapped_read_stats$hits <- .fpa_mapped_read_stats$hits + 1L
    return(get(key, envir = .fpa_mapped_read_mem, inherits = FALSE))
  }
  .fpa_mapped_read_stats$misses <- .fpa_mapped_read_stats$misses + 1L
  out <- fpa_read_financial_source_compute(config, role, paths)
  if (nzchar(key) && is.list(out) && isTRUE(out$ok)) {
    cached <- out
    cached$raw <- NULL
    if (length(ls(envir = .fpa_mapped_read_mem)) >= 12L) fpa_mapped_read_reset()
    assign(key, cached, envir = .fpa_mapped_read_mem)
  }
  out
}

fpa_read_financial_source_compute <- function(config, role, paths = fpa_paths(config)) {
  src <- fpa_source_for_role(config, role)
  path <- fpa_resolve_path(config, role, paths)
  wanted <- names(src$column_map %||% list())
  sheet_name <- ""
  sheet_cols <- character()
  sheet_rows <- 0L
  picked <- FALSE
  if (nzchar(path %||% "") && file.exists(path) &&
      identical(fpa_sniff_kind(path), "excel") && length(wanted)) {
    choice <- fpa_excel_sheet_choice(path, wanted)
    if (!isTRUE(choice$ok)) {
      return(list(
        role = role, path = path, ok = FALSE, error = "sheet",
        message = choice$message, mapped = NULL, grain = "unknown", raw = NULL
      ))
    }
    df <- choice$data
    sheet_name <- choice$sheet
    sheet_cols <- choice$columns
    sheet_rows <- choice$rows
    picked <- TRUE
  } else {
    res <- fpa_read_raw_file(path)
    if (!is.null(res$error)) {
      return(list(
        role = role,
        path = path,
        ok = FALSE,
        error = res$error,
        message = res$message %||% NULL,
        mapped = NULL,
        grain = "unknown",
        raw = NULL
      ))
    }
    df <- res$data
    sheet_cols <- if (is.data.frame(df)) names(df) else character()
    sheet_rows <- if (is.data.frame(df)) nrow(df) else 0L
  }
  if (!picked && length(wanted) && identical(fpa_sniff_kind(path), "excel")) {
    have <- vapply(names(df), fpa_header_one, character(1))
    need <- unique(vapply(wanted, fpa_header_one, character(1)))
    need <- need[nzchar(need)]
    names(df) <- make.unique(have, sep = " ")
    if (length(need) && !all(need %in% names(df))) {
      aligned <- fpa_excel_declared_frame(path, wanted)
      if (!is.null(aligned)) df <- aligned
    }
  }
  layout <- if (!is.null(src)) as.character(src$file_layout %||% "long") else "long"
  line_map <- if (role == "opening_bs") {
    fpa_line_map(config, "bs")
  } else if (role == "budget") {
    fpa_line_map(config, "budget")
  } else {
    fpa_line_map(config, "pnl")
  }

  if (identical(layout, "wide") || any(unlist(src$column_map) == "periode_montant", na.rm = TRUE)) {
    long_df <- tryCatch(
      fpa_pivot_wide(df, src %||% list()),
      error = function(e) e
    )
    if (inherits(long_df, "error")) {
      return(list(
        role = role, path = path, ok = FALSE, error = "schema",
        message = conditionMessage(long_df),
        mapped = NULL, grain = "unknown", raw = df
      ))
    }
  } else {
    df2 <- fpa_apply_long_map(df, src$column_map %||% list())
    # Expect libelle + periode/montant or period_end
    if (!("libelle" %in% names(df2))) {
      # try first text column
      for (c in names(df2)) {
        if (is.character(df2[[c]]) || is.factor(df2[[c]])) {
          names(df2)[names(df2) == c] <- "libelle"
          break
        }
      }
    }
    pe_col <- NULL
    for (c in c("period_end", "periode", "period", "mois")) {
      if (c %in% names(df2)) {
        pe_col <- c
        break
      }
    }
    amt_col <- NULL
    for (c in c("montant", "amount", "valeur")) {
      if (c %in% names(df2)) {
        amt_col <- c
        break
      }
    }
    if (is.null(amt_col) || !("libelle" %in% names(df2))) {
      return(list(
        role = role, path = path, ok = FALSE, error = "schema",
        message = fpa_read_schema_message(df, src, "montant"),
        mapped = NULL, grain = "unknown", raw = df
      ))
    }
    # Opening BS snapshot: no period column is OK
    if (is.null(pe_col) && identical(role, "opening_bs")) {
      long_df <- data.frame(
        libelle = as.character(df2$libelle),
        period_end = "opening",
        grain = "snapshot",
        montant = suppressWarnings(as.numeric(gsub(",", ".", as.character(df2[[amt_col]])))),
        user_label = "",
        stringsAsFactors = FALSE
      )
    } else if (is.null(pe_col)) {
      return(list(
        role = role, path = path, ok = FALSE, error = "schema",
        message = fpa_read_schema_message(df, src, "periode"),
        mapped = NULL, grain = "unknown", raw = df
      ))
    } else {
      pe <- fpa_parse_period(df2[[pe_col]])
      long_df <- data.frame(
        libelle = as.character(df2$libelle),
        period_end = as.character(pe),
        grain = "month",
        montant = suppressWarnings(as.numeric(gsub(",", ".", as.character(df2[[amt_col]])))),
        user_label = "",
        stringsAsFactors = FALSE
      )
      if (role == "opening_bs" && all(is.na(pe) | !nzchar(as.character(pe)))) {
        long_df$period_end <- "opening"
        long_df$grain <- "snapshot"
      }
    }
  }

  scale <- fpa_source_amount_scale(src)
  if (is.finite(scale) && scale != 1 && !is.null(long_df) && "montant" %in% names(long_df)) {
    long_df$montant <- suppressWarnings(as.numeric(long_df$montant)) * scale
  }
  mapped <- fpa_map_amounts(long_df, line_map)
  grain <- fpa_detect_grain(mapped)
  list(
    role = role,
    path = path,
    ok = TRUE,
    error = NULL,
    message = NULL,
    mapped = mapped,
    grain = grain,
    raw = df,
    long = long_df,
    sheet = sheet_name,
    columns = sheet_cols,
    rows = sheet_rows
  )
}

#' Read all core financial roles present in paths.
fpa_read_all_financial <- function(config, paths = fpa_paths(config)) {
  roles <- c("pnl_actuals", "opening_bs", "budget")
  monthly <- as.character(config$paths$pnl_monthly %||% "")
  if (nzchar(monthly)) roles <- c(roles, "pnl_monthly")
  out <- list()
  for (r in roles) {
    if (is.null(config$paths[[r]]) || !nzchar(as.character(config$paths[[r]]))) next
    out[[r]] <- fpa_read_financial_source(config, r, paths)
  }
  out
}

#' Stop text when a workbook has no sheet for the declared columns. NULL when every read is usable.
fpa_sheet_block <- function(reads) {
  if (is.null(reads) || !length(reads)) return(NULL)
  msgs <- character()
  for (r in reads) {
    if (is.list(r) && identical(r$error, "sheet") && nzchar(as.character(r$message %||% ""))) {
      msgs <- c(msgs, as.character(r$message))
    }
  }
  if (!length(msgs)) return(NULL)
  paste(unique(msgs), collapse = "\n")
}

#' Sheet, columns and row count for each financial file, before the statements are built.
fpa_source_sheet_report <- function(config, paths = fpa_paths(config)) {
  roles <- c("pnl_actuals", "opening_bs", "budget")
  items <- list()
  messages <- character()
  ok <- TRUE
  for (role in roles) {
    src <- fpa_source_for_role(config, role)
    if (is.null(src)) next
    path <- tryCatch(fpa_resolve_path(config, role, paths), error = function(e) NA_character_)
    if (length(path) != 1L || is.na(path) || !nzchar(path) || !file.exists(path)) next
    wanted <- names(src$column_map %||% list())
    if (identical(fpa_sniff_kind(path), "excel")) {
      choice <- fpa_excel_sheet_choice(path, wanted)
      if (!isTRUE(choice$ok)) {
        ok <- FALSE
        if (nzchar(choice$message %||% "")) messages <- c(messages, choice$message)
      }
      items[[length(items) + 1L]] <- list(
        role = role, path = path, kind = "excel",
        sheet = choice$sheet %||% "", columns = choice$columns %||% character(),
        rows = as.integer(choice$rows %||% 0L), ok = isTRUE(choice$ok),
        message = choice$message %||% ""
      )
    }
  }
  list(ok = ok, items = items, message = paste(unique(messages), collapse = " "))
}
