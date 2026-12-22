# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-variance.R — Actual versus phased budget, with an explicit residual.
# LAST CHANGE: 2026-09-23
# A decomposition is only filled when a mechanism can name the pieces.
# Whatever is left stays in unexplained. It is never folded into a driver.
# Sign convention (Wattig): unfavourable gaps are negative — revenue shortfall
# and expense overrun both hurt the result, so both write as negative here.

fpa_variance_empty <- function() {
  data.frame(
    periode = character(), line_id = character(),
    actual = numeric(), budget = numeric(),
    variance = numeric(), variance_pct = numeric(),
    price = numeric(), volume = numeric(), mix = numeric(),
    rate = numeric(), headcount = numeric(),
    unexplained = numeric(), status = character(),
    stringsAsFactors = FALSE
  )
}

#' Join monthly actuals to the phased budget on period and line.
#' @param volumes optional volumes$data with periode and driver columns.
#' @param status optional period status (periode, status). Each row then says
#'   whether its "actual" side is a closed month or the forecast on file.
fpa_variance_build <- function(pnl, budget, volumes = NULL, config = NULL, status = NULL) {
  if (is.null(pnl) || !nrow(pnl) || is.null(budget) || !nrow(budget)) {
    return(fpa_variance_empty())
  }
  lines <- intersect(unique(as.character(budget$functional_label)), names(pnl))
  # Plain vectors, one entry per budget cell, then one data frame at the end.
  v_per <- character(0)
  v_line <- character(0)
  v_act <- numeric(0)
  v_bud <- numeric(0)
  pnl_per <- as.character(pnl$periode)
  for (line in lines) {
    b <- budget[as.character(budget$functional_label) == line, , drop = FALSE]
    b_per <- as.character(b$periode)
    keep <- nzchar(b_per) & b_per %in% pnl_per
    if (!any(keep)) next
    col <- pnl[[line]]
    v_per <- c(v_per, b_per[keep])
    v_line <- c(v_line, rep(line, sum(keep)))
    v_act <- c(v_act, as.numeric(col[match(b_per[keep], pnl_per)]))
    v_bud <- c(v_bud, as.numeric(b$montant[keep]))
  }
  if (!is.null(volumes) && nrow(volumes) && "periode" %in% names(volumes) && "REV" %in% names(pnl)) {
    have <- v_per[v_line == "REV"]
    for (i in seq_len(nrow(volumes))) {
      p <- as.character(volumes$periode[[i]])
      legs <- fpa_variance_rev_legs(volumes[i, , drop = FALSE])
      if (is.null(legs)) next
      q0 <- legs[[3]]
      p0 <- legs[[4]]
      if (!nzchar(p) || !(p %in% pnl_per) || p %in% have) next
      if (!is.finite(q0) || !is.finite(p0)) next
      v_per <- c(v_per, p)
      v_line <- c(v_line, "REV")
      v_act <- c(v_act, as.numeric(pnl$REV[pnl_per == p][[1]]))
      v_bud <- c(v_bud, q0 * p0)
    }
  }
  if (!length(v_per)) return(fpa_variance_empty())
  v_var <- v_act - v_bud
  v_pct <- ifelse(is.finite(v_bud) & abs(v_bud) > 1e-9, v_var / v_bud, NA_real_)
  na <- rep(NA_real_, length(v_per))
  out <- data.frame(
    periode = v_per, line_id = v_line, actual = v_act, budget = v_bud,
    variance = v_var, variance_pct = v_pct,
    price = na, volume = na, mix = na,
    rate = na, headcount = na,
    unexplained = v_var,
    stringsAsFactors = FALSE
  )
  out <- fpa_variance_decompose(out, volumes, config)
  fpa_variance_tag_status(out, status)
}

#' "actual" or "forecast" on every variance row. Without a status file the
#' column stays "actual", which is what the table always assumed.
fpa_variance_tag_status <- function(var_df, status = NULL) {
  if (is.null(var_df)) return(var_df)
  var_df$status <- rep("actual", nrow(var_df))
  if (!nrow(var_df) || is.null(status) || !nrow(status) ||
      !all(c("periode", "status") %in% names(status))) {
    return(var_df)
  }
  fc <- as.character(status$periode[as.character(status$status) == "forecast"])
  var_df$status[as.character(var_df$periode) %in% fc] <- "forecast"
  var_df
}

#' TRUE when this volumes row carries a complete hotel nights-and-rate split.
fpa_variance_rev_hotel <- function(sl) {
  if (is.null(sl) || !nrow(sl)) return(FALSE)
  need <- c("nuitees_vendues", "tarif", "nuitees_budget", "tarif_budget")
  if (!all(need %in% names(sl))) return(FALSE)
  hotel <- vapply(need, function(col) {
    suppressWarnings(as.numeric(sl[[col]][[1]]))
  }, numeric(1))
  all(is.finite(hotel))
}

#' Quantity and price for one revenue month. Hotel nights win when they are
#' complete. Otherwise quantity times price, and tarif when prix is absent.
fpa_variance_rev_legs <- function(sl) {
  if (is.null(sl) || !nrow(sl)) return(NULL)
  num <- function(col) {
    if (!col %in% names(sl)) return(NA_real_)
    suppressWarnings(as.numeric(sl[[col]][[1]]))
  }
  if (all(c("nuitees_vendues", "tarif", "nuitees_budget", "tarif_budget") %in% names(sl))) {
    hotel <- c(num("nuitees_vendues"), num("tarif"), num("nuitees_budget"), num("tarif_budget"))
    if (all(is.finite(hotel))) return(hotel)
  }
  if (!all(c("quantite", "quantite_budget") %in% names(sl))) return(NULL)
  p1 <- num("prix")
  if (!is.finite(p1)) p1 <- num("tarif")
  p0 <- num("prix_budget")
  if (!is.finite(p0)) p0 <- num("tarif_budget")
  legs <- c(num("quantite"), p1, num("quantite_budget"), p0)
  if (all(is.finite(legs))) legs else NULL
}

#' Price, volume and mix only for revenue when the mechanism is on and both
#' the actual and the budget carry a quantity and a price. Otherwise the
#' whole gap stays unexplained.
fpa_variance_decompose <- function(var_df, volumes, config) {
  if (is.null(var_df) || !nrow(var_df) || is.null(config)) return(var_df)
  if (!fpa_mechanism_on(config, "capacity_x_util_x_rate") &&
      !fpa_mechanism_on(config, "qty_x_price") &&
      !fpa_mechanism_on(config, "headcount_x_cost")) {
    return(var_df)
  }
  if (is.null(volumes) || !nrow(volumes) || !("periode" %in% names(volumes))) return(var_df)
  volumes$periode <- as.character(volumes$periode)
  for (i in seq_len(nrow(var_df))) {
    if (!identical(var_df$line_id[[i]], "REV")) next
    p <- var_df$periode[[i]]
    sl <- volumes[volumes$periode == p, , drop = FALSE]
    if (!nrow(sl)) next
    legs <- fpa_variance_rev_legs(sl)
    if (!is.null(legs)) {
      q1 <- legs[[1]]
      p1 <- legs[[2]]
      q0 <- legs[[3]]
      p0 <- legs[[4]]
      price <- q0 * (p1 - p0)
      volume <- p0 * (q1 - q0)
      mix <- (q1 - q0) * (p1 - p0)
      var_df$price[[i]] <- price
      var_df$volume[[i]] <- volume
      var_df$mix[[i]] <- mix
      var_df$unexplained[[i]] <- var_df$variance[[i]] - price - volume - mix
    }
  }
  if (fpa_mechanism_on(config, "headcount_x_cost")) {
    for (i in seq_len(nrow(var_df))) {
      if (!identical(var_df$line_id[[i]], "PAYROLL")) next
      p <- var_df$periode[[i]]
      sl <- volumes[volumes$periode == p, , drop = FALSE]
      if (!nrow(sl)) next
      need <- c("effectif", "cout_moyen", "effectif_budget", "cout_moyen_budget")
      if (!all(need %in% names(sl))) next
      h1 <- as.numeric(sl$effectif[[1]])
      r1 <- as.numeric(sl$cout_moyen[[1]])
      h0 <- as.numeric(sl$effectif_budget[[1]])
      r0 <- as.numeric(sl$cout_moyen_budget[[1]])
      if (!all(is.finite(c(h1, r1, h0, r0)))) next
      rate <- h0 * (r1 - r0)
      head <- r0 * (h1 - h0)
      var_df$rate[[i]] <- rate
      var_df$headcount[[i]] <- head
      var_df$unexplained[[i]] <- var_df$variance[[i]] - rate - head
    }
  }
  var_df
}

#' Doctrine-signed gap: unfavourable (hurts OI) is negative for every line.
fpa_variance_signed <- function(line_id, variance) {
  v <- suppressWarnings(as.numeric(variance))
  s <- fpa_pnl_ni_sign(as.character(line_id %||% ""))
  if (!is.finite(v) || !is.finite(s) || s == 0) return(v)
  v * s
}

#' Absolute path of one configured book file, or empty.
fpa_variance_book_path <- function(config, paths, role) {
  raw <- ""
  if (!is.null(config) && !is.null(config$paths)) raw <- as.character(config$paths[[role]] %||% "")
  if (length(raw) == 1L && nzchar(raw) && file.exists(raw)) {
    return(normalizePath(raw, winslash = "/", mustWork = FALSE))
  }
  if (exists("fpa_resolve_path", mode = "function")) {
    hit <- tryCatch(fpa_resolve_path(config, role, paths), error = function(e) NA_character_)
    if (length(hit) == 1L && !is.na(hit) && nzchar(hit) && file.exists(hit)) {
      return(normalizePath(hit, winslash = "/", mustWork = FALSE))
    }
  }
  ""
}

#' Volumes file the variance split actually reads, including extra_files.
fpa_variance_volumes_path <- function(config, paths = NULL) {
  if (is.null(paths) && exists("fpa_paths", mode = "function")) {
    paths <- tryCatch(fpa_paths(config), error = function(e) NULL)
  }
  got <- tryCatch(fpa_read_volumes(config, paths), error = function(e) NULL)
  path <- if (!is.null(got)) as.character(got$path %||% "") else ""
  if (length(path) == 1L && nzchar(path) && !identical(path, "NA") && file.exists(path)) {
    return(normalizePath(path, winslash = "/", mustWork = FALSE))
  }
  ""
}

#' Files that feed one variance cause. Price, volume and mix start from volumes.
#' The other sections start from the monthly P&L and the budget, then volumes when that file is active.
fpa_variance_source_files <- function(config, paths = NULL, cause = "", line = "REV") {
  if (is.null(paths) && exists("fpa_paths", mode = "function")) {
    paths <- tryCatch(fpa_paths(config), error = function(e) NULL)
  }
  cause <- as.character(cause %||% "")
  line <- as.character(line %||% "")
  vol <- fpa_variance_volumes_path(config, paths)
  pnl <- fpa_variance_book_path(config, paths, "pnl_monthly")
  if (!nzchar(pnl)) pnl <- fpa_variance_book_path(config, paths, "pnl_actuals")
  bud <- fpa_variance_book_path(config, paths, "budget")
  rows <- list()
  add <- function(path, role) {
    if (!nzchar(path)) return()
    if (length(rows) && path %in% vapply(rows, function(r) r$path, character(1))) return()
    rows[[length(rows) + 1L]] <<- list(path = path, name = basename(path), role = role)
  }
  if (cause %in% c("price", "volume", "mix")) {
    add(vol, "volumes")
    add(bud, "budget")
    add(pnl, "pnl")
  } else {
    add(pnl, "pnl")
    add(bud, "budget")
    if (line %in% c("REV", "PAYROLL", "")) add(vol, "volumes")
  }
  if (!length(rows)) {
    return(data.frame(path = character(), name = character(), role = character(), stringsAsFactors = FALSE))
  }
  data.frame(
    path = vapply(rows, function(r) r$path, character(1)),
    name = vapply(rows, function(r) r$name, character(1)),
    role = vapply(rows, function(r) r$role, character(1)),
    stringsAsFactors = FALSE
  )
}

fpa_variance_driver_labels <- function() {
  c(
    price = "prix", volume = "volume", mix = "mix",
    rate = "taux", headcount = "effectifs", unexplained = fpa_txt("loc_remains_to_explain")
  )
}

#' Biggest material month for one line, Wattig commentary slots filled from the engine only.
fpa_variance_headline <- function(var_df, line, abs_floor = 1000, reference = "budget") {
  empty <- fpa_txt("var_none")
  if (is.null(var_df) || !nrow(var_df)) return(empty)
  line <- as.character(line %||% "")
  if (!nzchar(line)) return(empty)
  sl <- var_df[as.character(var_df$line_id) == line, , drop = FALSE]
  if (!nrow(sl)) return(empty)
  signed <- vapply(seq_len(nrow(sl)), function(i) {
    fpa_variance_signed(line, sl$variance[[i]])
  }, numeric(1))
  ok <- is.finite(signed) & abs(signed) > abs_floor
  if (!any(ok)) return(empty)
  i <- which(ok)[which.max(abs(signed[ok]))]
  amt <- signed[[i]]
  fav <- if (amt >= 0) fpa_txt("var_fav") else fpa_txt("var_unfav")
  label <- tryCatch(fpa_line_fr(line), error = function(e) line)
  if (!nzchar(label %||% "")) label <- line
  drivers <- fpa_variance_driver_labels()
  parts <- c()
  amounts <- c()
  for (nm in names(drivers)) {
    if (!(nm %in% names(sl))) next
    raw <- suppressWarnings(as.numeric(sl[[nm]][[i]]))
    if (!is.finite(raw) || abs(raw) < 0.5) next
    parts <- c(parts, unname(drivers[[nm]]))
    amounts <- c(amounts, fpa_variance_signed(line, raw))
  }
  if (length(parts) >= 2L) {
    ord <- order(abs(amounts), decreasing = TRUE)
    parts <- parts[ord]
    amounts <- amounts[ord]
    if (amounts[[1]] * amounts[[2]] < 0) {
      fpa_txt(
        "var_headline_driven",
        label, fav, reference, fpa_synthese_eur(amt), sl$periode[[i]],
        parts[[1]], fpa_synthese_eur(amounts[[1]]),
        parts[[2]], fpa_synthese_eur(amounts[[2]])
      )
    } else {
      fpa_txt(
        "var_headline_one",
        label, fav, reference, fpa_synthese_eur(amt), sl$periode[[i]],
        parts[[1]], fpa_synthese_eur(amounts[[1]])
      )
    }
  } else if (length(parts) == 1L) {
    fpa_txt(
      "var_headline_one",
      label, fav, reference, fpa_synthese_eur(amt), sl$periode[[i]],
      parts[[1]], fpa_synthese_eur(amounts[[1]])
    )
  } else {
    fpa_txt(
      "var_headline_plain",
      label, fav, reference, fpa_synthese_eur(amt), sl$periode[[i]]
    )
  }
}

fpa_variance_sign_note <- function() {
  fpa_txt("var_sign")
}

#' Rest of the forecast year versus budget, plus the closed months of that year.
#' The outlook is the forecast already on file. The closed gap is not extended.
fpa_variance_rest_of_year <- function(var_df, line, status = NULL, abs_floor = 1000) {
  if (is.null(var_df) || !nrow(var_df) || !nzchar(as.character(line %||% ""))) {
    return(fpa_txt("var_rest_none"))
  }
  line <- as.character(line)
  sl <- var_df[as.character(var_df$line_id) == line, , drop = FALSE]
  if (!nrow(sl)) return(fpa_txt("var_rest_none"))
  forecast <- character()
  actual <- character()
  if (!is.null(status) && nrow(status) && all(c("periode", "status") %in% names(status))) {
    per <- as.character(status$periode)
    flag <- as.character(status$status)
    forecast <- per[flag == "forecast"]
    actual <- per[flag != "forecast"]
  }
  if (!length(forecast)) return(fpa_txt("var_rest_none"))
  year <- substr(sort(forecast)[[1]], 1L, 4L)
  in_year <- function(periods) periods[substr(periods, 1L, 4L) == year]
  rest_p <- intersect(as.character(sl$periode), in_year(forecast))
  closed_p <- intersect(as.character(sl$periode), in_year(actual))
  if (!length(rest_p)) return(fpa_txt("var_rest_none"))
  signed_sum <- function(periods) {
    rows <- sl[as.character(sl$periode) %in% periods, , drop = FALSE]
    if (!nrow(rows)) return(0)
    sum(vapply(seq_len(nrow(rows)), function(i) {
      fpa_variance_signed(line, rows$variance[[i]])
    }, numeric(1)), na.rm = TRUE)
  }
  rest <- signed_sum(rest_p)
  closed <- signed_sum(closed_p)
  from <- min(rest_p)
  to <- max(rest_p)
  year_gap <- closed + rest
  if (!is.finite(rest) || abs(rest) <= abs_floor) {
    fpa_txt("var_rest_flat", from, to, fpa_synthese_eur(year_gap))
  } else {
    fpa_txt("var_rest_gap", from, to, fpa_synthese_eur(rest), fpa_synthese_eur(year_gap))
  }
}

#' Why line for a KPI card: largest absolute driver on the selected slice, or residual.
fpa_variance_why <- function(var_df, line) {
  if (is.null(var_df) || !nrow(var_df) || !nzchar(as.character(line %||% ""))) {
    return(fpa_txt("var_why_none"))
  }
  sl <- var_df[as.character(var_df$line_id) == as.character(line), , drop = FALSE]
  if (!nrow(sl)) return(fpa_txt("var_why_none"))
  drivers <- fpa_variance_driver_labels()
  tot <- numeric(0)
  labs <- character(0)
  for (nm in names(drivers)) {
    if (!(nm %in% names(sl))) next
    s <- sum(suppressWarnings(as.numeric(sl[[nm]])), na.rm = TRUE)
    if (!is.finite(s) || abs(s) < 0.5) next
    tot <- c(tot, fpa_variance_signed(line, s))
    labs <- c(labs, unname(drivers[[nm]]))
  }
  if (!length(tot)) return(fpa_txt("var_why_none"))
  j <- which.max(abs(tot))
  fpa_txt("var_why", labs[[j]], fpa_synthese_eur(tot[[j]]))
}

fpa_variance_findings <- function(var_df, abs_floor = 1000) {
  findings <- fpa_findings_empty()
  if (is.null(var_df) || !nrow(var_df)) return(findings)
  signed <- vapply(seq_len(nrow(var_df)), function(i) {
    fpa_variance_signed(var_df$line_id[[i]], var_df$variance[[i]])
  }, numeric(1))
  big <- var_df[is.finite(signed) & abs(signed) > abs_floor, , drop = FALSE]
  signed <- signed[is.finite(signed) & abs(signed) > abs_floor]
  if (!nrow(big)) return(findings)
  ord <- order(abs(signed), decreasing = TRUE)
  big <- big[ord, , drop = FALSE]
  signed <- signed[ord]
  big <- utils::head(big, 5)
  signed <- utils::head(signed, 5)
  for (i in seq_len(nrow(big))) {
    label <- tryCatch(fpa_line_fr(big$line_id[[i]]), error = function(e) big$line_id[[i]])
    unexp <- fpa_variance_signed(big$line_id[[i]], big$unexplained[[i]])
    findings <- rbind(findings, fpa_finding(
      "variance", "info",
      fpa_txt(
        "var_finding",
        label, big$periode[[i]],
        fpa_synthese_eur(signed[[i]]),
        fpa_synthese_eur(unexp)
      )
    ))
  }
  findings
}
