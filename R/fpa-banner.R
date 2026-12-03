# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-banner.R — One headline template per module, with a labelled add-on.
# LAST CHANGE: 2026-12-01

#' Year-month plus a number of months. Month 1 of a hire is the start month.
fpa_banner_month_add <- function(ym, add) {
  p <- as.integer(strsplit(as.character(ym), "-", fixed = TRUE)[[1]])
  y <- p[[1]]
  mo <- p[[2]] - 1L + as.integer(add)
  y <- y + mo %/% 12L
  mo <- mo %% 12L
  sprintf("%04d-%02d", y, mo + 1L)
}

fpa_banner_today_ym <- function(now = Sys.time()) {
  lt <- as.POSIXlt(as.POSIXct(now), tz = "Europe/Paris")
  sprintf("%04d-%02d", lt$year + 1900L, lt$mon + 1L)
}

#' « mois N · février 2027 » / “month N · February 2027”.
#' from_start: month 1 is the anchor (hiring). Otherwise month N is N months after the anchor (runway).
fpa_banner_when <- function(anchor, month, from_start = FALSE) {
  anchor <- as.character(anchor %||% "")
  if (!grepl("^[0-9]{4}-[0-9]{2}$", anchor)) anchor <- fpa_banner_today_ym()
  n <- as.integer(month)
  ym <- fpa_banner_month_add(anchor, if (isTRUE(from_start)) n - 1L else n)
  p <- as.integer(strsplit(ym, "-", fixed = TRUE)[[1]])
  fpa_screen("banner_slot_month", n, fpa_screen(paste0("month_", p[[2]])), p[[1]])
}

#' Headline, subline and optional add-on. The headline template does not change
#' when the inputs change. Numbers fill slots. Euro amounts are whole euros.
fpa_banner <- function(module, res) {
  empty <- list(headline = "", subline = "", addon = "", tone = "", template = "")
  if (is.null(res)) return(empty)
  if (identical(module, "embauche")) {
    slot <- if (is.null(res$payback)) {
      fpa_screen("banner_hire_slot_never")
    } else {
      fpa_banner_when(res$start_ym, res$payback, from_start = TRUE)
    }
    addon <- ""
    tone <- if (is.null(res$payback)) "neg" else "pos"
    if (isTRUE(res$kind_unset)) addon <- fpa_screen("banner_hire_note_kind")
    else if (isTRUE(res$kind_other)) addon <- fpa_screen("banner_hire_note_other")
    lang <- fpa_lang_current()
    if (!nzchar(addon) && is.null(res$payback)) {
      addon <- if (is.finite(res$end_balance %||% NA_real_)) {
        fpa_screen("emw_noteGap", fpa_treso_format_money(res$end_balance, lang))
      } else {
        fpa_screen("banner_hire_note_never")
      }
    }
    return(list(
      headline = fpa_screen("hire_main", slot),
      subline = fpa_screen("hire_sub", fpa_treso_format_money(res$annual_cost, lang), fpa_treso_format_money(res$monthly_cost, lang)),
      addon = addon, tone = tone, template = "hire_main"
    ))
  }
  if (identical(module, "equipement")) {
    slot <- if (is.null(res$cross)) {
      fpa_screen("banner_hire_slot_never")
    } else {
      fpa_banner_when(res$start_ym, res$cross, from_start = TRUE)
    }
    cash_slot <- if (is.null(res$cash_cross)) {
      fpa_screen("banner_hire_slot_never")
    } else {
      fpa_banner_when(res$start_ym, res$cash_cross, from_start = TRUE)
    }
    lang <- fpa_lang_current()
    if (isTRUE(res$no_benefit)) {
      addon <- if (isTRUE(res$loan > 0) && isTRUE(as.integer(res$n) >= 2L)) {
        fpa_screen("equip_note_cost", fpa_treso_format_money(res$first_out, lang), fpa_treso_format_money(res$instalment, lang))
      } else {
        fpa_screen("equip_note_cost_once", fpa_treso_format_money(res$first_out, lang))
      }
    } else {
      addon <- fpa_screen("equip_cash", cash_slot)
      if (!is.null(res$cross) && isTRUE(res$cross > 24L)) addon <- paste(addon, fpa_screen("equip_long"))
      if (is.null(res$cross)) addon <- paste(addon, fpa_screen("equip_horizon", res$H))
    }
    return(list(
      headline = fpa_screen("equip_main", slot),
      subline = fpa_screen("equip_sub", fpa_treso_format_money(res$instalment, lang), res$n, fpa_treso_format_money(res$down, lang)),
      addon = addon,
      tone = if (is.null(res$cross)) "neg" else "pos",
      template = "equip_main"
    ))
  }
  if (identical(module, "copper")) {
    lang <- fpa_lang_current()
    gap <- fpa_copper_point_text(res$m2 - res$m1, lang)
    lift_line <- if (isTRUE(res$lift < 0)) {
      fpa_screen("copper_lift_down", fpa_copper_format_pct(res$lift, lang))
    } else {
      fpa_screen("copper_lift_up", fpa_copper_format_pct(abs(res$lift), lang))
    }
    sub <- paste(
      fpa_screen("copper_month", fpa_treso_format_money(res$dMonth, lang)),
      fpa_screen("copper_margin", fpa_copper_format_pct(res$m1, lang), fpa_copper_format_pct(res$m2, lang), gap),
      lift_line,
      sep = "\n"
    )
    addon <- if (isTRUE(res$d_price_pct == 0)) fpa_screen("copper_zero") else ""
    tone <- if (isTRUE(res$dEbitda < 0)) "neg" else "pos"
    return(list(
      headline = fpa_screen("copper_main", fpa_treso_format_money(res$dEbitda, lang)),
      subline = sub,
      addon = addon,
      tone = tone,
      template = "copper_main"
    ))
  }
  if (!identical(module, "runway")) return(empty)
  sub_slot <- if (isTRUE(res$already)) {
    "0"
  } else if (isTRUE(res$never) || is.null(res$month)) {
    "\u2014"
  } else {
    as.character(res$month)
  }
  slot <- if (isTRUE(res$already)) {
    fpa_screen("banner_runway_slot_already")
  } else if (isTRUE(res$never) || is.null(res$month)) {
    fpa_screen("banner_runway_slot_never")
  } else {
    fpa_banner_when(res$as_of, res$month)
  }
  cash <- if (isTRUE(res$never) || is.null(res$cash_at_month)) res$start else res$cash_at_month
  lang <- fpa_lang_current()
  addon <- ""
  tone <- "neg"
  if (isTRUE(res$already)) {
    addon <- fpa_screen("banner_note_already")
  } else if (isTRUE(res$never)) {
    addon <- fpa_screen("banner_note_never", fpa_treso_format_money(res$flow, lang, signed = TRUE))
    tone <- "pos"
  } else {
    cap <- suppressWarnings(as.numeric(res$axis_cap %||% NA_real_))
    x_max <- if (is.finite(cap)) cap else fpa_treso_chart_geom(res)$x_max
    if (isTRUE(res$month > x_max)) addon <- fpa_screen("banner_note_past")
  }
  list(
    headline = fpa_screen("runway_main", slot),
    subline = fpa_screen("runway_sub", sub_slot, fpa_treso_format_money(cash, lang), fpa_treso_format_money(res$floor, lang)),
    addon = addon,
    tone = tone,
    template = "runway_main"
  )
}
