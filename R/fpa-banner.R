# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-banner.R — One headline template per module, with a labelled add-on.
# LAST CHANGE: 2026-12-01

#' Headline, subline and optional add-on. The headline template does not change
#' when the inputs change. Numbers fill slots. Euro amounts are whole euros.
fpa_banner <- function(module, res) {
  empty <- list(headline = "", subline = "", addon = "", tone = "", template = "")
  if (is.null(res)) return(empty)
  if (identical(module, "embauche")) {
    slot <- if (is.null(res$payback)) fpa_screen("banner_hire_slot_never") else as.character(res$payback)
    addon <- ""
    tone <- if (is.null(res$payback)) "neg" else "pos"
    if (isTRUE(res$kind_unset)) addon <- fpa_screen("banner_hire_note_kind")
    else if (is.null(res$payback)) addon <- fpa_screen("banner_hire_note_never")
    lang <- fpa_lang_current()
    return(list(
      headline = fpa_screen("hire_main", slot),
      subline = fpa_screen("hire_sub", fpa_treso_format_money(res$annual_cost, lang), fpa_treso_format_money(res$monthly_cost, lang)),
      addon = addon, tone = tone, template = "hire_main"
    ))
  }
  if (!identical(module, "runway")) return(empty)
  slot <- if (isTRUE(res$already)) {
    "0"
  } else if (isTRUE(res$never) || is.null(res$month)) {
    fpa_screen("banner_runway_slot_never")
  } else {
    as.character(res$month)
  }
  cash <- if (isTRUE(res$never) || is.null(res$cash_at_month)) res$start else res$cash_at_month
  lang <- fpa_lang_current()
  addon <- ""
  tone <- "neg"
  if (isTRUE(res$already)) {
    addon <- fpa_screen("banner_note_already")
  } else if (isTRUE(res$never)) {
    addon <- fpa_screen("banner_note_never")
    tone <- "pos"
  } else {
    g <- fpa_treso_chart_geom(res)
    if (isTRUE(res$month > g$x_max)) addon <- fpa_screen("banner_note_past")
  }
  list(
    headline = fpa_screen("runway_main", slot),
    subline = fpa_screen("runway_sub", slot, fpa_treso_format_money(cash, lang), fpa_treso_format_money(res$floor, lang)),
    addon = addon,
    tone = tone,
    template = "runway_main"
  )
}
