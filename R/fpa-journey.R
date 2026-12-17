# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Home journey. Tiles open the existing tabs. A status appears only when the
# engine has one. A step turns green only when every status it owns is clear.

fpa_journey_month <- function(periode) {
  periode <- as.character(periode %||% "")
  if (length(periode) != 1L || !grepl("^[0-9]{4}-[0-9]{2}", periode)) return("")
  m <- as.integer(substr(periode, 6, 7))
  names <- c(
    "janvier", "février", "mars", "avril", "mai", "juin",
    "juillet", "août", "septembre", "octobre", "novembre", "décembre"
  )
  if (!is.finite(m) || m < 1L || m > 12L) return("")
  names[[m]]
}

fpa_journey_page <- function(status = list()) {
  num <- function(id) {
    v <- status[[id]]
    if (is.null(v) || !length(v)) return(NA_real_)
    v <- suppressWarnings(as.numeric(v)[[1]])
    if (length(v) != 1L || !is.finite(v)) NA_real_ else v
  }
  line <- function(id, key) {
    n <- num(id)
    if (!is.finite(n) || n < 1) return(NULL)
    shiny::tags$span(class = "fpa-j-status", fpa_screen(key, as.integer(n)))
  }
  close <- as.character(status$close %||% "")
  if (length(close) != 1L || is.na(close)) close <- ""
  status$close_open <- if (nzchar(close)) 1 else 0
  close_line <- if (nzchar(close)) shiny::tags$span(class = "fpa-j-status", fpa_screen("journey_close", close)) else NULL
  ready <- isTRUE(status$ready)
  clear <- function(ids) {
    if (!ready) return(FALSE)
    vals <- vapply(ids, num, numeric(1))
    all(is.finite(vals) & vals == 0)
  }
  icon <- function(id) {
    mark <- c(
      map = '<rect x="2" y="3" width="12" height="10" rx="1" fill="none" stroke="currentColor" stroke-width="1.3"/><path d="M2 7h12M6 3v10M10 3v10" stroke="currentColor" stroke-width="1"/>',
      drv = '<circle cx="4" cy="12" r="2" fill="currentColor"/><circle cx="12" cy="4" r="2" fill="currentColor"/><path d="M6 11 L10 5" stroke="currentColor" stroke-width="1.3"/>',
      sum = '<path d="M3 13 V3 h4 M3 8 h3 M11 3 v10 M9 5 h4 M9 11 h4" fill="none" stroke="currentColor" stroke-width="1.2"/>',
      pnl = '<rect x="3" y="2" width="10" height="12" rx="1" fill="none" stroke="currentColor" stroke-width="1.3"/><path d="M5 6h6M5 8h6M5 10h4" stroke="currentColor"/>',
      var = '<path d="M3 12 L7 6 L10 9 L13 4" fill="none" stroke="currentColor" stroke-width="1.3"/>',
      cash = '<rect x="2" y="4" width="12" height="8" rx="1" fill="none" stroke="currentColor" stroke-width="1.3"/><circle cx="8" cy="8" r="1.6" fill="currentColor"/>',
      bs = '<path d="M8 2 v12 M3 5 h10 M4 5 v7 M12 5 v7" fill="none" stroke="currentColor" stroke-width="1.2"/>',
      health = '<path d="M8 13 s-5-3-5-6 a2.5 2.5 0 0 1 5-1 a2.5 2.5 0 0 1 5 1 c0 3-5 6-5 6z" fill="none" stroke="currentColor" stroke-width="1.2"/>',
      impact = '<path d="M3 12 L8 3 L13 12 Z" fill="none" stroke="currentColor" stroke-width="1.2"/>',
      anom = '<path d="M8 2 L14 13 H2 Z" fill="none" stroke="currentColor" stroke-width="1.2"/><path d="M8 6 v4 M8 11.5 v.5" stroke="currentColor"/>',
      scn = '<path d="M3 12 V4 M3 12 H13 M5 9 l2-2 2 1 3-4" fill="none" stroke="currentColor" stroke-width="1.2"/>',
      sim = '<circle cx="5" cy="8" r="2" fill="none" stroke="currentColor"/><circle cx="11" cy="8" r="2" fill="none" stroke="currentColor"/><path d="M7 8 h2" stroke="currentColor"/>',
      journal = '<path d="M4 2 h7 l2 2 v10 H4 z" fill="none" stroke="currentColor" stroke-width="1.2"/><path d="M6 7 h5 M6 10 h5" stroke="currentColor"/>',
      close = '<circle cx="8" cy="8" r="5" fill="none" stroke="currentColor" stroke-width="1.2"/><path d="M5.5 8 l2 2 3.5-4" fill="none" stroke="currentColor" stroke-width="1.3"/>',
      report = '<rect x="3" y="2" width="10" height="12" rx="1" fill="none" stroke="currentColor" stroke-width="1.2"/><path d="M5 6 h6 M5 9 h6 M5 12 h4" stroke="currentColor"/>',
      chart = '<path d="M3 13 V3 M3 13 H13 M5 10 v3 M8 7 v6 M11 5 v8" stroke="currentColor" stroke-width="1.2"/>',
      ai = '<circle cx="8" cy="8" r="3" fill="none" stroke="currentColor" stroke-width="1.2"/><path d="M8 2 v2 M8 12 v2 M2 8 h2 M12 8 h2" stroke="currentColor"/>'
    )
    shiny::HTML(sprintf(
      '<svg class="fpa-j-ico" viewBox="0 0 16 16" aria-hidden="true">%s</svg>',
      mark[[id]] %||% ""
    ))
  }
  tile <- function(label, value, status_ui = NULL, ico = "sum") {
    shiny::tags$button(
      type = "button",
      class = "fpa-j-tile",
      onclick = sprintf(
        "var a=document.querySelector('#main_nav a.nav-link[data-value=\"%s\"]'); if(a) a.click();",
        gsub("\"", "", as.character(value))
      ),
      icon(ico),
      shiny::tags$span(class = "fpa-j-tile-name", label),
      status_ui
    )
  }
  step <- function(n, title, tiles, clear_ids = NULL, wide = FALSE, pic = "journey-1-construire.jpg", body = NULL) {
    shiny::tags$section(
      class = paste("fpa-j-step", if (wide) "is-wide", if (!is.null(clear_ids) && clear(clear_ids)) "is-clear"),
      style = sprintf("--j:url('%s')", pic),
      shiny::tags$h3(shiny::tags$span(class = "fpa-j-n", n), title),
      if (is.null(body)) shiny::tags$div(class = "fpa-j-tiles", tiles) else body
    )
  }
  join <- function() {
    shiny::tags$span(
      class = "fpa-j-join",
      shiny::HTML('<svg viewBox="0 0 28 16" aria-hidden="true"><path d="M2 8 H18" stroke="#e0b13a" stroke-width="4" fill="none"/><path d="M14 2 L24 8 L14 14" fill="#e0b13a"/></svg>')
    )
  }
  steps <- shiny::tags$div(
      class = "fpa-j-steps",
      step("1", fpa_screen("journey_s1"), list(
        tile(fpa_screen("journey_map"), "Cartographie", ico = "map"),
        tile(fpa_screen("journey_drivers"), "Drivers", line("drivers", "journey_review"), "drv")
      ), "drivers", pic = "journey-1-construire.jpg"),
      join(),
      step("2", fpa_screen("journey_s2"), list(), "anomalies", TRUE, "journey-2-revue.jpg", body = shiny::tags$div(
        class = "fpa-j-tiles fpa-j-revue",
        tile(fpa_screen("loc_summary"), "Synthèse", ico = "sum"),
        shiny::tags$div(
          class = "fpa-j-books",
          shiny::tags$div(
            class = "fpa-j-books-h",
            shiny::HTML('<svg class="fpa-j-loop-ico" viewBox="0 0 16 16" aria-hidden="true"><path d="M8 2.6a5.4 5.4 0 1 1-3.9 1.5" fill="none" stroke="currentColor" stroke-width="1.4"/><path d="M3.4 2.2v3.1h3.1" fill="none" stroke="currentColor" stroke-width="1.4"/></svg>'),
            shiny::tags$span(fpa_screen("journey_books"))
          ),
          tile(fpa_screen("journey_pnl"), "Compte de résultat", ico = "pnl"),
          shiny::tags$div(
            class = "fpa-j-books-pair",
            tile(fpa_screen("journey_bs"), "Bilan", ico = "bs"),
            tile(fpa_screen("health_lab_cash"), "Trésorerie", ico = "cash")
          )
        ),
        shiny::tags$div(
          class = "fpa-j-revue-foot",
          tile(fpa_screen("journey_var"), "Écarts", ico = "var"),
          tile(fpa_screen("journey_health"), "Santé", ico = "health"),
          tile(fpa_screen("journey_anom"), "Anomalies", line("anomalies", "journey_clear"), "anom")
        )
      )),
      join(),
      step("3", fpa_screen("journey_s3"), list(
        tile(fpa_screen("journey_scn"), "Scénarios", ico = "scn"),
        tile(fpa_screen("sim_tab"), "Simulations", ico = "sim"),
        tile(fpa_screen("journey_impact"), "Impact", ico = "impact")
      ), pic = "journey-3-decider.jpg"),
      join(),
      step("4", fpa_screen("journey_s4"), list(
        tile(fpa_screen("journey_journal"), "Journal", ico = "journal"),
        tile(fpa_screen("journey_close_tab"), "Clôture", close_line, "close"),
        tile(fpa_screen("nav_tab_composer"), "Composer", ico = "report")
      ), "close_open", pic = "journey-4-cloturer.jpg")
    )
  pill <- function(n, label, on = FALSE) {
    shiny::tags$span(class = paste("fpa-j-pill", if (on) "is-on"), shiny::tags$span(class = "fpa-j-n", n), label)
  }
  shiny::tags$div(
    class = "fpa-journey",
    shiny::tags$div(
      class = "fpa-j-head",
      shiny::tags$div(
        shiny::tags$h2(fpa_screen("journey_title")),
        shiny::tags$p(class = "fpa-j-sub", fpa_screen("journey_sub")),
        shiny::tags$div(
          class = "fpa-j-bar",
          pill("1", fpa_screen("journey_s1")),
          pill("2", fpa_screen("journey_s2"), TRUE),
          pill("3", fpa_screen("journey_s3")),
          pill("4", fpa_screen("journey_s4"))
        )
      ),
      shiny::tags$section(
        class = "fpa-j-explore",
        style = "--j:url('journey-5-atelier.jpg')",
        shiny::tags$h3(fpa_screen("journey_explore")),
        shiny::tags$div(
          class = "fpa-j-tiles",
          tile(fpa_screen("nav_tab_chart"), "Graphique", ico = "chart"),
          tile(fpa_screen("nav_tab_ai"), "Analyste", ico = "ai")
        )
      )
    ),
    shiny::tags$div(
      class = "fpa-j-scene",
      shiny::tags$div(class = "fpa-j-sky"),
      steps,
      shiny::tags$div(
        class = "fpa-j-return",
        shiny::tags$button(
          type = "button", class = "fpa-j-loop-btn",
          title = fpa_screen("journey_loop"),
          onclick = "var a=document.querySelector('#main_nav a.nav-link[data-value=\"Synthèse\"]'); if(a) a.click();",
          fpa_screen("journey_next")
        )
      )
    )
  )
}
