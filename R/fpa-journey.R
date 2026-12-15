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
  tile <- function(label, value, status_ui = NULL) {
    shiny::tags$button(
      type = "button",
      class = "fpa-j-tile",
      onclick = sprintf(
        "var a=document.querySelector('#main_nav a.nav-link[data-value=\"%s\"]'); if(a) a.click();",
        gsub("\"", "", as.character(value))
      ),
      shiny::tags$span(class = "fpa-j-tile-name", label),
      status_ui
    )
  }
  step <- function(n, title, tiles, clear_ids = NULL) {
    shiny::tags$section(
      class = paste("fpa-j-step", if (!is.null(clear_ids) && clear(clear_ids)) "is-clear"),
      shiny::tags$h3(shiny::tags$span(class = "fpa-j-n", n), title),
      shiny::tags$div(class = "fpa-j-tiles", tiles)
    )
  }
  shiny::tags$div(
    class = "fpa-journey",
    shiny::tags$h2(fpa_screen("journey_title")),
    shiny::tags$p(class = "fpa-j-sub", fpa_screen("journey_sub")),
    shiny::tags$div(
      class = "fpa-j-steps",
      step("1", fpa_screen("journey_s1"), list(
        tile(fpa_screen("journey_map"), "Cartographie"),
        tile(fpa_screen("journey_drivers"), "Drivers", line("drivers", "journey_review"))
      ), "drivers"),
      step("2", fpa_screen("journey_s2"), list(
        tile(fpa_screen("loc_summary"), "Synthèse"),
        tile(fpa_screen("journey_pnl"), "Compte de résultat"),
        tile(fpa_screen("journey_var"), "Écarts"),
        tile(fpa_screen("health_lab_cash"), "Trésorerie"),
        tile(fpa_screen("journey_bs"), "Bilan"),
        tile(fpa_screen("journey_health"), "Santé"),
        tile(fpa_screen("journey_impact"), "Impact"),
        tile(fpa_screen("journey_anom"), "Anomalies", line("anomalies", "journey_clear"))
      ), "anomalies"),
      step("3", fpa_screen("journey_s3"), list(
        tile(fpa_screen("journey_scn"), "Scénarios"),
        tile(fpa_screen("sim_tab"), "Simulations")
      )),
      step("4", fpa_screen("journey_s4"), list(
        tile(fpa_screen("journey_journal"), "Journal"),
        tile(fpa_screen("journey_close_tab"), "Clôture", close_line),
        tile(fpa_screen("nav_tab_composer"), "Composer")
      ), "close_open")
    ),
    shiny::tags$p(
      class = "fpa-j-loop",
      shiny::tags$button(
        type = "button", class = "fpa-j-loop-btn",
        onclick = "var a=document.querySelector('#main_nav a.nav-link[data-value=\"Synthèse\"]'); if(a) a.click();",
        fpa_screen("journey_loop")
      )
    ),
    shiny::tags$section(
      class = "fpa-j-explore",
      shiny::tags$h3(fpa_screen("journey_explore")),
      shiny::tags$div(
        class = "fpa-j-tiles",
        tile(fpa_screen("nav_tab_chart"), "Graphique"),
        tile(fpa_screen("nav_tab_ai"), "Analyste")
      )
    )
  )
}
