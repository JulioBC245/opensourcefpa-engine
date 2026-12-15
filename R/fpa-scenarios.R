# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-scenarios.R — Low, base and high from the widths in fpa-config.json.
# LAST CHANGE: 2026-12-13 — derived cash budget starts from the close before the window
# The JSON names the inputs and the percent. This file applies them.
# "low" is the unfavourable case: revenue inputs fall, cost inputs rise,
# customer and stock days rise, supplier days fall. "high" is the reverse.
# "base" is the forecast already computed. Actual months are left unchanged.
# One budget stays the reference. This file does not write a second budget.

fpa_scenario_range_table <- function(config) {
  empty <- data.frame(
    id = character(), label = character(),
    low_pct = numeric(), high_pct = numeric(),
    stringsAsFactors = FALSE
  )
  sr <- config$scenario_ranges
  if (is.null(sr)) return(empty)
  inp <- sr$inputs
  if (is.null(inp) || !length(inp)) return(empty)
  if (is.data.frame(inp)) {
    if (!nrow(inp) || !("id" %in% names(inp))) return(empty)
    labs <- if ("label" %in% names(inp)) as.character(inp$label) else as.character(inp$id)
    return(data.frame(
      id = as.character(inp$id),
      label = labs,
      low_pct = suppressWarnings(as.numeric(inp$low_pct)),
      high_pct = suppressWarnings(as.numeric(inp$high_pct)),
      stringsAsFactors = FALSE
    ))
  }
  rows <- lapply(inp, function(x) {
    data.frame(
      id = as.character(x$id %||% ""),
      label = as.character(x$label %||% x$id %||% ""),
      low_pct = suppressWarnings(as.numeric(x$low_pct %||% NA)),
      high_pct = suppressWarnings(as.numeric(x$high_pct %||% NA)),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out[nzchar(out$id), , drop = FALSE]
}

#' Unfavourable move of the input itself: "up" or "down".
fpa_scenario_unfav_dir <- function(id) {
  if (id %in% c(
    "cout.variable.pct", "effectif", "cout_moyen", "charges.fixes", "dso", "dio"
  )) {
    return("up")
  }
  "down"
}

#' One factor for a group of levers that move the same thing. The first id present wins.
fpa_scenario_group_factor <- function(ranges, case_id, ids) {
  if (!case_id %in% c("low", "high") || is.null(ranges) || !nrow(ranges)) return(1)
  have <- as.character(ranges$id)
  for (id in as.character(ids)) {
    hit <- which(have == id)
    if (!length(hit)) next
    pct <- if (identical(case_id, "low")) ranges$low_pct[[hit[[1]]]] else ranges$high_pct[[hit[[1]]]]
    return(fpa_scenario_input_factor(id, pct, case_id))
  }
  1
}

#' Revenue multiplier. Occupancy and volume sold share one width. Rate and price share one width.
fpa_scenario_rev_factor <- function(ranges, case_id) {
  if (!case_id %in% c("low", "high") || is.null(ranges) || !nrow(ranges)) return(1)
  f <- fpa_scenario_group_factor(ranges, case_id, c("taux_utilisation", "quantite")) *
    fpa_scenario_group_factor(ranges, case_id, c("tarif", "prix"))
  skip <- c("taux_utilisation", "quantite", "tarif", "prix")
  for (i in seq_len(nrow(ranges))) {
    id <- as.character(ranges$id[[i]])
    if (id %in% skip) next
    if (!identical(fpa_scenario_line_of(id), "REV")) next
    pct <- if (identical(case_id, "low")) ranges$low_pct[[i]] else ranges$high_pct[[i]]
    f <- f * fpa_scenario_input_factor(id, pct, case_id)
  }
  f
}

#' What the driver rewrite did not already apply. Occupancy already moved volume. A rate box already moved price.
fpa_scenario_rev_extra <- function(ranges, case_id) {
  if (!case_id %in% c("low", "high") || is.null(ranges) || !nrow(ranges)) return(1)
  ids <- as.character(ranges$id)
  drop <- character()
  if (any(ids == "taux_utilisation")) drop <- c(drop, "taux_utilisation", "quantite")
  if (any(ids == "tarif")) drop <- c(drop, "tarif", "prix")
  keep <- ranges[!ids %in% drop, , drop = FALSE]
  if (!nrow(keep)) return(1)
  fpa_scenario_rev_factor(keep, case_id)
}

#' Multiplier on the input. low = unfavourable, high = favourable, base = 1.
fpa_scenario_input_factor <- function(id, pct, case_id) {
  if (!identical(case_id, "low") && !identical(case_id, "high")) return(1)
  pct <- suppressWarnings(as.numeric(pct))
  if (!is.finite(pct) || pct <= 0) return(1)
  pct <- min(pct, 90)
  unfav_up <- identical(fpa_scenario_unfav_dir(id), "up")
  rise <- if (identical(case_id, "low")) unfav_up else !unfav_up
  if (rise) 1 + pct / 100 else 1 - pct / 100
}

fpa_scenario_line_of <- function(id) {
  if (id %in% c(
    "taux_utilisation", "tarif", "quantite", "prix",
    "clients", "depense_moyenne", "croissance.ca"
  )) {
    return("REV")
  }
  if (identical(id, "cout.variable.pct")) return("COGS")
  if (id %in% c("effectif", "cout_moyen")) return("PAYROLL")
  if (identical(id, "charges.fixes")) return("OPEX_OTHER")
  NA_character_
}

#' Shock forecast months. Costs that follow revenue move with it, then the cost width.
fpa_scenario_pnl <- function(pnl, inputs, case_id, actual_periods = character(), config = NULL) {
  if (!nrow(pnl) || !nrow(inputs) || identical(case_id, "base")) return(fpa_pnl_derive(pnl))
  f <- list(
    REV = fpa_scenario_rev_factor(inputs, case_id),
    COGS = 1, PAYROLL = 1, OPEX_OTHER = 1
  )
  for (i in seq_len(nrow(inputs))) {
    id <- inputs$id[[i]]
    line <- fpa_scenario_line_of(id)
    if (is.na(line) || identical(line, "REV") || !line %in% names(f)) next
    pct <- if (identical(case_id, "low")) inputs$low_pct[[i]] else inputs$high_pct[[i]]
    f[[line]] <- f[[line]] * fpa_scenario_input_factor(id, pct, case_id)
  }
  fpa_scenario_pnl_factors(pnl, f, actual_periods, config)
}

#' Line multipliers on the forecast months. COGS follows revenue when the variable cost mechanism is on.
fpa_scenario_pnl_factors <- function(pnl, f, actual_periods = character(), config = NULL) {
  out <- pnl
  if (!nrow(out)) return(fpa_pnl_derive(out))
  fc <- !(as.character(out$periode) %in% as.character(actual_periods))
  if (!any(fc)) return(fpa_pnl_derive(out))
  mult <- function(line) {
    v <- suppressWarnings(as.numeric(f[[line]] %||% 1))
    if (length(v) != 1L || !is.finite(v)) 1 else v
  }
  base_rev <- suppressWarnings(as.numeric(pnl$REV))
  out$REV[fc] <- base_rev[fc] * mult("REV")
  tracks <- !is.null(config) && isTRUE(tryCatch(
    fpa_mechanism_on(config, "variable_cost_pct_or_unit"),
    error = function(e) FALSE
  ))
  ratio <- rep(1, nrow(out))
  if (tracks) {
    ok <- is.finite(base_rev) & abs(base_rev) > 0.5
    ratio[ok] <- out$REV[ok] / base_rev[ok]
  }
  out$COGS[fc] <- suppressWarnings(as.numeric(pnl$COGS))[fc] * ratio[fc] * mult("COGS")
  out$PAYROLL[fc] <- suppressWarnings(as.numeric(pnl$PAYROLL))[fc] * mult("PAYROLL")
  out$OPEX_OTHER[fc] <- suppressWarnings(as.numeric(pnl$OPEX_OTHER))[fc] * mult("OPEX_OTHER")
  fpa_pnl_derive(out)
}

#' Cash versus the base path: profit difference, plus working capital tied by days.
fpa_scenario_cash_close <- function(pnl_base, pnl_case, cash, inputs, case_id, actual_periods, assum_wide = NULL) {
  if (is.null(cash) || !nrow(cash) || !("cash_close" %in% names(cash))) return(rep(NA_real_, nrow(pnl_case)))
  close <- suppressWarnings(as.numeric(cash$cash_close[match(pnl_case$periode, cash$periode)]))
  if (!nrow(inputs) || identical(case_id, "base")) return(close)
  fc <- !(as.character(pnl_case$periode) %in% as.character(actual_periods))
  dni <- suppressWarnings(as.numeric(pnl_case$NI) - as.numeric(pnl_base$NI))
  dni[!fc | !is.finite(dni)] <- 0
  extra_tied <- rep(0, nrow(pnl_case))
  day_ids <- c(dso = "dso", dpo = "dpo", dio = "dio")
  if (!is.null(assum_wide)) {
    for (i in seq_len(nrow(inputs))) {
      key <- unname(day_ids[inputs$id[[i]]])
      if (is.na(key) || !nzchar(key)) next
      pct <- if (identical(case_id, "low")) inputs$low_pct[[i]] else inputs$high_pct[[i]]
      f <- fpa_scenario_input_factor(inputs$id[[i]], pct, case_id)
      for (r in which(fc)) {
        p <- pnl_case$periode[[r]]
        days <- tryCatch(
          fpa_assumption_num(assum_wide, p, key, default = NA_real_),
          error = function(e) NA_real_
        )
        if (!is.finite(days)) next
        base_amt <- if (identical(key, "dso")) pnl_base$REV[[r]] else pnl_base$COGS[[r]]
        case_amt <- if (identical(key, "dso")) pnl_case$REV[[r]] else pnl_case$COGS[[r]]
        md <- fpa_wc_month_days(p)
        if (!is.finite(md) || md < 1) next
        stock_base <- base_amt * days / md
        stock_case <- case_amt * days * f / md
        # AR and stock tie cash. Payables free it.
        sign <- if (identical(key, "dpo")) -1 else 1
        extra_tied[[r]] <- extra_tied[[r]] + sign * (stock_case - stock_base)
      }
    }
  }
  extra_tied[!is.finite(extra_tied)] <- 0
  # Profit adds cash. A higher stock of receivables uses cash, versus the base path.
  shift <- cumsum(dni) - extra_tied
  close + shift
}

#' One amount per month for the named functional labels.
#' Long budget (functional_label, montant) or a wide table whose columns are the labels.
fpa_budget_month_amounts <- function(budget, labels) {
  labels <- toupper(trimws(as.character(labels)))
  if (is.null(budget) || !nrow(budget) || !length(labels)) return(NULL)
  if (all(c("periode", "functional_label", "montant") %in% names(budget))) {
    lab <- toupper(trimws(as.character(budget$functional_label)))
    sl <- budget[lab %in% labels, , drop = FALSE]
    if (!nrow(sl)) return(NULL)
    pers <- unique(as.character(sl$periode))
    pers <- pers[order(pers)]
    return(data.frame(
      periode = pers,
      montant = vapply(pers, function(p) {
        sum(suppressWarnings(as.numeric(sl$montant[as.character(sl$periode) == p])), na.rm = TRUE)
      }, numeric(1)),
      stringsAsFactors = FALSE
    ))
  }
  wide <- intersect(labels, toupper(names(budget)))
  if ("periode" %in% names(budget) && length(wide)) {
    col <- names(budget)[match(wide[[1]], toupper(names(budget)))]
    return(data.frame(
      periode = as.character(budget$periode),
      montant = suppressWarnings(as.numeric(budget[[col]])),
      stringsAsFactors = FALSE
    ))
  }
  NULL
}

#' Voted cash path. A cash row is used as stated.
#' A derived path starts from the closing cash of the month before the window,
#' then adds the voted result. When that earlier month is not in the books,
#' the first point is the actual closing cash and later months add the voted result.
#' derived is TRUE when the path is built from the profit-and-loss budget.
fpa_budget_cash_path <- function(budget, cash = NULL, window_month = NULL) {
  stated <- fpa_budget_month_amounts(budget, c("CASH", "CASH_CLOSE", "TRESORERIE"))
  if (!is.null(stated) && nrow(stated) && any(is.finite(stated$montant))) {
    return(data.frame(
      periode = stated$periode, value = stated$montant, derived = FALSE,
      stringsAsFactors = FALSE
    ))
  }
  ni <- fpa_budget_month_amounts(budget, "NI")
  if (is.null(ni) || !nrow(ni) || !any(is.finite(ni$montant))) {
    oi <- fpa_scenario_budget_oi(budget)
    if (!is.null(oi) && nrow(oi)) {
      ni <- data.frame(periode = oi$periode, montant = oi$OI, stringsAsFactors = FALSE)
    }
  }
  if (is.null(ni) || !nrow(ni)) return(NULL)
  ni <- ni[order(as.character(ni$periode)), , drop = FALSE]
  if (!is.null(window_month) && nzchar(as.character(window_month[[1]]))) {
    wm <- as.character(window_month[[1]])
    ni <- ni[as.character(ni$periode) >= wm, , drop = FALSE]
  }
  if (!nrow(ni)) return(NULL)
  ni$montant[!is.finite(ni$montant)] <- 0
  first <- as.character(ni$periode[[1]])
  anchor <- NA_real_
  prior <- FALSE
  if (!is.null(cash) && nrow(cash) && "periode" %in% names(cash)) {
    pers <- as.character(cash$periode)
    before <- pers[pers < first]
    if (length(before) && "cash_close" %in% names(cash)) {
      last <- before[[order(before)[[length(before)]]]]
      anchor <- suppressWarnings(as.numeric(cash$cash_close[[match(last, pers)]]))
      prior <- is.finite(anchor)
    }
    if (!is.finite(anchor)) {
      j <- match(first, pers)
      if (!is.na(j) && "cash_close" %in% names(cash)) {
        anchor <- suppressWarnings(as.numeric(cash$cash_close[[j]]))
      }
      if (!is.finite(anchor) && !is.na(j) && "cash_open" %in% names(cash)) {
        anchor <- suppressWarnings(as.numeric(cash$cash_open[[j]]))
        prior <- is.finite(anchor)
      }
    }
  }
  if (!is.finite(anchor)) anchor <- 0
  step <- ni$montant
  if (!prior) step[[1]] <- 0
  data.frame(
    periode = ni$periode,
    value = anchor + cumsum(step),
    derived = TRUE,
    stringsAsFactors = FALSE
  )
}

#' Operating profit of the voted budget, one row per month.
#' Accepts the long budget table (functional_label, montant) or a wide table with OI.
fpa_scenario_budget_oi <- function(budget) {
  if (is.null(budget) || !nrow(budget)) return(NULL)
  if (all(c("periode", "OI") %in% names(budget))) {
    return(data.frame(
      periode = as.character(budget$periode),
      OI = suppressWarnings(as.numeric(budget$OI)),
      stringsAsFactors = FALSE
    ))
  }
  need <- c("periode", "functional_label", "montant")
  if (!all(need %in% names(budget))) return(NULL)
  sl <- budget[as.character(budget$functional_label) == "OI", , drop = FALSE]
  if (nrow(sl)) {
    pers <- unique(as.character(sl$periode))
    return(data.frame(
      periode = pers,
      OI = vapply(pers, function(p) {
        sum(suppressWarnings(as.numeric(sl$montant[as.character(sl$periode) == p])), na.rm = TRUE)
      }, numeric(1)),
      stringsAsFactors = FALSE
    ))
  }
  parts <- c("REV", "OTHER_OP_INC", "COGS", "PAYROLL", "OPEX_OTHER", "D_A")
  have <- budget[as.character(budget$functional_label) %in% parts, , drop = FALSE]
  if (!nrow(have)) return(NULL)
  pers <- unique(as.character(have$periode))
  data.frame(
    periode = pers,
    OI = vapply(pers, function(p) {
      rows <- have[as.character(have$periode) == p, , drop = FALSE]
      amt <- function(line) {
        hit <- suppressWarnings(as.numeric(rows$montant[as.character(rows$functional_label) == line]))
        if (!length(hit)) return(0)
        sum(hit, na.rm = TRUE)
      }
      amt("REV") + amt("OTHER_OP_INC") - amt("COGS") - amt("PAYROLL") - amt("OPEX_OTHER") - amt("D_A")
    }, numeric(1)),
    stringsAsFactors = FALSE
  )
}

#' Each input shocked alone. oi_span is haut minus bas on the open months.
fpa_scenario_ranks <- function(pnl, config, actual_periods = character(), sales_identity = "") {
  empty <- data.frame(
    id = character(), label = character(),
    low_pct = numeric(), high_pct = numeric(),
    oi_low = numeric(), oi_base = numeric(), oi_high = numeric(), oi_span = numeric(),
    stringsAsFactors = FALSE
  )
  inputs <- fpa_scenario_range_table(config)
  if (is.null(pnl) || !nrow(pnl) || !nrow(inputs) || !("OI" %in% names(pnl))) return(empty)
  fc <- !(as.character(pnl$periode) %in% as.character(actual_periods))
  if (!any(fc)) return(empty)
  base_oi <- sum(suppressWarnings(as.numeric(pnl$OI))[fc], na.rm = TRUE)
  rows <- lapply(seq_len(nrow(inputs)), function(i) {
    one <- inputs[i, , drop = FALSE]
    low <- fpa_scenario_pnl(pnl, one, "low", actual_periods, config)
    high <- fpa_scenario_pnl(pnl, one, "high", actual_periods, config)
    oi_low <- sum(suppressWarnings(as.numeric(low$OI))[fc], na.rm = TRUE)
    oi_high <- sum(suppressWarnings(as.numeric(high$OI))[fc], na.rm = TRUE)
    data.frame(
      id = one$id[[1]],
      label = one$label[[1]],
      low_pct = one$low_pct[[1]],
      high_pct = one$high_pct[[1]],
      oi_low = oi_low,
      oi_base = base_oi,
      oi_high = oi_high,
      oi_span = oi_high - oi_low,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out <- out[order(-abs(out$oi_span), out$id), , drop = FALSE]
  rownames(out) <- NULL
  out
}

FPA_WEIGHT_STEPS <- c(-30, -20, -10, 10, 20, 30)

FPA_WEIGHT_LABELS <- c(
  quantite = "Volume vendu", prix = "Prix unitaire", capacite = "Capacit\u00e9",
  taux_utilisation = "Taux d'utilisation", tarif = "Tarif", clients = "Clients",
  depense_moyenne = "D\u00e9pense moyenne", croissance.ca = "Croissance du CA",
  "cout.variable.pct" = "Co\u00fbt variable", effectif = "Effectif", cout_moyen = "Co\u00fbt moyen",
  charges.fixes = "Charges fixes", dso = "D\u00e9lai clients", dpo = "D\u00e9lai fournisseurs",
  dio = "Rotation des stocks"
)

fpa_driver_weight_line <- function(id) {
  if (identical(id, "capacite")) return("REV")
  fpa_scenario_line_of(id)
}

#' Every lever the forecast can move: the scenario widths, then the inputs of each mechanism that is on.
#' status: moves, other_identity (the sales identity that tied does not use it), cash_only (days).
fpa_driver_weight_levers <- function(config, sales_identity = "") {
  ranges <- fpa_scenario_range_table(config)
  ids <- as.character(ranges$id)
  labs <- stats::setNames(as.character(ranges$label), ids)
  on <- function(mech) isTRUE(tryCatch(fpa_mechanism_on(config, mech), error = function(e) FALSE))
  if (on("qty_x_price")) ids <- c(ids, "quantite", "prix")
  if (on("capacity_x_util_x_rate")) ids <- c(ids, "capacite", "taux_utilisation", "tarif")
  if (on("customers_x_spend")) ids <- c(ids, "clients", "depense_moyenne")
  if (on("variable_cost_pct_or_unit")) ids <- c(ids, "cout.variable.pct")
  if (on("headcount_x_cost")) ids <- c(ids, "effectif", "cout_moyen")
  if (on("fixed_monthly_expense")) ids <- c(ids, "charges.fixes")
  ids <- unique(ids[nzchar(ids)])
  if (!length(ids)) {
    return(data.frame(id = character(), label = character(), line = character(), status = character(),
                      stringsAsFactors = FALSE))
  }
  other <- if (identical(sales_identity, "qty_x_price")) {
    c("capacite", "taux_utilisation", "tarif")
  } else if (identical(sales_identity, "capacity_x_util_x_rate")) {
    c("quantite", "prix")
  } else {
    character(0)
  }
  label <- vapply(ids, function(id) {
    lab <- unname(labs[id])
    if (length(lab) == 1L && !is.na(lab) && nzchar(lab)) return(lab)
    lab <- unname(FPA_WEIGHT_LABELS[id])
    if (length(lab) == 1L && !is.na(lab)) lab else id
  }, character(1))
  line <- vapply(ids, fpa_driver_weight_line, character(1))
  status <- ifelse(ids %in% other, "other_identity", ifelse(is.na(line), "cash_only", "moves"))
  data.frame(id = ids, label = unname(label), line = unname(line), status = unname(status),
             stringsAsFactors = FALSE)
}

#' Operating income when one lever moves alone by each step, on the open months.
#' The rule is the one the low and high cases use, so +width here equals the case column.
#' per10 is half the gap between +10 % and -10 %. next10 and third10 are the second and third
#' tranches above +10 %. A straight response gives three equal tranches.
fpa_driver_weight <- function(pnl, config, actual_periods = character(), sales_identity = "",
                              steps = FPA_WEIGHT_STEPS) {
  empty <- list(
    ok = FALSE, levers = fpa_driver_weight_levers(config, sales_identity),
    curve = data.frame(), summary = data.frame(), base_oi = NA_real_,
    n_months = 0L, first = "", last = "", sales_ids = character(0),
    together = data.frame(), residual10 = NA_real_
  )
  if (is.null(pnl) || !nrow(pnl) || !("OI" %in% names(pnl)) || is.null(config)) return(empty)
  pnl <- fpa_pnl_derive(pnl)
  fc <- !(as.character(pnl$periode) %in% as.character(actual_periods))
  if (!any(fc)) return(empty)
  open <- as.character(pnl$periode[fc])
  oi_of <- function(frame) sum(suppressWarnings(as.numeric(frame$OI))[fc], na.rm = TRUE)
  base_oi <- oi_of(pnl)
  steps <- sort(unique(c(as.numeric(steps), 0)))
  levers <- empty$levers
  line_sum <- function(line) {
    if (!(line %in% names(pnl))) return(0)
    sum(abs(suppressWarnings(as.numeric(pnl[[line]]))[fc]), na.rm = TRUE)
  }
  levers$status[levers$status == "moves" & vapply(levers$line, function(l) {
    is.na(l) || line_sum(l) < 0.5
  }, logical(1))] <- "zero_line"
  moving <- levers[levers$status == "moves", , drop = FALSE]
  shock <- function(f) oi_of(fpa_scenario_pnl_factors(pnl, f, actual_periods, config))
  curve <- list()
  summ <- list()
  for (i in seq_len(nrow(moving))) {
    id <- moving$id[[i]]
    line <- moving$line[[i]]
    oi <- vapply(steps, function(s) shock(stats::setNames(list(1 + s / 100), line)), numeric(1))
    names(oi) <- as.character(steps)
    curve[[length(curve) + 1L]] <- data.frame(
      id = id, label = moving$label[[i]], line = line, step = steps, oi = oi, delta = oi - base_oi,
      stringsAsFactors = FALSE
    )
    at <- function(s) {
      v <- unname(oi[as.character(s)])
      if (length(v) != 1L || is.na(v)) NA_real_ else v
    }
    up10 <- at(10) - base_oi
    down10 <- at(-10) - base_oi
    per10 <- (at(10) - at(-10)) / 2
    next10 <- at(20) - at(10)
    third10 <- at(30) - at(20)
    tranches <- c(up10, next10, third10)
    tranches <- tranches[is.finite(tranches)]
    bend <- if (length(tranches) >= 2L && abs(per10) > 0.5) {
      (max(abs(tranches)) - min(abs(tranches))) / abs(per10)
    } else {
      0
    }
    summ[[length(summ) + 1L]] <- data.frame(
      id = id, label = moving$label[[i]], line = line,
      down10 = down10, up10 = up10, per10 = per10, next10 = next10, third10 = third10,
      per_month10 = up10 / length(open),
      elasticity = if (abs(base_oi) > 0.5) (up10 / abs(base_oi)) / 0.10 else NA_real_,
      bend = bend, shape = if (bend <= 0.005) "straight" else "bends",
      stringsAsFactors = FALSE
    )
  }
  curve <- if (length(curve)) do.call(rbind, curve) else data.frame()
  summ <- if (length(summ)) do.call(rbind, summ) else data.frame()
  if (nrow(summ)) {
    summ <- summ[order(-abs(summ$per10), summ$id), , drop = FALSE]
    rownames(summ) <- NULL
  }
  sales_ids <- if (nrow(moving)) moving$id[moving$line == "REV"] else character(0)
  together <- data.frame()
  residual10 <- NA_real_
  if (length(sales_ids) >= 2L) {
    k <- length(sales_ids)
    oi_t <- vapply(steps, function(s) shock(list(REV = (1 + s / 100)^k)), numeric(1))
    together <- data.frame(step = steps, oi = oi_t, delta = oi_t - base_oi, stringsAsFactors = FALSE)
    singles <- sum(summ$up10[summ$id %in% sales_ids])
    residual10 <- (oi_t[steps == 10] - base_oi) - singles
    if (!length(residual10)) residual10 <- NA_real_
  }
  list(
    ok = nrow(summ) > 0L, levers = levers, curve = curve, summary = summ, base_oi = base_oi,
    n_months = length(open), first = min(open), last = max(open), sales_ids = sales_ids,
    together = together, residual10 = residual10
  )
}

#' Sum of operating profit on the open months, for the Synthèse sentence.
#' Budget is published only when every open month has a finite budget. Missing is not zero.
fpa_scenario_open_totals <- function(scenarios, status = NULL) {
  out <- list(
    oi_low = NA_real_, oi_base = NA_real_, oi_high = NA_real_, oi_budget = NA_real_,
    n_open = 0L, n_budget = 0L, n_budget_missing = 0L,
    first = "", last = ""
  )
  if (is.null(scenarios) || !nrow(scenarios) || !("case" %in% names(scenarios))) return(out)
  keep <- rep(TRUE, nrow(scenarios))
  if (!is.null(status) && nrow(status) && all(c("periode", "status") %in% names(status))) {
    open <- as.character(status$periode[as.character(status$status) == "forecast"])
    keep <- as.character(scenarios$periode) %in% open
  }
  if (!any(keep)) return(out)
  sum_case <- function(case_id) {
    sl <- scenarios[keep & as.character(scenarios$case) == case_id, , drop = FALSE]
    if (!nrow(sl)) return(NA_real_)
    sum(suppressWarnings(as.numeric(sl$OI)), na.rm = TRUE)
  }
  out$oi_low <- sum_case("low")
  out$oi_base <- sum_case("base")
  out$oi_high <- sum_case("high")
  base <- scenarios[keep & as.character(scenarios$case) == "base", , drop = FALSE]
  pers <- sort(unique(as.character(base$periode)))
  out$n_open <- length(pers)
  if (length(pers)) {
    out$first <- pers[[1]]
    out$last <- pers[[length(pers)]]
  }
  if (nrow(base) && "oi_vs_budget" %in% names(base)) {
    gap <- suppressWarnings(as.numeric(base$oi_vs_budget))
    oi <- suppressWarnings(as.numeric(base$OI))
    bud <- oi - gap
    covered <- is.finite(gap) & is.finite(oi)
    out$n_budget <- sum(covered)
    out$n_budget_missing <- sum(!covered)
    if (length(bud) && all(covered)) out$oi_budget <- sum(bud)
  } else if (nrow(base)) {
    out$n_budget_missing <- nrow(base)
  }
  out
}

fpa_scenario_sentence <- function(scenarios, status = NULL) {
  tot <- fpa_scenario_open_totals(scenarios, status)
  if (!is.finite(tot$oi_base)) return("")
  eur <- function(x) format(round(x), big.mark = " ", scientific = FALSE, trim = TRUE)
  win <- ""
  if (nzchar(tot$first) && nzchar(tot$last)) {
    win <- if (identical(tot$first, tot$last)) tot$first else paste0(tot$first, " \u2013 ", tot$last)
  }
  if (is.finite(tot$oi_budget)) {
    if (nzchar(win)) {
      return(fpa_txt("scen_band_win", win, eur(tot$oi_base), eur(tot$oi_low), eur(tot$oi_high), eur(tot$oi_budget)))
    }
    return(fpa_txt("scen_band", eur(tot$oi_base), eur(tot$oi_low), eur(tot$oi_high), eur(tot$oi_budget)))
  }
  if (isTRUE(tot$n_budget_missing > 0L) && isTRUE(tot$n_open > 0L)) {
    if (nzchar(win)) {
      return(fpa_txt(
        "scen_band_partial_budget_win", win, eur(tot$oi_base), eur(tot$oi_low), eur(tot$oi_high),
        tot$n_budget_missing, tot$n_open
      ))
    }
    return(fpa_txt(
      "scen_band_partial_budget", eur(tot$oi_base), eur(tot$oi_low), eur(tot$oi_high),
      tot$n_budget_missing, tot$n_open
    ))
  }
  if (nzchar(win)) {
    return(fpa_txt("scen_band_nobudget_win", win, eur(tot$oi_base), eur(tot$oi_low), eur(tot$oi_high)))
  }
  fpa_txt("scen_band_nobudget", eur(tot$oi_base), eur(tot$oi_low), eur(tot$oi_high))
}

fpa_scenarios_build <- function(pnl, cash = NULL, config = NULL, actual_periods = character(), assum_wide = NULL, budget = NULL) {
  empty <- data.frame()
  if (is.null(pnl) || !nrow(pnl) || is.null(config)) return(empty)
  inputs <- fpa_scenario_range_table(config)
  if (!nrow(inputs)) return(empty)
  pieces <- lapply(c("low", "base", "high"), function(case_id) {
    shocked <- fpa_scenario_pnl(pnl, inputs, case_id, actual_periods, config)
    cash_close <- fpa_scenario_cash_close(
      pnl, shocked, cash, inputs, case_id, actual_periods, assum_wide
    )
    oi_budget <- rep(NA_real_, nrow(shocked))
    budget_oi <- fpa_scenario_budget_oi(budget)
    if (!is.null(budget_oi)) {
      oi_budget <- budget_oi$OI[match(as.character(shocked$periode), budget_oi$periode)]
    }
    data.frame(
      case = case_id,
      periode = shocked$periode,
      REV = shocked$REV,
      COGS = shocked$COGS,
      PAYROLL = shocked$PAYROLL,
      OPEX_OTHER = shocked$OPEX_OTHER,
      OI = shocked$OI,
      NI = shocked$NI,
      cash_close = cash_close,
      oi_vs_budget = shocked$OI - oi_budget,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, pieces)
  rownames(out) <- NULL
  out
}

#' Cash of a 10% revenue rise on the open months. The base frame is not changed.
#' Purchases follow revenue when the variable-cost rule is on.
#' Tax is recomputed on those months when the tax rule is on. VAT is not in the model.
#' The cumulative cash gap is the result gap plus the timing of extra receivables,
#' stock and payables. A higher receivable or stock uses cash. A higher payable provides it.
fpa_cash_plus10_trace <- function(pnl, assum_wide, config, actual_periods, rate = 0.10) {
  cols <- c(
    "periode", "forecast", "rev_gap", "cogs_gap", "tax_gap", "ni_gap",
    "ar_cash", "inv_cash", "ap_cash", "month_cash", "cash_gap", "tax_held"
  )
  empty <- data.frame(
    periode = character(), forecast = logical(),
    rev_gap = numeric(), cogs_gap = numeric(), tax_gap = numeric(), ni_gap = numeric(),
    ar_cash = numeric(), inv_cash = numeric(), ap_cash = numeric(),
    month_cash = numeric(), cash_gap = numeric(), tax_held = logical(),
    stringsAsFactors = FALSE
  )
  if (is.null(pnl) || !nrow(pnl) || !("periode" %in% names(pnl)) || !("REV" %in% names(pnl))) {
    return(empty)
  }
  need <- c("REV", "OTHER_OP_INC", "COGS", "PAYROLL", "OPEX_OTHER", "D_A", "FIN", "EXCEP", "TAX")
  base <- pnl
  case <- pnl
  for (id in need) {
    if (!id %in% names(case)) {
      case[[id]] <- 0
      base[[id]] <- 0
    }
    case[[id]] <- suppressWarnings(as.numeric(case[[id]]))
    case[[id]][!is.finite(case[[id]])] <- 0
    base[[id]] <- suppressWarnings(as.numeric(base[[id]]))
    base[[id]][!is.finite(base[[id]])] <- 0
  }
  actual <- as.character(actual_periods %||% character(0))
  fc <- !(as.character(case$periode) %in% actual)
  tracks <- isTRUE(tryCatch(fpa_mechanism_on(config, "variable_cost_pct_or_unit"), error = function(e) FALSE))
  tax_on <- isTRUE(tryCatch(fpa_mechanism_on(config, "effective_tax_rate"), error = function(e) FALSE))
  if (any(fc)) {
    case$REV[fc] <- base$REV[fc] * (1 + rate)
    if (tracks) case$COGS[fc] <- base$COGS[fc] * (1 + rate)
    case <- fpa_pnl_derive(case)
    if (tax_on) {
      case <- fpa_pnl_apply_tax(
        case, assum_wide, config,
        forecast_periods = as.character(case$periode[fc])
      )
    }
  }
  num <- function(df, id) {
    if (!id %in% names(df)) return(rep(0, nrow(df)))
    v <- suppressWarnings(as.numeric(df[[id]]))
    v[!is.finite(v)] <- 0
    v
  }
  wc_base <- fpa_build_wc(base, assum_wide, config)
  wc_case <- fpa_build_wc(case, assum_wide, config)
  stock_cash <- function(id, sign) {
    extra <- as.numeric(wc_case[[id]]) - as.numeric(wc_base[[id]])
    extra[!is.finite(extra)] <- 0
    prev <- c(0, extra[-length(extra)])
    sign * (extra - prev)
  }
  ar_cash <- stock_cash("AR", -1)
  inv_cash <- stock_cash("INV", -1)
  ap_cash <- stock_cash("AP", 1)
  ni_gap <- num(case, "NI") - num(base, "NI")
  month_cash <- ni_gap + ar_cash + inv_cash + ap_cash
  taxable <- function(df) pmax(num(df, "OI") - num(df, "FIN") - num(df, "EXCEP"), 0)
  tax_held <- tax_on & fc & abs(taxable(base)) < 0.5 & abs(taxable(case)) < 0.5 & abs(ni_gap) >= 0.5
  out <- data.frame(
    periode = as.character(pnl$periode),
    forecast = fc,
    rev_gap = num(case, "REV") - num(base, "REV"),
    cogs_gap = num(case, "COGS") - num(base, "COGS"),
    tax_gap = num(case, "TAX") - num(base, "TAX"),
    ni_gap = ni_gap,
    ar_cash = ar_cash,
    inv_cash = inv_cash,
    ap_cash = ap_cash,
    month_cash = month_cash,
    cash_gap = cumsum(month_cash),
    tax_held = tax_held,
    stringsAsFactors = FALSE
  )
  attr(out, "cogs_follows") <- tracks
  attr(out, "tax_on") <- tax_on
  attr(out, "vat") <- FALSE
  out
}
