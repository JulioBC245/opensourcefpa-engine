# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# fpa-labels.R — Evidence labels on every produced cell
# LAST CHANGE: 2026-09-18 — L1/L2

FPA_LABEL_IMPORTED <- "imported_actual"
FPA_LABEL_MECHANICAL <- "mechanical_rule"
FPA_LABEL_ASSUMPTION <- "management_assumption"
FPA_LABEL_MANUAL <- "saisie_manuelle"

#' Attach a single evidence label column to a data.frame.
fpa_with_label <- function(df, label) {
  df$evidence_label <- label
  df
}

#' Build a long labelled statement table from a wide month x line matrix.
#' @param mat named list or data.frame with periode + line columns
#' @param labels named character: line_id -> evidence label
fpa_label_statement <- function(mat, labels) {
  if (is.null(mat) || !nrow(mat)) {
    return(data.frame(
      periode = character(), line_id = character(), montant = numeric(),
      evidence_label = character(), stringsAsFactors = FALSE
    ))
  }
  line_cols <- setdiff(names(mat), c("periode", "period_end"))
  if (!length(line_cols)) return(NULL)
  n <- nrow(mat)
  k <- length(line_cols)
  # Month by month, every line inside each month: the same order as one row per cell.
  row_i <- rep(seq_len(n), each = k)
  col_j <- rep(seq_len(k), times = n)
  pes <- mat$periode
  labs <- character(n * k)
  amounts <- numeric(n * k)
  for (j in seq_len(k)) {
    lc <- line_cols[[j]]
    at <- which(col_j == j)
    amounts[at] <- as.numeric(mat[[lc]])
    if (is.function(labels)) {
      labs[at] <- vapply(seq_len(n), function(i) {
        as.character(labels(lc, pes[[i]]) %||% FPA_LABEL_MECHANICAL)
      }, character(1))
    } else {
      labs[at] <- as.character(labels[[lc]] %||% FPA_LABEL_MECHANICAL)
    }
  }
  data.frame(
    periode = pes[row_i],
    line_id = line_cols[col_j],
    montant = amounts,
    evidence_label = labs,
    stringsAsFactors = FALSE
  )
}
