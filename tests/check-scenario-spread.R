# ±5% must not stack occupancy and volume, and February 2028 cash stays inside 300 million.
# Reads the sandbox books. Does not write them.
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()

src <- readLines("app.R", encoding = "UTF-8", warn = FALSE)
start <- grep("^fpa_shiny_shock_number <- function", src)[[1]]
end <- grep("^fpa_shiny_bs_path <- function", src)[[1]]
eval(parse(text = src[start:(end - 1L)]))

pass <- 0L
fail <- 0L
check <- function(label, ok) {
  if (isTRUE(ok)) {
    pass <<- pass + 1L
    cat("PASS", label, "\n")
  } else {
    fail <<- fail + 1L
    cat("FAIL", label, "\n")
  }
}

five <- data.frame(
  id = c("taux_utilisation", "quantite", "prix", "cout.variable.pct", "dso"),
  low_pct = 5, high_pct = 5, stringsAsFactors = FALSE
)
check("5 percent revenue factor is occupancy times price", abs(fpa_scenario_rev_factor(five, "low") - 0.95 * 0.95) < 1e-9)
check("5 percent does not cube the revenue", fpa_scenario_rev_factor(five, "high") < 1.11)

root <- "C:/Users/Utilisateur/code/fpa-mf-sandbox-horizon"
work <- file.path(root, "_FPA", "work")
if (!file.exists(file.path(root, "fpa-config.json")) || !file.exists(file.path(work, "pnl-monthly.csv"))) {
  cat("SKIP sandbox books\n")
  cat("PASS", pass, "FAIL", fail, "\n")
  quit(status = if (fail) 1 else 0)
}

pnl <- utils::read.csv(file.path(work, "pnl-monthly.csv"), stringsAsFactors = FALSE)
cash <- utils::read.csv(file.path(work, "cash-bridge-monthly.csv"), stringsAsFactors = FALSE)
status <- utils::read.csv(file.path(work, "period-status.csv"), stringsAsFactors = FALSE)
vol_path <- file.path(root, "drivers", "volumes-2026 to 2028.csv")
vol <- if (file.exists(vol_path)) utils::read.csv(vol_path, stringsAsFactors = FALSE) else NULL
open <- as.character(status$periode[as.character(status$status) == "forecast"])
edits <- list()
if (!is.null(vol) && nrow(vol)) {
  for (p in open) {
    hit <- which(as.character(vol$periode) == p)
    if (!length(hit)) next
    row <- vol[hit[[1]], , drop = FALSE]
    edits[[p]] <- list(
      occ = 100 * suppressWarnings(as.numeric(row$taux_utilisation[[1]])),
      rate = suppressWarnings(as.numeric(row$tarif[[1]])),
      head = suppressWarnings(as.numeric(row$effectif[[1]])),
      cost = suppressWarnings(as.numeric(row$cout_moyen[[1]]))
    )
  }
}
low <- fpa_shiny_case_pnl(pnl, vol, open, edits, NA, five, "low", NULL, active = open)
high <- fpa_shiny_case_pnl(pnl, vol, open, edits, NA, five, "high", NULL, active = open)
base <- fpa_shiny_case_pnl(pnl, vol, open, edits, NA, five, "base", NULL, active = open)
closed <- as.character(status$periode[as.character(status$status) == "actual"])
check("closed revenue stays on the plan", abs(sum(base$REV[base$periode %in% closed]) - sum(pnl$REV[pnl$periode %in% closed])) < 1)

param <- file.path(root, "drivers", "budget", "parametres-2026 to 2028.csv")
assum <- NULL
if (file.exists(param)) {
  raw <- utils::read.csv(param, stringsAsFactors = FALSE)
  names(raw) <- tolower(names(raw))
  assum <- fpa_assumptions_wide(raw)
}
widths <- stats::setNames(lapply(as.character(pnl$periode), function(p) five), as.character(pnl$periode))
cash_low <- fpa_shiny_cash_wc(fpa_shiny_cash_path(cash, base, low), base, low, widths, "low", closed, assum)
cash_high <- fpa_shiny_cash_wc(fpa_shiny_cash_path(cash, base, high), base, high, widths, "high", closed, assum)
at <- function(df) {
  i <- match("2028-02", as.character(df$periode))
  if (is.na(i)) return(NA_real_)
  suppressWarnings(as.numeric(df$cash_close[[i]]))
}
spread <- at(cash_high) - at(cash_low)
cat("SPREAD", round(spread), "\n")
check("February 2028 cash spread is finite", is.finite(spread) && spread > 0)
check("February 2028 cash spread stays under 300 million", is.finite(spread) && spread < 300e6)

cat("PASS", pass, "FAIL", fail, "\n")
quit(status = if (fail) 1 else 0)
