# Commentary: material rule, save, history, reload in a new process, queue, HTML.
# Run from the opensourcefpa-engine root: Rscript tests/check-commentary.R
# Writes only under tempfile. Does not read the factory folder.
source("tests/helpers.R", encoding = "UTF-8")
fpa_test_bootstrap()
options(fpa.lang = "fr")

fail <- 0L
pass <- 0L
say <- function(ok, msg) {
  if (ok) pass <<- pass + 1L else fail <<- fail + 1L
  cat(if (ok) "ok   " else "FAIL ", msg, "\n", sep = "")
}

var <- data.frame(
  periode = c("2026-03", "2026-03", "2026-03", "2026-03", "2026-03", "2026-11"),
  line_id = c("PAYROLL", "COGS", "REV", "EXCEP", "OPEX_OTHER", "PAYROLL"),
  actual = c(11500, 10100, 115, 2000, 11000, 20000),
  budget = c(10000, 10000, 100, 0, 10000, 10000),
  variance = c(1500, 100, 15, 2000, 1000, 10000),
  variance_pct = c(0.15, 0.01, 0.15, NA, 0.10, 1),
  price = NA_real_, volume = NA_real_, mix = NA_real_,
  rate = c(200, NA, NA, NA, NA, NA),
  headcount = c(1800, NA, NA, NA, NA, NA),
  unexplained = NA_real_,
  status = c("actual", "actual", "actual", "actual", "actual", "forecast"),
  stringsAsFactors = FALSE
)
volumes <- data.frame(
  periode = "2026-03", effectif = 12, effectif_budget = 10,
  cout_moyen = 1000, cout_moyen_budget = 900,
  stringsAsFactors = FALSE
)
budget <- data.frame(
  periode = c("2026-03", "2026-10"),
  functional_label = c("CASH", "REV"),
  montant = c(50000, 100),
  stringsAsFactors = FALSE
)
cash <- data.frame(periode = "2026-03", cash_close = 62000, stringsAsFactors = FALSE)

got <- fpa_commentary_material(var, "2026-03", pct = 0.10, abs_amt = 1000, volumes = volumes, budget = budget, cash = cash)
ids <- as.character(got$line_id)
say(identical(ids, c("PAYROLL", "OPEX_OTHER", "EXCEP", "CASH")), paste("material lines:", paste(ids, collapse = ",")))
say(grepl("15 %", got$auto_explanation[got$line_id == "PAYROLL"], fixed = TRUE), "payroll percent in the sentence")
say(grepl("+2", got$auto_explanation[got$line_id == "PAYROLL"], fixed = TRUE), "payroll headcount +2")
say(grepl("zéro", got$auto_explanation[got$line_id == "EXCEP"], fixed = TRUE), "zero budget has no percent")
say(!any(got$periode == "2026-11"), "forecast month stays out")
quiet <- fpa_commentary_material(var, "2026-10", pct = 0.10, abs_amt = 1000)
say(nrow(quiet) == 0L, "month with no rows is empty")
say(!fpa_commentary_cash_budget_month(budget, "2026-10"), "October has no cash budget line")
say(isTRUE(fpa_commentary_cash_budget_month(budget, "2026-03")), "March cash budget is seen")

below <- var[var$line_id == "REV", , drop = FALSE]
below$line_id <- "TAX"
below$variance <- 999
below$variance_pct <- 0.5
below$actual <- 1999
below$budget <- 1000
miss <- fpa_commentary_material(below, "2026-03", pct = 0.10, abs_amt = 1000)
say(nrow(miss) == 0L, "999 euros stays under the amount threshold")

tmp <- tempfile("fpa-cmt")
dir.create(tmp)
paths <- list(work = tmp)
seed <- fpa_commentary_settings_read(paths, list(commentary = list(pct = 0.08, abs = 500)))
say(abs(seed$pct_points - 8) < 1e-6 && abs(seed$abs - 500) < 1e-6, "config seeds the thresholds")
fpa_commentary_settings_write(paths, 12, 2500, "Direction")
side <- fpa_commentary_settings_read(paths, list(commentary = list(pct = 0.08, abs = 500)))
say(abs(side$pct_points - 12) < 1e-6 && abs(side$abs - 2500) < 1e-6, "sidecar wins over config")

row <- data.frame(
  period = "2026-03", line_item = "PAYROLL",
  actual = 11500, budget = 10000, variance_abs = 1500, variance_pct = 0.15,
  auto_explanation = got$auto_explanation[got$line_id == "PAYROLL"][[1]],
  q1_validation = "yes",
  q2_reason = paste0("Saison, embauche ", "h\u00f4tel"),
  q3_impact = "recurring", q4_action = "Geler les remplacements",
  submitted_at = "2026-11-23T11:00:00", user_label = "Direction",
  stringsAsFactors = FALSE
)
bad <- row
bad$q1_validation <- ""
say(!isTRUE(fpa_commentary_save(paths, bad)$ok), "empty answer is refused")
say(!file.exists(fpa_commentary_path(paths)), "refused answer writes nothing")
ok1 <- fpa_commentary_save(paths, row)
say(isTRUE(ok1$ok), "first save")
disk <- fpa_commentary_read(paths)
say(nrow(disk) == 1L && identical(disk$q3_impact[[1]], "recurring"), "one current row")
say(identical(disk$q2_reason[[1]], row$q2_reason), "accent survives the file")
long <- row
long$q2_reason <- paste(rep("a", 600), collapse = "")
long$q3_impact <- "one_off"
long$submitted_at <- "2026-11-23T11:05:00"
ok2 <- fpa_commentary_save(paths, long)
say(isTRUE(ok2$ok), "second save")
disk2 <- fpa_commentary_read(paths)
say(nrow(disk2) == 1L, "same period and line updates the row")
say(nchar(disk2$q2_reason[[1]]) == 500L, "reason clipped at 500")
hist <- fpa_commentary_read_history(paths)
say(nrow(hist) == 1L && grepl("h\u00f4tel", hist$q2_reason[[1]]), "previous version kept in history")
say(identical(hist$replaced_at[[1]], long$submitted_at), "history stamps the replacement")
queued <- fpa_commentary_queue(disk2)
say(nrow(queued) == 0L, "one-off leaves the queue")
back <- row
back$q3_impact <- "adjust"
back$q2_reason <- "Le tarif reste haut"
back$submitted_at <- "2026-11-23T11:06:00"
ok3 <- fpa_commentary_save(paths, back)
say(isTRUE(ok3$ok), "adjust save")
queued <- fpa_commentary_queue(fpa_commentary_read(paths))
say(nrow(queued) == 1L && identical(queued$line_item[[1]], "PAYROLL"), "adjust enters the queue")
html <- fpa_commentary_html(fpa_commentary_period(fpa_commentary_read(paths), "2026-03"), "2026-03", "Sample")
say(grepl("Le tarif reste haut", html, fixed = TRUE), "html contains the reason")
say(grepl("&lt;script&gt;", fpa_commentary_html(
  data.frame(line_item = "<script>", auto_explanation = "", actual = 1, budget = 1,
             variance_abs = 0, q2_reason = "", q3_impact = "", q4_action = "",
             stringsAsFactors = FALSE),
  "2026-03"
), fixed = TRUE), "html escapes markup")

reload <- file.path(tmp, "reload.R")
csv_arg <- deparse(normalizePath(fpa_commentary_path(paths), winslash = "/", mustWork = TRUE))
writeLines(c(
  sprintf("d <- utils::read.csv(%s, stringsAsFactors = FALSE, fileEncoding = 'UTF-8')", csv_arg),
  "cat(if (nrow(d) == 1L && d$q3_impact[[1]] == 'adjust') 'RELOAD_OK' else 'RELOAD_BAD')"
), reload, useBytes = TRUE)
rscript <- file.path(R.home("bin"), "Rscript.exe")
if (!file.exists(rscript)) rscript <- file.path(R.home("bin"), "x64", "Rscript.exe")
out <- system2(rscript, reload, stdout = TRUE, stderr = TRUE)
say(any(grepl("RELOAD_OK", out, fixed = TRUE)), paste("new process reads the file:", paste(out, collapse = " ")))

cat("pass ", pass, " fail ", fail, "\n", sep = "")
quit(status = if (fail) 1L else 0L)
