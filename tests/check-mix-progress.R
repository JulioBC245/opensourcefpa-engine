# SPDX-License-Identifier: AGPL-3.0-or-later
source('tests/helpers.R', encoding='UTF-8')
fpa_test_bootstrap()
pass <- 0L
check <- function(ok, label) { stopifnot(isTRUE(ok)); pass <<- pass + 1L; cat('PASS', label, '\n') }
# Deterministic six-lever response at the reported projection. The same scenario
# adapter can be run by the archived objective solver for the regression comparison.
original_run <- fpa_scenario_run
fpa_scenario_run <- function(config_path, base_values, deltas=list(), line_deltas=list(), keys=NULL, horizon_months=NULL) {
  budget <- getOption('fpa.run_budget')
  if (is.environment(budget)) {
    key <- fpa_run_budget_key(config_path,deltas,line_deltas,horizon_months)
    if (exists(key,budget$cache,inherits=FALSE)) return(budget$cache[[key]])
    if (budget$n >= budget$cap) return(NULL)
    budget$n <- budget$n + 1L
  }
  val <- function(x,n) if (is.null(x[[n]])) 0 else x[[n]]
  v <- 370959461 + 4000000*val(line_deltas,'REV') - 900000*val(deltas,'dso') +
    700000*val(deltas,'dpo') - 600000*val(deltas,'dio') -
    2000000*val(deltas,'cout.variable.pct') - 3000000*val(line_deltas,'COGS')
  res <- list(cash=data.frame(periode='2026-12',cash_close=v))
  if (is.environment(budget)) budget$cache[[key]] <- res
  res
}
lev <- function(id,kind,min,max,step) list(id=id,kind=kind,min=min,max=max,step=step)
pool <- list(lev('REV','line',-20,20,1),lev('dso','assum',-21,21,7),
  lev('dpo','assum',-21,21,7),lev('dio','assum',-21,21,7),
  lev('cout.variable.pct','assum',-5,5,1),lev('COGS','line',-20,20,1))
ticks <- integer()
got <- fpa_impact_search('fixture',list(),NULL,pool,375000000,'cash_ye','2026-12',
  tol=750000,progress=function(d,t) ticks <<- c(ticks,d))
check(length(got$mixes)>0 && abs(got$value-375000000)<=750000,'+1.1 percent target returns a checked near-target mix')
check(got$runs<=20 && all(diff(ticks)>=0) && any(ticks>0 & ticks<20),'bounded monotonic real-run progress')
check(length(got$tested)==6 && !length(got$skipped),'all six tested levers are identified honestly')
fpa_scenario_run_helpful <- fpa_scenario_run
fpa_scenario_run <- function(...) {
  r <- fpa_scenario_run_helpful(...)
  if (!is.null(r)) r$cash$cash_close <- 370959461
  r
}
flat <- fpa_impact_search('flat',list(),NULL,pool,375000000,'cash_ye','2026-12')
check(!length(flat$mixes) && length(flat$unhelpful)==6 && !length(flat$skipped),'inert probes are not mislabeled untested')
fpa_scenario_run <- fpa_scenario_run_helpful
# Optional archived source, never copied onto main. Set FPA_V0313 to its engine/R folder.
archive <- Sys.getenv('FPA_V0313')
if (nzchar(archive)) {
  old <- new.env(parent=globalenv())
  sys.source(file.path(archive,'fpa-objectif.R'),old)
  oldgot <- old$fpa_objectif_auto('fixture',list(),NULL,pool,375000000,'cash_ye','2026-12',tol=750000)
  check(length(oldgot$mixes)>0 && abs(got$value-375000000)<=abs(oldgot$mixes[[1]]$gap)+750000,
    'near-target coverage retained versus archived v0.3.13 solver')
}
fpa_scenario_run <- original_run
cat('PASS',pass,'FAIL 0\n')
