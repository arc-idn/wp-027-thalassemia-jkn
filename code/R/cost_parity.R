## ==========================================================================
## NCD-P-04  Parity of the cost tables on the CLAIMED amount (FKL47) with the frozen engine tables.
##
## Why this file exists. Editions 1 to 3 summed FKL47, the amount claimed by the hospital, first inside the database engine
## (run of 3 August 2026) and from edition 2 in R (R/01_clean.R, R/02_tables.R). From edition 4 every cost figure uses FKL48,
## the amount verified by BPJS Kesehatan. A switch of the amount is only safe if the same code, run on FKL47, still gives back
## the tables the engine made. The report therefore runs the cleaning and the tables twice, first on FKL47 and then on FKL48,
## and stops when the FKL47 run differs from the frozen tables in data/frozen/engine_cost_tables_fkl47.rds.
##
## Input : A47 = the list A made with option arc.cost_field = "FKL47"; REF = the frozen engine tables
##         (cost_year, tf_cost_year, cost_setting, cbg_top, cost_per_pt, pareto, cost_total_bil, tf_cost_total_bil and
##         pt_cost: pid, total_cost and tf_cost per patient).
## Output: a data frame (object, ok, detail), one row per table.
## ==========================================================================
check_cost_parity <- function(A47, REF) {
  num <- function(d) { d[] <- lapply(d, function(x) as.numeric(x)); d }
  cmp <- function(nm, key = NULL) {
    new <- as.data.frame(A47[[nm]]); old <- as.data.frame(REF[[nm]])
    if (!is.null(key)) { new <- new[match(old[[key]], new[[key]]), , drop = FALSE]; old <- old[, setdiff(names(old), key), drop = FALSE] }
    if (anyNA(match(names(old), names(new)))) return(data.frame(object = nm, ok = FALSE, detail = "column missing"))
    new <- num(new[, names(old), drop = FALSE]); old <- num(old)
    if (nrow(new) != nrow(old)) return(data.frame(object = nm, ok = FALSE, detail = paste(nrow(new), "rows against", nrow(old))))
    d <- mapply(function(a, b) { if (any(is.na(a) != is.na(b))) Inf else { i <- !is.na(a); if (!any(i)) 0 else max(abs(a[i] - b[i]) / pmax(1, abs(b[i]))) } }, new, old)
    data.frame(object = nm, ok = all(is.finite(d)) && max(d) < 1e-9, detail = paste("max relative difference", format(max(d), digits = 3)))
  }
  one <- function(nm) data.frame(object = nm, ok = isTRUE(all.equal(as.numeric(A47[[nm]]), as.numeric(REF[[nm]]))),
                                 detail = paste(A47[[nm]], "against", REF[[nm]]))
  pp <- merge(A47$pt[, c("pid", "total_cost", "tf_cost")], REF$pt_cost, by = "pid", suffixes = c("_new", "_old"))
  same <- function(a, b) identical(is.na(a), is.na(b)) && all(abs(a[!is.na(a)] - b[!is.na(b)]) < 1e-6)
  rbind(cmp("cost_year", "yr"), cmp("tf_cost_year", "yr"), cmp("cost_setting", "kategori"), cmp("cbg_top", "cbg"),
        cmp("cost_per_pt", "yr"), cmp("pareto", "top_pct"), one("cost_total_bil"), one("tf_cost_total_bil"),
        data.frame(object = "patient totals", ok = nrow(pp) == nrow(REF$pt_cost) && same(pp$total_cost_new, pp$total_cost_old) &&
                     same(pp$tf_cost_new, pp$tf_cost_old), detail = paste(nrow(pp), "patients")))
}
