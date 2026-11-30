# Step 5. Load: cleaning and tables run here from the files in data/ (R/01_clean.R, R/02_tables.R), twice. The first run uses the amount claimed by the
# hospital (FKL47) and must return the frozen cost tables of the first engine (R/cost_parity.R against data/frozen/engine_cost_tables_fkl47.rds); the paper
# stops otherwise. The second run uses the amount verified by BPJS Kesehatan (FKL48), the amount of every cost figure of the paper. Reads data/*.rds;
# writes nothing. Result: A (list of tables), pt (one row per patient), CL (environment of the cleaned claims of the second run), REF, the old and the
# new cost figures and the checks of the qualitative statements about cost.
fix64 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x, "integer64")) as.numeric(x) else x
}
run_chain <- function(field) {                        # cleaning and tables for one cost amount; returns the environment of the run
  old <- options(arc.cost_field = field); on.exit(options(old))
  e <- new.env()
  sys.source("R/01_clean.R", envir = e)
  sys.source("R/02_tables.R", envir = e)
  e$A <- fix64(e$A)
  e
}
source("R/cost_parity.R")
REF <- readRDS("data/frozen/engine_cost_tables_fkl47.rds")
E47 <- run_chain("FKL47")
PAR <- check_cost_parity(E47$A, REF)
if (!all(PAR$ok)) stop("The cost code on FKL47 does not return the frozen tables of the engine: ", paste(PAR$object[!PAR$ok], collapse = ", "))
rm(E47)
CL <- run_chain("FKL48")
A <- CL$A

# The qualitative statements about cost were written on the claimed amount. They are checked here on the verified amount: when one stops
# being true, the render stops and names it.
tf24 <- A$tf_cost_year$tf_bil[A$tf_cost_year$yr == 2024] / A$tf_cost_year$all_thal_bil[A$tf_cost_year$yr == 2024]
top3 <- head(A$cost_setting$kategori[order(-A$cost_setting$total_bil_idr)], 3)
HOLDS <- c(
  "transfusion is a large cost component (at least a fifth of the spending of 2024)" = tf24 >= 0.2,
  "inpatient, outpatient and transfusion are the three largest cost blocks" = !any(top3 %in% "Splenektomi/limpa"),
  "the costliest 10 per cent of patients carry over half of the spending" = A$pareto$spend_share[A$pareto$top_pct == 10] > 50,
  "the mean cost per patient-year is above IDR 10 million in every year" = all(A$cost_per_pt$mean_cost_per_pt > 1e7))
if (!all(HOLDS)) stop("A statement of the paper no longer holds on the verified amount: ", paste(names(HOLDS)[!HOLDS], collapse = "; "))

# Every rupiah figure of the cost exhibits on the claimed amount (the frozen tables of the engine) and on the verified amount.
cost_figs <- function(T) {
  c(setNames(T$cost_year$total_bil_idr, paste0("Spend ", T$cost_year$yr, ", IDR bn")),
    setNames(T$tf_cost_year$tf_bil, paste0("Transfusion spend ", T$tf_cost_year$yr, ", IDR bn")),
    setNames(T$cost_per_pt$mean_cost_per_pt / 1e6, paste0("Mean cost per patient-year ", T$cost_per_pt$yr, ", IDR million")),
    setNames(T$cost_per_pt$p90_cost_per_pt / 1e6, paste0("90th percentile cost per patient-year ", T$cost_per_pt$yr, ", IDR million")),
    setNames(T$cost_setting$total_bil_idr, paste0("Spend 2015-2024, ", T$cost_setting$kategori, ", IDR bn")),
    setNames(T$pareto$spend_share, paste0("Share of spend, costliest ", T$pareto$top_pct, " per cent of patients, per cent")),
    "Total spend over all patients, IDR bn" = T$cost_total_bil, "Transfusion spend over all patients, IDR bn" = T$tf_cost_total_bil)
}
old_f <- cost_figs(REF); new_f <- cost_figs(A)[names(old_f)]
rel_chg <- abs(new_f - old_f) / pmax(abs(old_f), 1e-9)
if (anyNA(rel_chg)) stop("A cost figure of the verified amount has no counterpart in the frozen tables: ", paste(names(rel_chg)[is.na(rel_chg)], collapse = "; "))
