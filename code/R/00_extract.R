## ============================================================================
## NCD-P-04  STEP 0: EXTRACT (database -> analysis/data/)       the analysis server only
##
## Copies the raw rows this analysis needs out of the BPJS Kesehatan sample database (BPJS_DB_NAME)
## (schema `reguler`, the ~1% household sample of BPJS Kesehatan) into
## analysis/data/. Nothing here decides who is a thalassaemia patient, how a patient
## is counted or what a cost is: those decisions live in 01_clean.R and
## 02_tables.R, which run from the files below without the database.
## Run this again only when the source database changes.
##
##   Rscript analysis/R/00_extract.R
##   Password: libpq reads ~/.pgpass or the PGPASSWORD variable (never written here).
##
## Edition 4 (8 Nov 2026): every cost figure of the report is on the VERIFIED amount FKL48 (verified by BPJS Kesehatan),
## where editions 1 to 3 used FKL47 (the amount CLAIMED by the hospital). The extract of 10 Oct 2026 held FKL47 only, so the
## hospital claims are read again with BOTH amounts. Only the claims file has to be re-read; the other four files do not
## change. Run step 1 alone (from analysis/, password in the console only):
##     Sys.setenv(ARC_EXTRACT_STEPS = "1"); source("R/00_extract.R")
## Expected, from the extract of 10 Oct 2026: 946 patients with a D56-D58 hospital claim, 54,371 hospital claims, FKL47 above
## zero on all of them and summing to 109,439,676,511 rupiah. Step 1 stops if the three differ (ARC_ALLOW_DRIFT=1 continues
## after a data refresh; report the new counts to the PI). All statements are SELECTs inside one read-only snapshot.
##
## Files written (raw columns keep their BPJS names):
##   fkrtl_th_claims.rds   EVERY FKRTL claim 2015-2024 of every person who has D56, D57 or D58
##                         anywhere in FKL15A, FKL16, FKL17A, FKL18 or SDX (a wide net
##                         around the case definition, so the definition can be changed),
##                         with FKL47 (claimed) and FKL48 (verified) side by side
##   fktp_th_claims.rds    FKTP claims (all 7 FKTP tables) whose FKP15 contains D56, D57 or D58
##   member_th.rds         every membership row of the people in the two files above
##   member_latest.rds     JKN members (latest record per person), counted and weighted by
##                         segment x province x sex x class x age in 2024
##   ref_counts.rds        two counts over the whole sample (members, people with any FKRTL claim)
## The person ID is a large integer stored as double; it is carried as text so no digit is lost.
## ============================================================================
suppressPackageStartupMessages({ library(DBI); library(RPostgres) })
DATA <- if (dir.exists("analysis")) "analysis/data" else "data"
dir.create(DATA, showWarnings = FALSE)

# Steps (a comma list in ARC_EXTRACT_STEPS, default all): 1 hospital claims, 2 primary-care claims, 3 membership rows of the
# patients, 4 general membership table, 5 reference counts. Steps 3 and 4 do not depend on a step run in the same call: they
# read the files of steps 1 and 2 from DATA when those steps are skipped.
STEPS <- strsplit(Sys.getenv("ARC_EXTRACT_STEPS", "1,2,3,4,5"), ",")[[1]]

con <- dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"), port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"))
q <- function(sql) dbGetQuery(con, sql)
save_data <- function(x, name) { saveRDS(x, file.path(DATA, name)); message(sprintf("%-22s %9d rows", name, nrow(x))); invisible(x) }
# One read-only snapshot for the whole run: nothing can be written to the database, and every file is read at the same instant.
dbExecute(con, "BEGIN TRANSACTION ISOLATION LEVEL REPEATABLE READ READ ONLY")

# People with D56-D58 on any FKRTL claim 2015-2024 (wide net): the same test as the extract of 10 Oct 2026, as a subquery.
TH_PEOPLE <- "SELECT DISTINCT (\"PSTV01\"::bigint)::text AS pid FROM reguler.fkrtl
  WHERE year BETWEEN 2015 AND 2024
    AND upper(concat_ws(' ', \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\", \"SDX\")) ~ 'D5[678]'"
fktp_tables <- q("SELECT table_name FROM information_schema.tables
                  WHERE table_schema = 'reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name

## ---- 1. hospital claims of those people, with FKL47 (claimed) and FKL48 (verified) -------------------------------------
if ("1" %in% STEPS) {
  message("1/5 hospital claims")
  claims <- q(paste0("WITH th_people AS (", TH_PEOPLE, ")
  SELECT (f.\"PSTV01\"::bigint)::text AS \"PSTV01\", f.\"PSTV15\", f.\"PSTV05\", f.\"PSTV03\", f.\"PSTV08\", f.\"PSTV07\",
         f.\"PSTV09\", f.\"PSTV10\", f.\"PSTV18\", f.year,
         f.\"FKL03\", f.\"FKL04\", f.\"FKL05\", f.\"FKL06\", f.\"FKL07\", f.\"FKL09\", f.\"FKL10\", f.\"FKL11\", f.\"FKL14\",
         f.\"FKL15A\", f.\"FKL16\", f.\"FKL17A\", f.\"FKL18\", f.\"SDX\", f.\"FKL19A\",
         f.\"FKL25\", f.\"FKL26\", f.\"FKL28\", f.\"FKL47\", f.\"FKL48\"::float8 AS \"FKL48\", f.\"FKP02\"
  FROM reguler.fkrtl f JOIN th_people p ON (f.\"PSTV01\"::bigint)::text = p.pid
  WHERE f.year BETWEEN 2015 AND 2024
  ORDER BY 1, f.year, f.\"FKL03\", f.\"FKL47\""))
  n_pid <- length(unique(claims$PSTV01)); n_row <- nrow(claims); sum47 <- sum(claims$FKL47, na.rm = TRUE)
  message(sprintf("   %s patients, %s claims; FKL47 above zero on %s claims, sum %s (expected 946, 54,371, 54,371, 109,439,676,511)",
                  format(n_pid, big.mark = ","), format(n_row, big.mark = ","),
                  format(sum(claims$FKL47 > 0, na.rm = TRUE), big.mark = ","), format(sum47, big.mark = ",", scientific = FALSE)))
  message(sprintf("   FKL48 above zero on %s claims, sum %s, missing on %s, zero or negative on %s",
                  format(sum(claims$FKL48 > 0, na.rm = TRUE), big.mark = ","), format(sum(claims$FKL48, na.rm = TRUE), big.mark = ",", scientific = FALSE),
                  format(sum(is.na(claims$FKL48)), big.mark = ","), format(sum(claims$FKL48 <= 0, na.rm = TRUE), big.mark = ",")))
  if ((n_pid != 946 || n_row != 54371 || sum47 != 109439676511) && Sys.getenv("ARC_ALLOW_DRIFT") != "1") {
    dbExecute(con, "ROLLBACK"); dbDisconnect(con)
    stop("Counts differ from the extract of 10 Oct 2026 (", n_pid, " patients, ", n_row, " claims, FKL47 sum ", sum47, "). ",
         "Report this to the PI; set ARC_ALLOW_DRIFT=1 only after a data refresh has been confirmed.")
  }
  if (!any(claims$FKL48 > 0, na.rm = TRUE)) { dbExecute(con, "ROLLBACK"); dbDisconnect(con); stop("FKL48 is empty in every claim; do not continue.") }
  save_data(claims, "fkrtl_th_claims.rds"); rm(claims)
}

## ---- 2. primary-care claims coded D56-D58 (all 7 FKTP tables) ----------------------------------------------------------
if ("2" %in% STEPS) {
  message("2/5 primary-care claims")
  fktp <- do.call(rbind, lapply(fktp_tables, function(tb) q(sprintf("
  SELECT '%1$s' AS source_table, (\"PSTV01\"::bigint)::text AS \"PSTV01\", \"PSTV15\", \"PSTV05\", \"PSTV03\", \"PSTV08\",
         \"PSTV07\", \"PSTV09\", \"PSTV10\", date_kap, \"FKP15\"
  FROM reguler.%1$s WHERE upper(\"FKP15\") ~ 'D5[678]'", tb))))
  save_data(fktp, "fktp_th_claims.rds"); rm(fktp)
}

## ---- 3. membership rows of every person in the two claims files ---------------------------------------------------------
if ("3" %in% STEPS) {
  message("3/5 membership rows of the patients")
  people <- unique(c(readRDS(file.path(DATA, "fkrtl_th_claims.rds"))$PSTV01, readRDS(file.path(DATA, "fktp_th_claims.rds"))$PSTV01))
  stopifnot(all(grepl("^[0-9]+$", people)))                      # person IDs are digits only: safe to write into the query
  save_data(q(paste0("
  SELECT (m.\"PSTV01\"::bigint)::text AS \"PSTV01\", m.member_year, m.\"PSTV09\", m.\"PSTV10\", m.\"PSTV13\", m.\"PSTV14\"
  FROM reguler.member m WHERE (m.\"PSTV01\"::bigint)::text IN ('", paste(people, collapse = "','"), "')")),
    "member_th.rds")
}

## ---- 4. reference population: one record per person (latest membership year), age in 2024 -------------------------------
if ("4" %in% STEPS) {
  message("4/5 general membership")
  save_data(q("
  SELECT seg, prov, sex, kelas, age, count(*)::int AS n, sum(w) AS w
  FROM (SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text)
          \"PSTV08\"::int seg, \"PSTV09\"::int prov, \"PSTV05\"::int sex, \"PSTV07\"::int kelas,
          (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age, \"PSTV15\"::numeric w
        FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST) z
  GROUP BY 1, 2, 3, 4, 5"),
    "member_latest.rds")
}

## ---- 5. two counts over the whole sample ---------------------------------------------------------------------------------
if ("5" %in% STEPS) {
  message("5/5 reference counts")
  save_data(q("
  SELECT (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member)::float8 AS member_cohort,
         (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl)::float8 AS any_fkrtl_claim"),
    "ref_counts.rds")
}

# Close the snapshot and the connection at the END of the script (an on.exit() at the top level of a script fires at once).
dbExecute(con, "COMMIT")
dbDisconnect(con)
files <- list.files(DATA, "\\.rds$", full.names = TRUE)
writeLines(c(paste("# Extract log,", format(Sys.time(), "%Y-%m-%d %H:%M"), "(steps run:", paste(STEPS, collapse = ","), ")"), "",
             "| file | rows | MB | md5 |", "|---|---|---|---|",
             sprintf("| %s | %d | %.1f | %s |", basename(files), vapply(files, function(f) nrow(readRDS(f)), 1L),
                     file.size(files) / 1e6, tools::md5sum(files))),
           file.path(DATA, "EXTRACT_LOG.md"))
message("done")
