## ============================================================================
## NCD-P-04  STEP 1: CLEANING (analysis/data/ -> thalassaemia claims and patients)
##
## Reads only files in analysis/data/ (made once by 00_extract.R) and builds:
##   th_claims   every FKRTL claim 2015-2024 of every thalassaemia patient (hospital claims)
##   mh          one row per contact: FKRTL claims that meet the case definition, a transfusion
##               package or a spleen procedure, plus FKTP claims coded D56-D58, with the member's
##               demographics attached
##   pt          one row per patient (all their contacts summarised)
##   genm        the general JKN membership (one record per person) used as comparison
##
## Sourced by the report (report_thalassemia_jkn.Rmd); can also be run on its own:
##   source("R/01_clean.R")  with analysis/ as the working directory.
##
## Every decision that shapes the numbers is in section 1 and is written out in
## words next to the code. Change it there, knit again, and every table follows.
##
## SQL semantics kept on purpose (the numbers were first made in PostgreSQL):
##   NULL is not FALSE: a test on a missing value is missing (NA), and a row is kept
##   only when the whole condition is TRUE; max/min/sum/bool_or ignore missing values.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(lubridate) })
DATA <- if (dir.exists("data")) "data" else "analysis/data"

## ---- 1. DECISIONS -------------------------------------------------------------

YEARS <- 2015:2024

# Case definition. A person is a patient when ANY hospital (FKRTL) claim of 2015-2024 carries
# D56 (thalassaemia), D57 (sickle-cell disorders) or D58 (other hereditary haemolytic anaemia):
#   (a) the field starts with D56-D58 in FKL15A, FKL16, FKL17A or FKL18 (FKL15A is empty in
#       2015-2016, so the diagnosis is read from all four fields); or
#   (b) the secondary diagnoses SDX contain D56-D58 (not glued to a letter before it).
# A primary-care (FKTP) contact counts when FKP15 starts with D56-D58.
TH_RX <- "^D5[678]"
SDX_TH <- "(^|[^A-Z])D5[678]"

# Procedure flags read from the INA-CBG text (FKL19A). The text exists only from 2017,
# so the transfusion and spleen series start in 2017.
TRANSFUSE_RX <- "TRANSFUSI"          # transfusion package ("PROSEDUR TRANSFUSI & TERAPI SUMSUM TULANG")
SPLEN_RX     <- "LIMPA|SPLEN"        # spleen procedure
CHRONIC_RX   <- "KRONIS KECIL"       # chronic-maintenance outpatient package (monitoring proxy)

# Cost field (edition 4, 8 Nov 2026; PI decision of 7 Nov 2026): FKL48, the amount VERIFIED by BPJS Kesehatan, kept when above
# zero. A claim whose verified amount is missing or not above zero is left out of every cost figure, as the first engine did with
# FKL47, the amount CLAIMED by the hospital (editions 1 to 3 summed FKL47). Unit IDR; weighted by PSTV15 and divided by 1e9 for billions.
# The report runs this script a second time on FKL47 (option arc.cost_field) to prove that the same code gives back the frozen
# engine tables before it switches to FKL48; the claimed and the verified amount stay on every claim as cost47 and cost48.
COST_FIELD <- getOption("arc.cost_field", "FKL48")
stopifnot(COST_FIELD %in% c("FKL47", "FKL48"))
pos_amount <- function(x) ifelse(!is.na(x) & x > 0, x, NA_real_)      # an amount counts only when it is above zero
# Diagnostic group: thalassaemia (D56) first, the other hereditary haemolytic anaemias (D57/D58) second.
RANK_LAB <- c("Talasemia (D56)", "Anemia hemolitik herediter lain (D57/D58)", "Lainnya")
glab <- function(r) ifelse(!is.na(r) & r >= 1 & r <= 2, RANK_LAB[r], "Lainnya")
grank_of <- function(code) ifelse(code %in% "D56", 1L, ifelse(code %in% c("D57", "D58"), 2L, 9L))

# Age bands, transfusion-intensity bands and the paediatric cut (patient level).
AGE_BREAKS  <- c(-Inf, 17, 39, 59, Inf);        AGE_LABELS  <- c("<18", "18-39", "40-59", ">=60")
AGE6_BREAKS <- c(-Inf, 4, 11, 17, 39, 59, Inf); AGE6_LABELS <- c("0-4", "5-11", "12-17", "18-39", "40-59", ">=60")

# Province lookup (Kemendagri code -> name, island).
prov_lu <- tibble::tribble(~prov, ~prov_name, ~island,
  11, "Aceh", "Sumatera", 12, "Sumatera Utara", "Sumatera", 13, "Sumatera Barat", "Sumatera", 14, "Riau", "Sumatera",
  15, "Jambi", "Sumatera", 16, "Sumatera Selatan", "Sumatera", 17, "Bengkulu", "Sumatera", 18, "Lampung", "Sumatera",
  19, "Kep. Bangka Belitung", "Sumatera", 21, "Kepulauan Riau", "Sumatera", 31, "DKI Jakarta", "Jawa",
  32, "Jawa Barat", "Jawa", 33, "Jawa Tengah", "Jawa", 34, "DI Yogyakarta", "Jawa", 35, "Jawa Timur", "Jawa", 36, "Banten", "Jawa",
  51, "Bali", "Bali-Nusra", 52, "Nusa Tenggara Barat", "Bali-Nusra", 53, "Nusa Tenggara Timur", "Bali-Nusra",
  61, "Kalimantan Barat", "Kalimantan", 62, "Kalimantan Tengah", "Kalimantan", 63, "Kalimantan Selatan", "Kalimantan",
  64, "Kalimantan Timur", "Kalimantan", 65, "Kalimantan Utara", "Kalimantan", 71, "Sulawesi Utara", "Sulawesi",
  72, "Sulawesi Tengah", "Sulawesi", 73, "Sulawesi Selatan", "Sulawesi", 74, "Sulawesi Tenggara", "Sulawesi",
  75, "Gorontalo", "Sulawesi", 76, "Sulawesi Barat", "Sulawesi", 81, "Maluku", "Maluku-Papua", 82, "Maluku Utara", "Maluku-Papua",
  91, "Papua Barat", "Maluku-Papua", 94, "Papua", "Maluku-Papua", 95, "Papua Barat Daya", "Maluku-Papua",
  96, "Papua Selatan", "Maluku-Papua", 97, "Papua Tengah", "Maluku-Papua", 98, "Papua Pegunungan", "Maluku-Papua")

## ---- 2. helpers with SQL semantics ---------------------------------------------
btrim <- function(x) sub(" +$", "", sub("^ +", "", x))                 # SQL trim(): spaces only
rx <- function(x, p) ifelse(is.na(x), NA, grepl(p, x))                 # NA stays NA, like SQL ~
or3 <- function(...) Reduce(function(a, b) ifelse(a %in% TRUE | b %in% TRUE, TRUE, ifelse(is.na(a) | is.na(b), NA, FALSE)), list(...))
left_n <- function(x, n) substr(x, 1, n)
code3 <- function(x) toupper(left_n(btrim(x), 3))                      # upper(left(trim(x), 3))
mxn <- function(x) if (all(is.na(x))) x[NA_integer_][1] else max(x, na.rm = TRUE)   # SQL max()
mnn <- function(x) if (all(is.na(x))) x[NA_integer_][1] else min(x, na.rm = TRUE)   # SQL min()

# Is a coded diagnosis field a D56-D58 code? (tested on the upper-cased, untrimmed text, as in the first engine)
dx_hit <- function(x) rx(toupper(x), TH_RX)
th_dx_bool <- function(d) or3(dx_hit(d$FKL15A), dx_hit(d$FKL16), dx_hit(d$FKL17A), dx_hit(d$FKL18), rx(toupper(d$SDX), SDX_TH))
nc <- function(x) ifelse(grepl(TH_RX, code3(x)), code3(x), NA_character_)   # 3-character code when it is D56-D58
sdx_code <- function(sdx) { u <- toupper(sdx); m <- regexpr("D5[678]", u); ifelse(m > 0, substr(u, m, m + 2), NA_character_) }
th_dx_code <- function(d) dplyr::coalesce(nc(d$FKL15A), nc(d$FKL16), nc(d$FKL17A), nc(d$FKL18), sdx_code(d$SDX))

## ---- 3. HOSPITAL CLAIMS: who is a patient, and which claims count ------------------
fkrtl_raw <- readRDS(file.path(DATA, "fkrtl_th_claims.rds"))
if (!"FKL48" %in% names(fkrtl_raw))
  stop("data/fkrtl_th_claims.rds has no FKL48 column (the extract of 10 Oct 2026 held FKL47 only). Run R/00_extract.R step 1 ",
       "(Sys.setenv(ARC_EXTRACT_STEPS = \"1\"), password in the console only), see README.md section 2.")
fkrtl_raw <- fkrtl_raw[fkrtl_raw$year %in% YEARS, ]
fkrtl_raw$th_hit <- th_dx_bool(fkrtl_raw) %in% TRUE
thpid <- unique(fkrtl_raw$PSTV01[fkrtl_raw$th_hit])        # people with a D56-D58 FKRTL claim
th_claims <- fkrtl_raw[fkrtl_raw$PSTV01 %in% thpid, ]      # all their FKRTL claims
rm(fkrtl_raw)

th_claims$tf    <- rx(toupper(th_claims$FKL19A), TRANSFUSE_RX)
th_claims$splen <- rx(toupper(th_claims$FKL19A), SPLEN_RX)
th_claims$chr   <- rx(toupper(th_claims$FKL19A), CHRONIC_RX)
th_claims$thal_strict <- or3(th_claims$th_hit, th_claims$tf)
keep <- or3(th_claims$th_hit, th_claims$tf, th_claims$splen) %in% TRUE   # claim is a thalassaemia contact
sel <- th_claims[keep, ]
fkrtl_mh <- transmute(sel, pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), birth = as.Date(PSTV03),
    seg = as.integer(PSTV08), kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10),
    dyear = as.integer(PSTV18), yr = as.integer(year), src = "FKRTL",
    lvl = ifelse(FKL10 %in% 2, "fkrtl_inp", "fkrtl_out"), d = as.Date(FKL03), dis = as.Date(FKL04),
    cost = pos_amount(.data[[COST_FIELD]]), cost47 = pos_amount(FKL47), cost48 = pos_amount(FKL48), fkl14 = as.integer(FKL14), own = as.integer(FKL07),
    htype = as.integer(FKL09), poli = as.integer(FKL11), cbg = toupper(btrim(FKL19A)),
    code = th_dx_code(sel), thal_strict = thal_strict, tf = tf, splen = splen,
    chr = ifelse(chr %in% TRUE, "chr", NA_character_))

## ---- 4. PRIMARY-CARE CLAIMS ----------------------------------------------------
fktp_all <- readRDS(file.path(DATA, "fktp_th_claims.rds"))
fktp_raw <- fktp_all
fktp_raw$yr <- as.integer(format(fktp_raw$date_kap, "%Y"))
fktp_raw <- fktp_raw[fktp_raw$yr %in% YEARS & grepl(TH_RX, code3(fktp_raw$FKP15)) %in% TRUE, ]
fktp_mh <- transmute(fktp_raw, pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), birth = as.Date(PSTV03),
    seg = as.integer(PSTV08), kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10),
    dyear = NA_integer_, yr = yr, src = "FKTP", lvl = "fktp", d = as.Date(date_kap), dis = as.Date(date_kap),
    cost = NA_real_, cost47 = NA_real_, cost48 = NA_real_, fkl14 = NA_integer_, own = NA_integer_, htype = NA_integer_, poli = NA_integer_,
    cbg = NA_character_, code = code3(FKP15), thal_strict = TRUE, tf = FALSE, splen = FALSE, chr = NA_character_)
FKTP_TABLES <- sort(unique(fktp_all$source_table))

mh <- bind_rows(fkrtl_mh, fktp_mh)
mh$grank <- grank_of(mh$code)
mhpid <- unique(mh$pid)

## ---- 5. PATIENTS: one row per person ---------------------------------------------
cnt <- function(x) sum(x %in% TRUE)       # count(*) FILTER (WHERE x): NA does not count
pt <- mh |> group_by(pid) |>
  summarise(w = mxn(w), sex = mxn(sex), birth = mnn(birth), seg = mxn(seg), kelas = mxn(kelas), prov = mxn(prov),
    kab = mxn(kab), dyear = mxn(dyear), first_yr = min(yr), last_yr = max(yr),
    n_fktp = sum(lvl == "fktp"), n_rjtl = sum(lvl == "fkrtl_out"), n_ritl = sum(lvl == "fkrtl_inp"),
    n_tf = cnt(tf), n_splen = cnt(splen), n_chr = sum(chr %in% "chr"),
    any_tf = if (all(is.na(tf))) NA else any(tf, na.rm = TRUE),
    any_splen = if (all(is.na(splen))) NA else any(splen, na.rm = TRUE),
    total_cost = if (all(is.na(cost))) NA_real_ else sum(cost, na.rm = TRUE),
    tf_cost = if (!any(tf %in% TRUE) || all(is.na(cost[tf %in% TRUE]))) NA_real_ else sum(cost[tf %in% TRUE], na.rm = TRUE),
    primary_rank = min(grank), .groups = "drop")
pt <- pt |> mutate(across(c(any_tf, any_splen), ~ coalesce(.x, FALSE)))
pt <- pt |> mutate(grp = factor(glab(primary_rank), levels = RANK_LAB),
  age = first_yr - year(birth), age = ifelse(age < 0 | age > 110, NA, age),
  age_kat = cut(age, AGE_BREAKS, labels = AGE_LABELS),
  age_kat6 = cut(age, AGE6_BREAKS, labels = AGE6_LABELS),
  paed = ifelse(!is.na(age) & age < 18, "Anak (<18)", "Dewasa (>=18)"),
  sex_lab = recode(sex, `1` = "Laki-laki", `2` = "Perempuan", .default = "Tidak diketahui"),
  seg_lab = recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU", .default = "Missing"),
  pbi = case_when(seg %in% c(2, 3) ~ "PBI (Disubsidi)", seg %in% c(1, 4, 5) ~ "Non-PBI", TRUE ~ "Missing"),
  kelas_lab = recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III", .default = "Missing"),
  # transfusion-dependency band over the whole observed span (number of transfusion claims)
  tf_intensity = case_when(!any_tf ~ "Tanpa transfusi (terekam)",
                           n_tf >= 1 & n_tf <= 3 ~ "Transfusi jarang (1-3 total)",
                           TRUE ~ "Transfusi berulang (>=4 total)"),
  visits_total = coalesce(n_fktp, 0L) + coalesce(n_rjtl, 0L) + coalesce(n_ritl, 0L),
  any_inp = n_ritl > 0, any_fktp = n_fktp > 0, any_fkrtl = (n_rjtl + n_ritl) > 0)
pt <- as.data.frame(pt)

## ---- 6. COMPARISON: the general JKN membership ------------------------------------
# One record per person (latest membership year), counted and weighted by segment x province x sex x class x age.
genm <- readRDS(file.path(DATA, "member_latest.rds"))
members <- readRDS(file.path(DATA, "member_th.rds"))
members <- members[members$PSTV01 %in% mhpid, ]
ref_counts <- readRDS(file.path(DATA, "ref_counts.rds"))
message(sprintf("01_clean: %d patients, %d contacts", nrow(pt), nrow(mh)))
