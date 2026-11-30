## ============================================================================
## NCD-P-04  STEP 2: TABLES (mh + pt + th_claims -> list A)
##
## Needs the objects made by 01_clean.R. Builds every number the report shows
## into one list, A, organised by the report's pillars (A prevalence ... I equity).
## The report reads A$<name>. "wt" columns are weighted by PSTV15 (national
## projection); "raw" columns are sample counts.
##
## Rounding: pg_round() rounds halves away from zero, as the original PostgreSQL
## engine did for numeric values; round() (R) rounds halves to even and is kept
## where the original engine rounded a double or rounded in R.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })

pg_round <- function(x, digits = 0) sign(x) * floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
wsum <- function(w) if (length(w) == 0 || all(is.na(w))) NA_real_ else pg_round(sum(w, na.rm = TRUE))
q_type7 <- function(x, p) { x <- x[!is.na(x)]; if (!length(x)) NA_real_ else unname(quantile(x, p, type = 7)) }  # = percentile_cont
rnum <- function(x) as.numeric(x)
cnt <- function(x) sum(x %in% TRUE)                                   # count(*) FILTER (WHERE x)
pgmean <- function(x, digits = 1) pg_round(mean(x), digits)           # round(avg(x)::numeric, digits)
pcost <- function(cost, w) sum(cost * w, na.rm = TRUE)                # sum(cost * w): missing rows are skipped
fkrtl <- mh[mh$src == "FKRTL", ]

A <- list()
A$meta <- list(built = as.character(Sys.time()),
  source = "the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def = "Pasien = >=1 klaim D56 (talasemia) / D57 (sickle-cell) / D58 (hemolitik herediter lain) pada FKL15A/16/17A/18/SDX (FKRTL) atau FKP15 (FKTP). FKL15A KOSONG 2015-2016 -> di-COALESCE dgn FKL16/17A/18/SDX.",
  tf_def = "Transfusi terdeteksi via INA-CBG 'PROSEDUR TRANSFUSI & TERAPI SUMSUM TULANG' (FKL19A). String deskriptif hanya tersedia sejak 2017 -> seri transfusi = 2017-2024 (proxy beban transfusi).",
  years = "2015-2024", weight = "PSTV15 (proyeksi nasional)", rank_lab = RANK_LAB,
  mh_rows = nrow(mh), mh_pids = length(mhpid), case_pids = length(thpid), fktp_tabs = FKTP_TABLES)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
A$cohort_flow <- data.frame(
  member_cohort = ref_counts$member_cohort, any_fkrtl_claim = ref_counts$any_fkrtl_claim,
  thal_dx_pts = n_distinct(mh$pid[(mh$thal_strict %in% TRUE) & mh$src == "FKRTL" & !is.na(mh$code)]),
  tf_pts = n_distinct(mh$pid[mh$tf %in% TRUE]),
  fktp_thal_pts = n_distinct(mh$pid[mh$src == "FKTP"]),
  analytic_cohort = length(mhpid))

## ---- case-definition sensitivity (F3): which field carries the dx ----------
npid <- function(flag) n_distinct(th_claims$PSTV01[flag %in% TRUE])
A$casedef_sens <- data.frame(
  fkl15a = npid(dx_hit(th_claims$FKL15A)), fkl16 = npid(dx_hit(th_claims$FKL16)),
  fkl17a = npid(dx_hit(th_claims$FKL17A)), fkl18 = npid(dx_hit(th_claims$FKL18)),
  sdx = npid(rx(toupper(th_claims$SDX), SDX_TH)), any_field = npid(th_claims$th_hit))

A$strata_patient <- pt |> count(grp, wt = w, name = "weighted") |>
  left_join(count(pt, grp, name = "raw"), by = "grp") |>
  mutate(pct_w = round(100 * weighted / sum(weighted), 1)) |> arrange(desc(weighted))

## ---- PILLAR A: prevalence / incidence / geo --------------------------------
vr <- mh |> group_by(pid, yr) |> summarise(w = mxn(w), grank = min(grank), .groups = "drop")
A$prev_year <- vr |> group_by(yr, grank) |> summarise(raw_pts = n(), wt_pts = wsum(w), .groups = "drop") |>
  arrange(yr, grank) |> mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts = sum(raw_pts), wt_pts = sum(wt_pts), .groups = "drop")
A$incidence <- pt |> filter(first_yr >= 2016) |> count(first_yr, wt = w, name = "wt_new") |>
  left_join(count(filter(pt, first_yr >= 2016), first_yr, name = "raw_new"), by = "first_yr") |> rename(yr = first_yr)
A$geo_prov <- pt |> count(prov, wt = w, name = "wt_pts") |> left_join(count(pt, prov, name = "raw_pts"), by = "prov") |>
  left_join(prov_lu, by = "prov") |> mutate(prov_name = coalesce(prov_name, "Tidak diketahui"),
  island = coalesce(island, "Tidak diketahui"), pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island != "Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts = sum(wt_pts), raw_pts = sum(raw_pts), .groups = "drop") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, !is.na(kab)), kab, name = "raw_pts"), by = "kab") |> arrange(desc(wt_pts))
## stable cohort (debias accrual): people seen in 2016 or earlier AND in 2023 or later
fl <- mh |> group_by(pid) |> summarise(fy = min(yr), ly = max(yr), .groups = "drop")
st <- fl$pid[fl$fy <= 2016 & fl$ly >= 2023]
A$stable_prev <- mh |> filter(pid %in% st) |> group_by(pid, yr) |> summarise(w = mxn(w), .groups = "drop") |>
  group_by(yr) |> summarise(raw_pts = n(), wt_pts = wsum(w), .groups = "drop") |> arrange(yr)
A$stable_n <- length(st)
## age-sex pyramid (from pt, one row per person)
A$age_sex <- pt |> filter(!is.na(age_kat6), sex %in% c(1, 2)) |>
  count(age_kat6, sex_lab, wt = w, name = "wt") |>
  left_join(count(filter(pt, !is.na(age_kat6), sex %in% c(1, 2)), age_kat6, sex_lab, name = "raw"),
            by = c("age_kat6", "sex_lab"))
A$paed_share <- pt |> filter(!is.na(paed)) |> count(paed, wt = w, name = "wt") |>
  left_join(count(filter(pt, !is.na(paed)), paed, name = "raw"), by = "paed") |>
  mutate(pct = round(100 * wt / sum(wt), 1))

## ---- THEME: transfusion dependency (proxy) ---------------------------------
# patients with any transfusion per year (2017+, when the CBG text exists)
A$tf_prev_year <- mh |> filter(tf %in% TRUE) |> group_by(pid, yr) |> summarise(w = mxn(w), .groups = "drop") |>
  filter(yr >= 2017) |> group_by(yr) |> summarise(raw_pts = n(), wt_pts = wsum(w), .groups = "drop") |> arrange(yr)
# transfusion episodes (claims) per year and per transfused patient
A$tf_sess_year <- fkrtl |> filter(yr >= 2017) |> group_by(yr) |>
  summarise(raw_sess = cnt(tf), wt_sess = if (cnt(tf) == 0) NA_real_ else pg_round(sum(w[tf %in% TRUE])),
            raw_pts = n_distinct(pid[tf %in% TRUE]), .groups = "drop") |> arrange(yr) |>
  mutate(sess_per_pt = round(raw_sess / pmax(raw_pts, 1), 1))
# transfusion episodes per patient-year (transfusion-burden proxy)
sy <- fkrtl |> filter(yr >= 2017) |> group_by(pid, yr) |> summarise(w = mxn(w), nt = cnt(tf), .groups = "drop")
band_lab <- c("1-5 (sesekali)", "6-12 (~tiap bulan)", "13-25 (~tiap 2-4 mgg)", "26+ (sangat sering)")
A$tf_per_ptyr <- sy |> filter(nt > 0) |>
  mutate(band = case_when(nt >= 1 & nt <= 5 ~ band_lab[1], nt >= 6 & nt <= 12 ~ band_lab[2],
                          nt >= 13 & nt <= 25 ~ band_lab[3], TRUE ~ band_lab[4])) |>
  count(band, name = "n_ptyr") |> arrange(match(band, c(band_lab[1], band_lab[3], band_lab[4], band_lab[2]))) |> as.data.frame()
A$tf_per_ptyr_summary <- sy |> filter(nt > 0) |>
  summarise(mean_tf = pgmean(nt, 1), median_tf = q_type7(nt, .5), p90_tf = q_type7(nt, .9)) |> as.data.frame()
# transfusion-dependent = patient-year with >= 8 transfusion episodes (proxy threshold, about monthly or more)
A$tf_dependent_year <- sy |> group_by(yr) |>
  summarise(raw_dep = sum(nt >= 8), wt_dep = if (any(nt >= 8)) pg_round(sum(w[nt >= 8])) else NA_real_,
            raw_anytf = sum(nt > 0), .groups = "drop") |> arrange(yr) |>
  mutate(pct_dep_of_tf = round(100 * raw_dep / pmax(raw_anytf, 1), 1))
A$tf_ever <- list(n_pts = nrow(pt), ever_tf = sum(pt$any_tf), ever_tf_pct = round(100 * mean(pt$any_tf), 1),
  ever_tf_wt = round(sum(pt$w[pt$any_tf])))
# transfusion continuity: days between consecutive transfusion claims of the same person
tfd <- mh |> filter(tf %in% TRUE, !is.na(d)) |> arrange(pid, d) |> group_by(pid) |>
  mutate(gap = as.numeric(d - lag(d))) |> ungroup() |> filter(!is.na(gap), gap >= 0)
A$tf_gap <- data.frame(n_gaps = nrow(tfd), median_gap = round(q_type7(tfd$gap, .5)),
                       pct_gap_gt60 = pg_round(100 * sum(tfd$gap > 60) / nrow(tfd), 1))

## ---- THEME: splenectomy + chelation-monitoring proxy -----------------------
A$splenectomy <- data.frame(n_pts = n_distinct(mh$pid[mh$splen %in% TRUE]), n_claims = cnt(mh$splen))
A$splen_ever <- list(n_pts = as.numeric(A$splenectomy$n_pts[1]),
  pct = round(100 * as.numeric(A$splenectomy$n_pts[1]) / nrow(pt), 2))
# iron-chelation monitoring proxy = routine FKRTL outpatient visits per patient-year
# (the chelation drug is not coded; regular monitoring is the visible signal)
mon <- fkrtl |> group_by(pid, yr) |> summarise(nv = sum(lvl == "fkrtl_out"), .groups = "drop") |> filter(nv > 0)
A$monitor_per_ptyr <- mon |> filter(yr >= 2015, yr <= 2024) |> group_by(yr) |>
  summarise(mean_visits = pgmean(nv, 1), median_visits = q_type7(nv, .5), .groups = "drop") |> arrange(yr) |> as.data.frame()

## ---- PILLAR B: FKTP ---------------------------------------------------------
fk <- mh[mh$src == "FKTP", ]
A$fktp_dx <- fk |> group_by(grank) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt)) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$fktp_year <- fk |> group_by(yr) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(yr)
ptc <- pt |> mutate(grpc = case_when(any_fktp & any_fkrtl ~ "FKTP + FKRTL", any_fktp & !any_fkrtl ~ "FKTP saja",
                                     !any_fktp & any_fkrtl ~ "FKRTL saja", TRUE ~ "Lainnya"))
A$coverage <- ptc |> count(grpc, wt = w, name = "wt") |> left_join(count(ptc, grpc, name = "raw"), by = "grpc") |>
  mutate(pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL severity / LOS / setting ----------------------------------
A$util_year <- mh |> group_by(yr, lvl) |> summarise(raw_visits = n(), wt_visits = wsum(w), .groups = "drop") |>
  arrange(yr, lvl) |>
  mutate(level = recode(lvl, fktp = "FKTP (Primer)", fkrtl_out = "FKRTL Rawat Jalan", fkrtl_inp = "FKRTL Rawat Inap"))
inp <- mh |> filter(lvl == "fkrtl_inp", thal_strict %in% TRUE, !is.na(dis), !is.na(d)) |>
  mutate(los = as.numeric(dis - d)) |> filter(los >= 0, los <= 365)
A$los <- inp |> group_by(grank) |>
  summarise(n_inp = n(), mean_los = pgmean(los, 1), median_los = q_type7(los, .5),
            q1 = q_type7(los, .25), q3 = q_type7(los, .75), .groups = "drop") |> arrange(grank) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB))
hosp_kelas <- function(h) case_when(h %in% c(1, 5, 9) ~ "RS Kelas A", h %in% c(2, 6, 10) ~ "RS Kelas B",
  h %in% c(3, 7, 11) ~ "RS Kelas C", h %in% c(4, 8, 12) ~ "RS Kelas D", h %in% 25 ~ "Klinik", TRUE ~ "RS Khusus/Lain")
A$los_class <- inp |> mutate(kelas_rs = hosp_kelas(htype)) |> group_by(kelas_rs) |>
  summarise(n_inp = n(), mean_los = pgmean(los, 1), median_los = q_type7(los, .5), .groups = "drop") |> arrange(desc(n_inp))
A$setting_split <- fkrtl |> mutate(setting = ifelse(lvl == "fkrtl_inp", "Rawat Inap (RITL)", "Rawat Jalan (RJTL)")) |>
  group_by(setting) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt))
A$ownership <- fkrtl |> mutate(owner = case_when(own %in% 9 ~ "Swasta", own %in% 1:8 ~ "Publik", TRUE ~ "Lainnya")) |>
  group_by(owner) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt))
A$hosp_class <- fkrtl |> mutate(kelas_rs = hosp_kelas(htype)) |> group_by(kelas_rs) |>
  summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt))
A$emergency_year <- fkrtl |> group_by(yr) |>
  summarise(raw_igd = cnt(poli %in% c(7, 14)), tot_fkrtl = n(),
            wt_igd = if (any(poli %in% c(7, 14))) pg_round(sum(w[poli %in% c(7, 14)])) else NA_real_, .groups = "drop") |>
  arrange(yr) |> mutate(pct_igd = round(100 * raw_igd / tot_fkrtl, 1))

## ---- PILLAR D: inter-facility referral and connectivity (all claims of the patients) ---
A$referral_rate_year <- th_claims |> mutate(yr = as.integer(year)) |> group_by(yr) |>
  summarise(pct_via_fktp = pg_round(100 * cnt(!is.na(FKP02) & btrim(FKP02) != "") / n(), 1), .groups = "drop") |>
  arrange(yr) |> as.data.frame()
inp_cl <- th_claims[th_claims$FKL10 %in% 2, ]
A$referrer_type <- inp_cl |> filter(!is.na(FKL28), FKL28 != 98) |> mutate(code = as.integer(FKL28)) |>
  count(code, name = "raw") |> arrange(desc(raw)) |>
  mutate(perujuk = recode(code, `1` = "Puskesmas", `2` = "Rumah Sakit", `3` = "Klinik Pratama", `4` = "Dokter Umum",
    `5` = "Klinik Utama", `6` = "Apotik", `7` = "Dokter Gigi", `8` = "Laboratorium", `9` = "Pemerintah", .default = "Lainnya"),
    pct = round(100 * raw / sum(raw), 1)) |> as.data.frame()
rg <- inp_cl[!is.na(inp_cl$FKL25) & inp_cl$FKL25 != 98, ]
A$referral_geo <- data.frame(
  same_kab = cnt(rg$FKL05 == rg$FKL25 & rg$FKL06 == rg$FKL26),
  cross_kab = cnt(rg$FKL05 == rg$FKL25 & rg$FKL06 != rg$FKL26),
  cross_prov = cnt(rg$FKL05 != rg$FKL25), tot = nrow(rg))

## ---- PILLAR E: member <-> facility geography -------------------------------
mg <- members[!is.na(members$PSTV09) & !is.na(members$PSTV13), ]
A$mf_geo <- data.frame(tot = nrow(mg), same_prov = pg_round(100 * cnt(mg$PSTV09 == mg$PSTV13) / nrow(mg), 1),
                       same_kab = pg_round(100 * cnt(mg$PSTV10 == mg$PSTV14) / nrow(mg), 1))
# unit of A$mf_geo: one membership record per patient and membership year, not one per person (edition 3, 15 Oct 2026);
# A$mf_geo_n_pts is the number of patients those records belong to
A$mf_geo_n_pts <- n_distinct(mg$PSTV01)
A$mf_geo_prov <- mg |> mutate(prov = as.integer(PSTV09)) |> group_by(prov) |>
  summarise(members = n(), pct_same_kab = pg_round(100 * cnt(PSTV10 == PSTV14) / n(), 1), .groups = "drop") |>
  filter(members >= 30) |> as.data.frame()

## ---- PILLAR F: process / outcome / mortality -------------------------------
A$mort_inhosp <- fkrtl |> filter(fkl14 %in% 3) |> group_by(yr) |>
  summarise(raw_deaths = n(), wt_deaths = wsum(w), .groups = "drop") |> arrange(yr)
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear, wt = w, name = "wt_deaths") |>
  left_join(count(filter(pt, !is.na(dyear)), dyear, name = "raw_deaths"), by = "dyear")
A$mort_overall <- list(n_pts = nrow(pt), deaths_pstv18 = sum(!is.na(pt$dyear)),
  deaths_pstv18_wt = round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct = round(100 * sum(!is.na(pt$dyear)) / nrow(pt), 2))
# mortality among people ever transfused vs not
A$mort_by_tf <- pt |> mutate(grp2 = ifelse(any_tf, "Pernah transfusi", "Tanpa transfusi terekam")) |>
  group_by(grp2) |> summarise(n_pts = n(), wt_pts = round(sum(w)),
    deaths = sum(!is.na(dyear)), wt_deaths = round(sum(w[!is.na(dyear)])),
    mort_pct = round(100 * mean(!is.na(dyear)), 1), .groups = "drop")
ci <- mh[mh$lvl == "fkrtl_inp" & mh$thal_strict %in% TRUE, ]
A$cfr_inp <- data.frame(n_inp = nrow(ci), n_death = cnt(ci$fkl14 == 3), cfr_pct = pg_round(100 * cnt(ci$fkl14 == 3) / nrow(ci), 2))
# retention: share of patients with claims in 3 or more distinct years
ry <- mh |> group_by(pid) |> summarise(ny = n_distinct(yr), .groups = "drop")
A$retention <- data.frame(n_pts = nrow(ry), n_ge3yr = sum(ry$ny >= 3), pct_ge3yr = pg_round(100 * sum(ry$ny >= 3) / nrow(ry), 1),
                          mean_years = pgmean(ry$ny, 1))

## ---- PILLAR G: comorbidity / iron-overload complications (FKL15A + SDX) -----
N_TH <- nrow(pt); A$n_thal_pts <- N_TH
cc <- th_claims[th_claims$PSTV01 %in% mhpid, ]
cc$dx <- toupper(cc$FKL15A); cc$sdxu <- toupper(cc$SDX)
# the same two-part test the SQL used: code at the start of FKL15A, or anywhere in SDX not glued to a letter.
# The pattern p is wrapped in a group so that an alternative such as [AB] is anchored too (edition 3, 15 Oct 2026:
# "^A|B" used to count a B anywhere in the text; now only A or B at the start of a code).
cond <- function(p) or3(rx(cc$dx, paste0("^(", p, ")")), rx(cc$sdxu, paste0("(^|[^A-Z])(", p, ")")))
cmd <- function(p) n_distinct(cc$PSTV01[cond(p) %in% TRUE])
cm <- c(hf = cmd("I50"), ihd = cmd("I2[0-5]"), dm = cmd("E1[0-4]"), liver = cmd("K7"), hepb = cmd("B18"),
        endo = cmd("E0[0-7]"), gall = cmd("K80"), infx = cmd("[AB]"), ckd = cmd("N1[789]"), growth = cmd("E4[45]"))
A$comorbid <- tibble::tibble(key = names(cm), n_pts = as.numeric(cm)) |>
  mutate(komorbid = recode(key,
    hf = "Gagal Jantung (I50)", ihd = "Penyakit Jantung Iskemik (I20-25)", dm = "Diabetes (E10-14)",
    liver = "Penyakit Hati (K70-77)", hepb = "Hepatitis B kronik (B18)", endo = "Gangguan Endokrin/Tiroid (E00-07)",
    gall = "Batu Empedu (K80)", infx = "Infeksi (A/B)", ckd = "Penyakit Ginjal (N17-19)",
    growth = "Gangguan Pertumbuhan/Gizi (E44-45)"),
    pct = round(100 * n_pts / N_TH, 1)) |> arrange(desc(n_pts)) |> select(komorbid, n_pts, pct)
# number of comorbidity groups per person (5 groups). A person with no usable value in one group has a missing
# total. Until edition 2 the SQL CASE sent those people to the last band ("3+"); since edition 3 (15 Oct 2026,
# PI decision) they are left out of the distribution and counted in A$comorbid_unclassified.
cond5 <- function(p) { z <- cond(p); tapply(z, cc$PSTV01, function(v) if (all(is.na(v))) NA_real_ else as.numeric(any(v, na.rm = TRUE))) }
ncc <- cond5("I50") + cond5("E1[0-4]") + cond5("K7") + cond5("E0[0-7]") + cond5("K80")
A$comorbid_unclassified <- sum(is.na(ncc))
ncc <- ncc[!is.na(ncc)]
A$comorbid_count <- data.frame(n_komorbid = ifelse(ncc %in% 0, "0", ifelse(ncc %in% 1, "1", ifelse(ncc %in% 2, "2", "3+")))) |>
  count(n_komorbid, name = "n_pts") |> arrange(n_komorbid) |>
  mutate(n_pts = as.numeric(n_pts), pct = round(100 * n_pts / sum(n_pts), 1))

## ---- PILLAR H: economics (catastrophic) ------------------------------------
fc <- fkrtl[!is.na(fkrtl$cost), ]
A$cost_year <- fc |> group_by(yr) |>
  summarise(n_claims = n(), total_bil_idr = pg_round(pcost(cost, w) / 1e9, 1), mean_cost = pg_round(mean(cost)),
            median_cost = q_type7(cost, .5), .groups = "drop") |> arrange(yr)
# transfusion cost trend vs all-thalassaemia cost (2017+ for the transfusion split)
A$tf_cost_year <- fc |> filter(yr >= 2017) |> group_by(yr) |>
  summarise(tf_bil = pg_round(pcost(cost[tf %in% TRUE], w[tf %in% TRUE]) / 1e9, 1),
            all_thal_bil = pg_round(pcost(cost, w) / 1e9, 1), n_tf_claims = cnt(tf), .groups = "drop") |> arrange(yr)
A$cost_setting <- fc |>
  mutate(kategori = case_when(tf %in% TRUE ~ "Transfusi (prosedur)", splen %in% TRUE ~ "Splenektomi/limpa",
                              lvl == "fkrtl_inp" ~ "Rawat inap (non-transfusi)", TRUE ~ "Rawat jalan (non-transfusi)")) |>
  group_by(kategori) |>
  summarise(n_claims = n(), total_bil_idr = pg_round(pcost(cost, w) / 1e9, 2), mean_cost = pg_round(mean(cost)), .groups = "drop") |>
  arrange(desc(total_bil_idr))
A$cbg_top <- fkrtl[!is.na(fkrtl$cbg) & fkrtl$cbg != "", ] |> group_by(cbg) |>
  summarise(n_claims = n(), total_bil_idr = pg_round(pcost(cost, w) / 1e9, 2),
            mean_cost = if (all(is.na(cost))) NA_real_ else pg_round(mean(cost, na.rm = TRUE)), .groups = "drop") |>
  arrange(desc(total_bil_idr)) |> head(15)
# catastrophic cost per patient per year
py <- fc |> group_by(pid, yr) |> summarise(c = sum(cost), .groups = "drop") |> filter(c > 0)
A$cost_per_pt <- py |> group_by(yr) |>
  summarise(n_pt_years = n(), mean_cost_per_pt = pg_round(mean(c)), median_cost_per_pt = q_type7(c, .5),
            p90_cost_per_pt = q_type7(c, .9), .groups = "drop") |> arrange(yr)
# Pareto (weighted cost concentration)
pc <- pt |> filter(!is.na(total_cost) & total_cost > 0) |> arrange(desc(total_cost)) |>
  mutate(wc = total_cost * w, cum = cumsum(wc) / sum(wc), cump = cumsum(w) / sum(w))
A$pareto <- data.frame(top_pct = c(1, 5, 10, 20),
  spend_share = sapply(c(.01, .05, .10, .20), function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
A$cost_total_bil <- round(sum(pt$total_cost * pt$w, na.rm = TRUE) / 1e9, 1)
A$tf_cost_total_bil <- round(sum(pt$tf_cost * pt$w, na.rm = TRUE) / 1e9, 1)

# Claimed against verified spending by year (edition 4). The same hospital claims, the same weight (PSTV15) and the same rule for
# both amounts (a claim counts when its amount is above zero), so the two columns are comparable. cost47 and cost48 are made in
# 01_clean.R whatever the amount chosen for the cost tables above. "All years" is pooled from the unrounded claims.
cv_row <- function(d, label) data.frame(period = label,
  claims_claimed = sum(!is.na(d$cost47)), claims_verified = sum(!is.na(d$cost48)),
  claimed_bil = pg_round(pcost(d$cost47, d$w) / 1e9, 1), verified_bil = pg_round(pcost(d$cost48, d$w) / 1e9, 1))
A$cost_claimed_verified <- do.call(rbind, c(lapply(sort(unique(fkrtl$yr)), function(y) cv_row(fkrtl[fkrtl$yr == y, ], as.character(y))),
                                            list(cv_row(fkrtl, "All years"))))
A$cost_claimed_verified$verified_pct_of_claimed <- ifelse(A$cost_claimed_verified$claimed_bil > 0,
  round(100 * A$cost_claimed_verified$verified_bil / A$cost_claimed_verified$claimed_bil, 1), NA_real_)

## ===========================================================================
## Table 1 - sample characteristics (FKTP / FKRTL / Overall / General Pop)
## ===========================================================================
# general membership, from the grouped latest-record table (n = people, w = sum of weights)
g <- genm
isl <- function(p) case_when(p >= 11 & p <= 21 ~ "Sumatera", p >= 31 & p <= 36 ~ "Jawa", p >= 51 & p <= 53 ~ "Bali-Nusra",
  p >= 61 & p <= 65 ~ "Kalimantan", p >= 71 & p <= 76 ~ "Sulawesi", p >= 81 ~ "Maluku-Papua", TRUE ~ NA_character_)
gl <- bind_rows(
  g |> filter(sex %in% c(1, 2)) |> transmute(chr = "Jenis Kelamin", level = ifelse(sex == 1, "Laki-laki", "Perempuan"), w, n),
  g |> filter(age >= 0, age <= 110) |> transmute(chr = "Kelompok Usia",
    level = case_when(age < 18 ~ "<18", age < 40 ~ "18-39", age < 60 ~ "40-59", TRUE ~ ">=60"), w, n),
  g |> filter(seg %in% 1:5) |> transmute(chr = "Segmentasi (Membership)",
    level = recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU"), w, n),
  g |> filter(kelas %in% 1:3) |> transmute(chr = "Kelas Rawat", level = recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III"), w, n),
  g |> filter(!is.na(prov)) |> transmute(chr = "Pulau", level = isl(prov), w, n)) |>
  filter(!is.na(level))
gen <- gl |> group_by(chr, level) |> summarise(w = sum(w), n = sum(n), .groups = "drop") |>
  group_by(chr) |> mutate(pct = pg_round(100 * w / sum(w), 1)) |> ungroup() |> select(chr, level, pct, n)
A$genpop_dist <- gen |> rename(char = chr) |> as.data.frame()
gp_n <- data.frame(raw = sum(g$n), wt = pg_round(sum(g$w)))
pt$island <- coalesce(prov_lu$island[match(pt$prov, prov_lu$prov)], "Tidak diketahui")
wdist <- function(df, var, lab) {
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing", "Tidak diketahui")) |>
    count(level = as.character(.data[[var]]), wt = w, name = "n") |>
    mutate(pct = round(100 * n / sum(n), 1), char = lab) |> select(char, level, pct) }
col_long <- function(df, with_grp) {
  out <- bind_rows(wdist(df, "sex_lab", "Jenis Kelamin"), wdist(df, "age_kat", "Kelompok Usia"),
    wdist(df, "seg_lab", "Segmentasi (Membership)"), wdist(df, "kelas_lab", "Kelas Rawat"),
    wdist(df, "island", "Pulau"))
  if (with_grp) out <- bind_rows(out, wdist(df, "grp", "Kelompok Diagnostik"))
  out }
char_order <- c("Jenis Kelamin", "Kelompok Usia", "Segmentasi (Membership)", "Kelas Rawat", "Pulau", "Kelompok Diagnostik")
o  <- col_long(pt, TRUE)    |> rename(Overall = pct)
ff <- col_long(filter(pt, any_fktp), TRUE)  |> rename(FKTP = pct)
fr <- col_long(filter(pt, any_fkrtl), TRUE) |> rename(FKRTL = pct)
gp <- gen |> transmute(char = chr, level, GeneralPop = pct)
A$table1 <- ff |> full_join(fr, by = c("char", "level")) |> full_join(o, by = c("char", "level")) |>
  full_join(gp, by = c("char", "level")) |>
  mutate(char = factor(char, levels = char_order)) |> arrange(char, desc(Overall)) |>
  select(char, level, FKTP, FKRTL, Overall, GeneralPop)
A$table1_n <- data.frame(kolom = c("FKTP", "FKRTL", "Overall", "GeneralPop"),
  wt = c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw = c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## Pillar I - equity & representation vs general pop
## ===========================================================================
A$genpop_prov <- g |> filter(!is.na(prov)) |> group_by(prov) |> summarise(raw = sum(n), wt = pg_round(sum(w)), .groups = "drop") |> as.data.frame()
A$genpop_seg  <- g |> filter(seg %in% 1:5) |> group_by(seg) |> summarise(raw = sum(n), wt = pg_round(sum(w)), .groups = "drop") |> as.data.frame()
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, thal_wt = wt_pts, raw_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt = wt), by = "prov") |>
  filter(!is.na(genpop_wt) & genpop_wt > 0 & !is.na(prov_name)) |>
  mutate(rate_per100k = round(thal_wt / genpop_wt * 1e5, 1)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
th_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt = w, name = "thal_wt")
A$ses_gradient <- th_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
  mutate(segmen = seg_lab_map[as.character(seg)],
         pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
         rate_per100k = round(thal_wt / genpop_wt * 1e5, 1),
         prop = thal_wt / genpop_wt) |> arrange(desc(rate_per100k))
# transfusion served-rate by segment (the high-cost service, where equity matters most)
tf_seg <- pt |> filter(seg %in% 1:5, any_tf) |> count(seg, wt = w, name = "tf_wt")
A$ses_gradient_tf <- tf_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
  mutate(segmen = seg_lab_map[as.character(seg)],
         pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
         rate_per100k = round(tf_wt / genpop_wt * 1e5, 1)) |> arrange(desc(rate_per100k))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop > 0) |>
  mutate(repr = round(Overall / GeneralPop, 2)) |> select(char, level, Overall, GeneralPop, repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(thal_wt = sum(thal_wt), genpop_wt = sum(genpop_wt), .groups = "drop") |>
  mutate(rate_per100k = round(thal_wt / genpop_wt * 1e5, 1)) |> arrange(desc(rate_per100k))
# age-standardised served-rate by segment (I7): direct standardisation to the general-JKN age structure
A$genpop_seg_age <- g |> filter(seg %in% 1:5, age >= 0, age <= 110) |>
  mutate(band = case_when(age < 18 ~ "<18", age < 40 ~ "18-39", age < 60 ~ "40-59", TRUE ~ ">=60")) |>
  group_by(seg, band) |> summarise(genpop_wt = pg_round(sum(w)), .groups = "drop") |> as.data.frame()
A$cases_seg_age <- pt |> filter(seg %in% 1:5, !is.na(age_kat)) |>
  count(seg, band = as.character(age_kat), wt = w, name = "thal_wt")
.std <- A$genpop_seg_age |> group_by(band) |> summarise(std = sum(genpop_wt), .groups = "drop") |> mutate(std = std / sum(std))
A$age_std_seg <- A$cases_seg_age |> left_join(A$genpop_seg_age, by = c("seg", "band")) |>
  filter(!is.na(genpop_wt) & genpop_wt > 0) |>
  mutate(rate = thal_wt / genpop_wt * 1e5) |> left_join(.std, by = "band") |>
  group_by(seg) |> summarise(age_std_rate = round(sum(rate * std), 1), crude_rate = round(sum(thal_wt) / sum(genpop_wt) * 1e5, 1), .groups = "drop") |>
  mutate(segmen = seg_lab_map[as.character(seg)], pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI")) |>
  arrange(desc(age_std_rate))

## ---- patient-level table last (after the island column and all derived columns) ------
A$pt <- pt
