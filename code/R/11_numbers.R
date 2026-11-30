# Step 11. Register of every number quoted in the text of the paper: each number is computed from the objects of the analysis (A, pt, CL, CK and the objects of
# R/08_equity.R) and registered once with num(key, value, text); the text of the paper prints N$key$text. A key that is read before it is registered stops the
# render. Figures from the literature are registered with the source in the comment. Reads the objects above; writes nothing (R/07_text_helpers.R writes the register).

# ---- figures from the literature (the figure is the figure of the source named in the comment) -------------------------------------
num("wea_births", 300000, "300,000")                        # Weatherall 2010: in excess of 300,000 children born each year with a severe inherited haemoglobin disorder
num("wea_lmic", 80, "80%")                                   # Weatherall 2010: about 80% of these births in low- or middle-income countries
num("betts_lo", 64, "64%"); num("betts_hi", 89, "89%")       # Betts 2020: 64% to 89% of patients with two beta-thalassaemia mutations, regular transfusions every 2 to 4 weeks
num("wah_beta", "3.0 to 10.0", "3.0% to 10.0%")              # Wahidiyat 2022: 3.0 to 10.0% of the population carry beta-thalassaemia
num("wah_alpha", "2.6 to 11.0", "2.6% to 11.0%")             # Wahidiyat 2022: 2.6 to 11.0% carry alpha-thalassaemia
num("wah_births", 2500, "2,500")                             # Wahidiyat 2022: about 2,500 babies a year born with beta-thalassaemia major

# ---- cohort and data ---------------------------------------------------------------------------------------------------------
cf <- A$cohort_flow
num("n_members", A$table1_n$raw[A$table1_n$kolom == "GeneralPop"], f(A$table1_n$raw[A$table1_n$kolom == "GeneralPop"], 0))
wmem <- sum(CL$genm$w)
num("w_members", wmem / 1e6, f(wmem / 1e6, 1))
num("djsn15", denom$jkn[1] / 1e6, f(denom$jkn[1] / 1e6, 2)); num("djsn24", jkn24 / 1e6, f(jkn24 / 1e6, 2))
num("w_excess", 100 * (wmem / jkn24 - 1), pct(100 * (wmem / jkn24 - 1), 1))
num("n_pat", nrow(pt), f(nrow(pt), 0)); num("wt_pat", sum(pt$w), f(sum(pt$w), 0))
num("n_hosp_pts", sum(pt$any_fkrtl), f(sum(pt$any_fkrtl), 0)); num("n_fktp_pts", sum(pt$any_fktp), f(sum(pt$any_fktp), 0))
num("n_both_pts", sum(pt$any_fktp & pt$any_fkrtl), f(sum(pt$any_fktp & pt$any_fkrtl), 0))
num("n_fktp_only", sum(pt$any_fktp & !pt$any_fkrtl), f(sum(pt$any_fktp & !pt$any_fkrtl), 0))
num("n_anyfkrtl", cf$any_fkrtl_claim, f(cf$any_fkrtl_claim, 0))
num("n_hosp_claims", nrow(CL$th_claims), f(nrow(CL$th_claims), 0)); num("n_fktp_claims", sum(CL$mh$src == "FKTP"), f(sum(CL$mh$src == "FKTP"), 0))
num("n_tf_pts", cf$tf_pts, f(cf$tf_pts, 0)); num("tf_ever_pct", A$tf_ever$ever_tf_pct, pct(A$tf_ever$ever_tf_pct, 1))
num("tf_hosp_pct", 100 * cf$tf_pts / sum(pt$any_fkrtl), pct(100 * cf$tf_pts / sum(pt$any_fkrtl), 1))
cvg <- A$coverage; cv_pct <- function(lab) cvg$pct[cvg$grpc == lab]
num("cov_hosp", cv_pct("FKRTL only"), pct(cv_pct("FKRTL only"), 1)); num("cov_fktp", cv_pct("FKTP only"), pct(cv_pct("FKTP only"), 1))
num("cov_both", cv_pct("FKTP + FKRTL"), pct(cv_pct("FKTP + FKRTL"), 1))
num("cov_hosp_any", 100 - cv_pct("FKTP only"), pct(100 - cv_pct("FKTP only"), 1))
sp1 <- A$strata_patient; g1 <- function(lab, col) sp1[[col]][sp1$grp == lab]
num("d56_share", g1("Thalassemia (D56)", "pct_w"), pct(g1("Thalassemia (D56)", "pct_w"), 1))
num("oth_share", g1("Other hereditary haemolytic anaemia (D57/D58)", "pct_w"), pct(g1("Other hereditary haemolytic anaemia (D57/D58)", "pct_w"), 1))
num("d56_raw", g1("Thalassemia (D56)", "raw"), f(g1("Thalassemia (D56)", "raw"), 0))
num("oth_raw", g1("Other hereditary haemolytic anaemia (D57/D58)", "raw"), f(g1("Other hereditary haemolytic anaemia (D57/D58)", "raw"), 0))
cs <- A$casedef_sens
num("cs16_pct", 100 * cs$fkl16 / cs$any_field, pct(100 * cs$fkl16 / cs$any_field, 1)); num("cs_sdx_pct", 100 * cs$sdx / cs$any_field, pct(100 * cs$sdx / cs$any_field, 1))
num("cs15_pct", 100 * cs$fkl15a / cs$any_field, pct(100 * cs$fkl15a / cs$any_field, 1)); num("cs15_miss", 100 - 100 * cs$fkl15a / cs$any_field, pct(100 - 100 * cs$fkl15a / cs$any_field, 1))
ce <- CK$empty; cek <- function(col, yr) ce[[col]][ce$Year == yr]
num("empty17", cek("Main diagnosis empty (%)", 2017), pct(cek("Main diagnosis empty (%)", 2017), 1)); num("empty18", cek("Main diagnosis empty (%)", 2018), pct(cek("Main diagnosis empty (%)", 2018), 1))
num("num17", cek("Package text a number (%)", 2017), pct(cek("Package text a number (%)", 2017), 1))
num("ref_empty17", cek("Referral number empty (%)", 2017), pct(cek("Referral number empty (%)", 2017), 1)); num("ref_empty24", cek("Referral number empty (%)", 2024), pct(cek("Referral number empty (%)", 2024), 1))
num("prov_na", CK$prov$n_na, f(CK$prov$n_na, 0)); num("prov_9194", CK$prov$n_91_94, f(CK$prov$n_91_94, 0))
cvt <- A$cost_claimed_verified; cva <- cvt[cvt$period == "All years", ]
num("fkl_ndiff", CK$fkl$n_diff, f(CK$fkl$n_diff, 0))
fkw <- CL$fkrtl; rel47 <- 100 * abs(sum(fkw$cost47 * fkw$w, na.rm = TRUE) - sum(fkw$cost48 * fkw$w, na.rm = TRUE)) / sum(fkw$cost47 * fkw$w, na.rm = TRUE)
num("fkl_pct", rel47, if (rel47 < 0.01) "0.01%" else pct(rel47, 3))                       # share of the claimed amount that the verified amount differs by; shown as a bound below 0.01%
num("cost_maxchg", 100 * max(rel_chg), if (100 * max(rel_chg) < 0.01) "0.01%" else pct(100 * max(rel_chg), 2))

# ---- RQ1: patients served each year --------------------------------------------------------------------------------------------
y <- A$prev_year_total; yw <- function(yr) y$wt_pts[y$yr == yr]; yr_raw <- function(yr) y$raw_pts[y$yr == yr]
epi <- y |> left_join(denom, by = "yr") |> mutate(rate = wt_pts / jkn * 1e5)
num("y15", yw(2015), f(yw(2015), 0)); num("y19", yw(2019), f(yw(2019), 0)); num("y20", yw(2020), f(yw(2020), 0)); num("y24", yw(2024), f(yw(2024), 0))
num("ymax", max(y$wt_pts), f(max(y$wt_pts), 0)); num("ymax_yr", y$yr[which.max(y$wt_pts)], as.character(y$yr[which.max(y$wt_pts)]))
num("raw15", yr_raw(2015), f(yr_raw(2015), 0)); num("raw24", yr_raw(2024), f(yr_raw(2024), 0))
num("rate15", epi$rate[epi$yr == 2015], f(epi$rate[epi$yr == 2015], 1)); num("rate24", epi$rate[epi$yr == 2024], f(epi$rate[epi$yr == 2024], 1))
num("mem_rise", 100 * (jkn24 / denom$jkn[1] - 1), pct(100 * (jkn24 / denom$jkn[1] - 1), 0)); num("pat_rise", 100 * (yw(2024) / yw(2015) - 1), pct(100 * (yw(2024) / yw(2015) - 1), 0))
py <- A$prev_year; pyw <- function(yr, rk) py$wt_pts[py$yr == yr & py$grank == rk]
num("sub15_d56", pyw(2015, 1), f(pyw(2015, 1), 0)); num("sub24_d56", pyw(2024, 1), f(pyw(2024, 1), 0))
num("sub15_oth", pyw(2015, 2), f(pyw(2015, 2), 0)); num("sub24_oth", pyw(2024, 2), f(pyw(2024, 2), 0))
num("stable_n", A$stable_n, f(A$stable_n, 0))
num("st15", A$stable_prev$wt_pts[A$stable_prev$yr == 2015], f(A$stable_prev$wt_pts[A$stable_prev$yr == 2015], 0))
num("st24", A$stable_prev$wt_pts[A$stable_prev$yr == 2024], f(A$stable_prev$wt_pts[A$stable_prev$yr == 2024], 0))
num("new_min", min(A$incidence$wt_new), f(min(A$incidence$wt_new), 0)); num("new_max", max(A$incidence$wt_new), f(max(A$incidence$wt_new), 0))

# ---- RQ2: profile ---------------------------------------------------------------------------------------------------------------
t1 <- A$table1; t1v <- function(ch, lv, col) t1[[col]][as.character(t1$char) == ch & t1$level == lv]
num("t1_u18", t1v("Age Group", "<18", "Overall"), pct(t1v("Age Group", "<18", "Overall"), 1)); num("t1_u18_gp", t1v("Age Group", "<18", "GeneralPop"), pct(t1v("Age Group", "<18", "GeneralPop"), 1))
num("t1_60", t1v("Age Group", ">=60", "Overall"), pct(t1v("Age Group", ">=60", "Overall"), 1)); num("t1_60_gp", t1v("Age Group", ">=60", "GeneralPop"), pct(t1v("Age Group", ">=60", "GeneralPop"), 1))
num("t1_fem", t1v("Sex", "Female", "Overall"), pct(t1v("Sex", "Female", "Overall"), 1)); num("t1_fem_gp", t1v("Sex", "Female", "GeneralPop"), pct(t1v("Sex", "Female", "GeneralPop"), 1))
num("t1_pbpu", t1v("Membership Segment", "PBPU (Self-paying)", "Overall"), pct(t1v("Membership Segment", "PBPU (Self-paying)", "Overall"), 1))
num("t1_pbpu_gp", t1v("Membership Segment", "PBPU (Self-paying)", "GeneralPop"), pct(t1v("Membership Segment", "PBPU (Self-paying)", "GeneralPop"), 1))
num("t1_apbn", t1v("Membership Segment", "PBI APBN", "Overall"), pct(t1v("Membership Segment", "PBI APBN", "Overall"), 1))
num("t1_apbn_gp", t1v("Membership Segment", "PBI APBN", "GeneralPop"), pct(t1v("Membership Segment", "PBI APBN", "GeneralPop"), 1))
num("t1_cl3", t1v("Ward Class", "Class III", "Overall"), pct(t1v("Ward Class", "Class III", "Overall"), 1))
num("t1_java_gp", t1v("Island", "Java", "GeneralPop"), pct(t1v("Island", "Java", "GeneralPop"), 1))
as_ <- A$age_sex; asw <- function(sx, bands) sum(as_$wt[as_$sex_lab == sx & as_$age_kat6 %in% bands])
num("boys_u12", asw("Male", c("0-4", "5-11")), f(asw("Male", c("0-4", "5-11")), 0)); num("girls_u12", asw("Female", c("0-4", "5-11")), f(asw("Female", c("0-4", "5-11")), 0))
num("f_m_1839", asw("Female", "18-39") / asw("Male", "18-39"), f(asw("Female", "18-39") / asw("Male", "18-39"), 1))
ps <- A$paed_share
num("paed_pct", ps$pct[ps$paed == "Children (<18)"], pct(ps$pct[ps$paed == "Children (<18)"], 1)); num("adult_pct", ps$pct[ps$paed == "Adults (>=18)"], pct(ps$pct[ps$paed == "Adults (>=18)"], 1))
ri <- A$repr_index; riv <- function(ch, lv) ri$repr[as.character(ri$char) == ch & ri$level == lv]
num("ri_u18", riv("Age Group", "<18"), f(riv("Age Group", "<18"), 2)); num("ri_60", riv("Age Group", ">=60"), f(riv("Age Group", ">=60"), 2))
num("ri_pbpu", riv("Membership Segment", "PBPU (Self-paying)"), f(riv("Membership Segment", "PBPU (Self-paying)"), 2))
num("ri_apbn", riv("Membership Segment", "PBI APBN"), f(riv("Membership Segment", "PBI APBN"), 2)); num("ri_apbd", riv("Membership Segment", "PBI APBD"), f(riv("Membership Segment", "PBI APBD"), 2))
num("ri_java", riv("Island", "Java"), f(riv("Island", "Java"), 2))

# ---- RQ3: geography ------------------------------------------------------------------------------------------------------------
gi <- A$geo_island; giv <- function(isl) gi$pct[gi$island == isl]
num("isl_java", giv("Java"), pct(giv("Java"), 1)); num("isl_sum", giv("Sumatra"), pct(giv("Sumatra"), 1)); num("isl_rest", 100 - giv("Java") - giv("Sumatra"), pct(100 - giv("Java") - giv("Sumatra"), 1))
gp1 <- A$geo_prov; num("prov1_pct", gp1$pct[1], pct(gp1$pct[1], 1))
java3 <- sum(gp1$pct[gp1$prov %in% c(32, 33, 35)]); num("prov_java3", java3, pct(java3, 1))
si <- A$served_rate_island; siv <- function(isl) si$rate_per100k[si$island == isl]
num("rate_java", siv("Java"), f(siv("Java"), 1)); num("rate_sum", siv("Sumatra"), f(siv("Sumatra"), 1)); num("rate_kal", siv("Kalimantan"), f(siv("Kalimantan"), 1))
num("rate_sul", siv("Sulawesi"), f(siv("Sulawesi"), 1)); num("rate_mp", siv("Maluku-Papua"), f(siv("Maluku-Papua"), 1)); num("rate_bn", siv("Bali-Nusra"), f(siv("Bali-Nusra"), 1))
sr <- A$served_rate_prov; big <- sr[sr$raw_pts >= 30, ]; top <- big[which.max(big$rate_per100k), ]
num("prov_ge30", nrow(big), as.character(nrow(big))); num("rate_top_prov", top$prov_name, top$prov_name); num("rate_top", top$rate_per100k, f(top$rate_per100k, 1))
num("rate_top_n", top$raw_pts, f(top$raw_pts, 0)); num("rate_jabar", sr$rate_per100k[sr$prov_name == "Jawa Barat"], f(sr$rate_per100k[sr$prov_name == "Jawa Barat"], 1))
num("mf_prov", A$mf_geo$same_prov, pct(A$mf_geo$same_prov, 1)); num("mf_kab", A$mf_geo$same_kab, pct(A$mf_geo$same_kab, 1))

# ---- RQ4: transfusion ------------------------------------------------------------------------------------------------------------
ts <- A$tf_sess_year; tsv <- function(yr, col) ts[[col]][ts$yr == yr]
num("tf17", tsv(2017, "wt_sess"), f(tsv(2017, "wt_sess"), 0)); num("tf24", tsv(2024, "wt_sess"), f(tsv(2024, "wt_sess"), 0)); num("tf_fold", tsv(2024, "wt_sess") / tsv(2017, "wt_sess"), f(tsv(2024, "wt_sess") / tsv(2017, "wt_sess"), 1))
num("tfpt17", tsv(2017, "raw_pts"), f(tsv(2017, "raw_pts"), 0)); num("tfpt24", tsv(2024, "raw_pts"), f(tsv(2024, "raw_pts"), 0))
num("tfper17", tsv(2017, "sess_per_pt"), f(tsv(2017, "sess_per_pt"), 1)); num("tfper24", tsv(2024, "sess_per_pt"), f(tsv(2024, "sess_per_pt"), 1))
num("tf_n_all", sum(CL$mh$tf %in% TRUE), f(sum(CL$mh$tf %in% TRUE), 0)); num("tf_n_out", sum(CL$mh$tf %in% TRUE & CL$mh$lvl == "fkrtl_out"), f(sum(CL$mh$tf %in% TRUE & CL$mh$lvl == "fkrtl_out"), 0))
tsum <- A$tf_per_ptyr_summary
num("tf_med", tsum$median_tf, f(tsum$median_tf, 0)); num("tf_mean", tsum$mean_tf, f(tsum$mean_tf, 1)); num("tf_p90", tsum$p90_tf, f(tsum$p90_tf, 0))
tb <- A$tf_per_ptyr; bsh <- function(lab) 100 * tb$n_ptyr[tb$band == lab] / sum(tb$n_ptyr)
b <- c(bsh("1-5 (occasional)"), bsh("6-12 (~monthly)"), bsh("13-25 (~every 2-4 wks)"), bsh("26+ (very frequent)"))
for (i in 1:4) num(paste0("band", i), b[i], pct(b[i], 1)); num("band34", b[3] + b[4], pct(b[3] + b[4], 1))
num("gap_med", A$tf_gap$median_gap, f(A$tf_gap$median_gap, 0)); num("gap60", A$tf_gap$pct_gap_gt60, pct(A$tf_gap$pct_gap_gt60, 1))
td <- A$tf_dependent_year; tdv <- function(yr, col) td[[col]][td$yr == yr]
for (yy in c(17, 19, 20, 21, 22, 24)) num(paste0("dep", yy), tdv(2000 + yy, "pct_dep_of_tf"), pct(tdv(2000 + yy, "pct_dep_of_tf"), 1))
num("depw17", tdv(2017, "wt_dep"), f(tdv(2017, "wt_dep"), 0)); num("depw24", tdv(2024, "wt_dep"), f(tdv(2024, "wt_dep"), 0))
num("splen_n", A$splen_ever$n_pts, f(A$splen_ever$n_pts, 0))
mo <- A$monitor_per_ptyr; num("mon15", mo$mean_visits[mo$yr == 2015], f(mo$mean_visits[mo$yr == 2015], 1)); num("mon24", mo$mean_visits[mo$yr == 2024], f(mo$mean_visits[mo$yr == 2024], 1))

# ---- RQ5: place of care ------------------------------------------------------------------------------------------------------------
fy <- A$fktp_year; num("fk15", fy$raw[fy$yr == 2015], f(fy$raw[fy$yr == 2015], 0)); num("fk24", fy$raw[fy$yr == 2024], f(fy$raw[fy$yr == 2024], 0))
num("fkmax", max(fy$raw), f(max(fy$raw), 0)); num("fkmax_yr", fy$yr[which.max(fy$raw)], as.character(fy$yr[which.max(fy$raw)]))
st <- A$setting_split; stsh <- function(lab) 100 * st$wt[st$setting == lab] / sum(st$wt)
num("set_out", stsh("Outpatient (RJTL)"), pct(stsh("Outpatient (RJTL)"), 1)); num("set_inp", stsh("Inpatient (RITL)"), pct(stsh("Inpatient (RITL)"), 1))
lo <- A$los; lov <- function(lab, col) lo[[col]][lo$grp == lab]
num("los_med_d56", lov("Thalassemia (D56)", "median_los"), f(lov("Thalassemia (D56)", "median_los"), 0)); num("los_mean_d56", lov("Thalassemia (D56)", "mean_los"), f(lov("Thalassemia (D56)", "mean_los"), 1))
num("los_med_oth", lov("Other hereditary haemolytic anaemia (D57/D58)", "median_los"), f(lov("Other hereditary haemolytic anaemia (D57/D58)", "median_los"), 0))
num("los_mean_oth", lov("Other hereditary haemolytic anaemia (D57/D58)", "mean_los"), f(lov("Other hereditary haemolytic anaemia (D57/D58)", "mean_los"), 1))
lc <- A$los_class; lcv <- function(lab) lc$mean_los[lc$kelas_rs == lab]
num("los_a", lcv("Hospital Class A"), f(lcv("Hospital Class A"), 1)); num("los_d", lcv("Hospital Class D"), f(lcv("Hospital Class D"), 1))
ow <- A$ownership; ow <- ow[!ow$owner %in% c("Other", "Lainnya"), ]; num("own_pub", 100 * ow$wt[ow$owner == "Public"] / sum(ow$wt), pct(100 * ow$wt[ow$owner == "Public"] / sum(ow$wt), 1))
ig <- A$emergency_year; igv <- function(yr) ig$pct_igd[ig$yr == yr]
num("igd15", igv(2015), pct(igv(2015), 1)); num("igd17", igv(2017), pct(igv(2017), 1)); num("igd24", igv(2024), pct(igv(2024), 1))
rf <- A$referrer_type; rfv <- function(lab) rf$pct[rf$perujuk == lab]
num("refr_hosp", rfv("Hospital"), pct(rfv("Hospital"), 1)); num("refr_pusk", rfv("Public Health Center"), pct(rfv("Public Health Center"), 1)); num("ref_n", sum(rf$raw), f(sum(rf$raw), 0))
rg <- A$referral_geo
num("geo_same", 100 * rg$same_kab / rg$tot, pct(100 * rg$same_kab / rg$tot, 1)); num("geo_cross", 100 * rg$cross_kab / rg$tot, pct(100 * rg$cross_kab / rg$tot, 1)); num("geo_prov", 100 * rg$cross_prov / rg$tot, pct(100 * rg$cross_prov / rg$tot, 1))
rr <- A$referral_rate_year; num("ref24_pct", rr$pct_via_fktp[rr$yr == 2024], pct(rr$pct_via_fktp[rr$yr == 2024], 1))

# ---- RQ6: deaths, continuity, other diseases ----------------------------------------------------------------------------------------
num("mort_pct", 100 * A$mort_overall$deaths_pstv18 / A$mort_overall$n_pts, pct(100 * A$mort_overall$deaths_pstv18 / A$mort_overall$n_pts, 1)); num("deaths_n", A$mort_overall$deaths_pstv18, f(A$mort_overall$deaths_pstv18, 0)); num("deaths_wt", A$mort_overall$deaths_pstv18_wt, f(A$mort_overall$deaths_pstv18_wt, 0))
mt <- A$mort_by_tf
num("mort_tf", mt$mort_pct[mt$grp2 == "Ever transfused"], pct(mt$mort_pct[mt$grp2 == "Ever transfused"], 1)); num("mort_notf", mt$mort_pct[mt$grp2 == "No recorded transfusion"], pct(mt$mort_pct[mt$grp2 == "No recorded transfusion"], 1))
num("inp_n", A$cfr_inp$n_inp, f(A$cfr_inp$n_inp, 0)); num("cfr_n", A$cfr_inp$n_death, f(A$cfr_inp$n_death, 0)); num("cfr", A$cfr_inp$cfr_pct, pct(A$cfr_inp$cfr_pct, 2))
cmb <- A$comorbid; cmv <- function(lab) cmb$pct[cmb$komorbid == lab]; hp <- sum(pt$any_fkrtl)
cmn <- function(lab) cmb$n_pts[cmb$komorbid == lab]
num("cm_inf", cmv("Infection (A/B)"), pct(cmv("Infection (A/B)"), 1)); num("cm_dm", cmv("Diabetes (E10-14)"), pct(cmv("Diabetes (E10-14)"), 1)); num("cm_hf", cmv("Heart Failure (I50)"), pct(cmv("Heart Failure (I50)"), 1))
num("cm_ihd", cmv("Ischaemic Heart Disease (I20-25)"), pct(cmv("Ischaemic Heart Disease (I20-25)"), 1)); num("cm_ckd", cmv("Kidney Disease (N17-19)"), pct(cmv("Kidney Disease (N17-19)"), 1))
num("cm_dm_h", 100 * cmn("Diabetes (E10-14)") / hp, pct(100 * cmn("Diabetes (E10-14)") / hp, 1)); num("cm_hf_h", 100 * cmn("Heart Failure (I50)") / hp, pct(100 * cmn("Heart Failure (I50)") / hp, 1))
cc <- A$comorbid_count; ccv <- function(lab) cc$pct[cc$n_komorbid == lab]
num("cc_n", sum(cc$n_pts), f(sum(cc$n_pts), 0)); num("cc_unc", A$comorbid_unclassified, f(A$comorbid_unclassified, 0))
num("cc0", ccv("0"), pct(ccv("0"), 1)); num("cc1", ccv("1"), pct(ccv("1"), 1)); num("cc2", ccv("2"), pct(ccv("2"), 1)); num("cc3", ccv("3+"), pct(ccv("3+"), 1))

# ---- RQ7: cost ---------------------------------------------------------------------------------------------------------------------------
cy <- A$cost_year; cyv <- function(yr) cy$total_bil_idr[cy$yr == yr]
num("cost15", cyv(2015), f(cyv(2015), 1)); num("cost21", cyv(2021), f(cyv(2021), 1)); num("cost24", cyv(2024), f(cyv(2024), 1))
num("cost_total_tn", A$cost_total_bil / 1000, f(A$cost_total_bil / 1000, 2))
tc <- A$tf_cost_year; tcs <- function(yr) 100 * tc$tf_bil[tc$yr == yr] / tc$all_thal_bil[tc$yr == yr]
num("tfshare17", tcs(2017), pct(tcs(2017), 1)); num("tfshare24", tcs(2024), pct(tcs(2024), 1))
cp <- A$cost_per_pt; cpv <- function(yr, col) cp[[col]][cp$yr == yr] / 1e6
num("cpp15", cpv(2015, "mean_cost_per_pt"), f(cpv(2015, "mean_cost_per_pt"), 1)); num("cpp24", cpv(2024, "mean_cost_per_pt"), f(cpv(2024, "mean_cost_per_pt"), 1))
num("cppmed24", cpv(2024, "median_cost_per_pt"), f(cpv(2024, "median_cost_per_pt"), 1)); num("cppp90_24", cpv(2024, "p90_cost_per_pt"), f(cpv(2024, "p90_cost_per_pt"), 1))
cst <- A$cost_setting; csh <- function(lab) 100 * cst$total_bil_idr[cst$kategori == lab] / sum(cst$total_bil_idr)
num("cat_inp", csh("Inpatient (non-transfusion)"), pct(csh("Inpatient (non-transfusion)"), 1)); num("cat_out", csh("Outpatient (non-transfusion)"), pct(csh("Outpatient (non-transfusion)"), 1))
num("cat_tf", csh("Transfusion (procedure)"), pct(csh("Transfusion (procedure)"), 1))
mc <- function(lab) cst$mean_cost[cst$kategori == lab]
num("inp_out_ratio", mc("Inpatient (non-transfusion)") / mc("Outpatient (non-transfusion)"), f(mc("Inpatient (non-transfusion)") / mc("Outpatient (non-transfusion)"), 1))
pa <- A$pareto; pav <- function(p) pa$spend_share[pa$top_pct == p]
num("par1", pav(1), pct(pav(1), 1)); num("par5", pav(5), pct(pav(5), 1)); num("par10", pav(10), pct(pav(10), 1)); num("par20", pav(20), pct(pav(20), 1))
cbt <- A$cbg_top
num("cbg1", cbt$total_bil_idr[grepl("^PENYAKIT KRONIS KECIL LAIN-LAIN$", cbt$cbg)], f(cbt$total_bil_idr[grepl("^PENYAKIT KRONIS KECIL LAIN-LAIN$", cbt$cbg)], 2))
num("cbg2", cbt$total_bil_idr[grepl("^PROSEDUR TRANSFUSI & TERAPI SUMSUM TULANG$", cbt$cbg)], f(cbt$total_bil_idr[grepl("^PROSEDUR TRANSFUSI & TERAPI SUMSUM TULANG$", cbt$cbg)], 2))

# ---- RQ8: equity -------------------------------------------------------------------------------------------------------------------------
sg <- A$ses_gradient; sgv <- function(lab) sg$rate_per100k[sg$segmen == lab]
num("seg_pbpu", sgv("PBPU (Self-paying)"), f(sgv("PBPU (Self-paying)"), 1)); num("seg_ppu", sgv("PPU"), f(sgv("PPU"), 1)); num("seg_bp", sgv("Non-worker"), f(sgv("Non-worker"), 1))
num("seg_apbd", sgv("PBI APBD"), f(sgv("PBI APBD"), 1)); num("seg_apbn", sgv("PBI APBN"), f(sgv("PBI APBN"), 1))
sgt <- A$ses_gradient_tf; sgtv <- function(lab) sgt$rate_per100k[sgt$segmen == lab]
num("tfseg_pbpu", sgtv("PBPU (Self-paying)"), f(sgtv("PBPU (Self-paying)"), 1)); num("tfseg_apbn", sgtv("PBI APBN"), f(sgtv("PBI APBN"), 1))
num("tfseg_ratio", sgtv("PBPU (Self-paying)") / sgtv("PBI APBN"), f(sgtv("PBPU (Self-paying)") / sgtv("PBI APBN"), 1))
num("icl_pbpu", icl$icl_pbpu, f(icl$icl_pbpu, 2)); num("icl_agg", icl$icl_aggregate, f(icl$icl_aggregate, 2))
num("icl_pbpu_u", CK$icl_u$icl_pbpu, f(CK$icl_u$icl_pbpu, 2)); num("icl_agg_u", CK$icl_u$icl_aggregate, f(CK$icl_u$icl_aggregate, 2))
num("chi", as.numeric(i6_chi$statistic), f(as.numeric(i6_chi$statistic), 1)); num("chi_df", as.integer(i6_chi$parameter), as.character(as.integer(i6_chi$parameter)))
num("chi_p", i6_chi$p.value, f(i6_chi$p.value, 3)); num("cramer", i6_cramer, f(i6_cramer, 3))
num("adm_min", min(i6$pct_inp), pct(min(i6$pct_inp), 1)); num("adm_max", max(i6$pct_inp), pct(max(i6$pct_inp), 1))
asv <- A$age_std_seg; asvv <- function(lab, col) asv[[col]][asv$segmen == lab]
num("as_pbpu", asvv("PBPU (Self-paying)", "age_std_rate"), f(asvv("PBPU (Self-paying)", "age_std_rate"), 1)); num("as_ppu", asvv("PPU", "age_std_rate"), f(asvv("PPU", "age_std_rate"), 1))
num("as_apbn", asvv("PBI APBN", "age_std_rate"), f(asvv("PBI APBN", "age_std_rate"), 1)); num("as_apbd", asvv("PBI APBD", "age_std_rate"), f(asvv("PBI APBD", "age_std_rate"), 1))
num("as_bp", asvv("Non-worker", "age_std_rate"), f(asvv("Non-worker", "age_std_rate"), 1)); num("crude_bp", asvv("Non-worker", "crude_rate"), f(asvv("Non-worker", "crude_rate"), 1))
gsa <- A$genpop_seg_age; bp1 <- gsa[gsa$seg == 1, ]
num("bp_60", 100 * bp1$genpop_wt[bp1$band == ">=60"] / sum(bp1$genpop_wt), pct(100 * bp1$genpop_wt[bp1$band == ">=60"] / sum(bp1$genpop_wt), 1))
num("bp_n", sum(pt$seg %in% 1), f(sum(pt$seg %in% 1), 0))

# ---- checks of the appendix ----------------------------------------------------------------------------------------------------------
cbm <- CK$cbg_merged; rbc <- cbm[grepl("SICKLE RINGAN", gsub("  +", " ", cbm[[1]])), ]
num("cbg_rbc", rbc[[4]][1], paste0("IDR ", f(rbc[[4]][1], 2))); num("cbg_rbc_n", rbc[[3]][1], f(rbc[[3]][1], 0))
nm <- cbm[nrow(cbm), ]; num("cbg_num_bil", nm[[4]], f(nm[[4]], 2)); num("cbg_num_n", nm[[3]], f(nm[[3]], 0))
tfs <- CK$tfsplit
num("spend1516", tfs[[2]][1], f(tfs[[2]][1], 1)); num("spend1724", tfs[[2]][2], f(tfs[[2]][2], 1)); num("tf_bil_all", tfs[[3]][2], f(tfs[[3]][2], 1))
num("n_corr", 15, "15")                                     # the rows of the table of the corrections in Appendix A.1
num("n_qa", nrow(qa), as.character(nrow(qa)))
num("n_exh", nrow(read.csv("data/exhibit_map.csv")), as.character(nrow(read.csv("data/exhibit_map.csv"))))
num("n_refs", length(grep("^@", readLines("references.bib"))), as.character(length(grep("^@", readLines("references.bib")))))
