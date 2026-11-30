# Step 12. Companion workbook: one workbook of the numbers behind the exhibits (outputs/tables_en.xlsx, one sheet for each exhibit, in the order of the
# workbook of the earlier editions) and one csv for each sheet in outputs/tables/. Reads the list XL filled by addXL() in the chunks of the paper; writes
# the workbook and the csv files. The slide deck of the analysis folder reads the workbook.
SHEET_ORDER <- c("F1_cohort_flow", "F3_casedef_sensitivity", "F6_table1", "A1_served_rate_year", "A1_subgroup_year", "A2_stable_cohort", "A3_age_sex", "A3_paed_share",
  "A4_geo_island", "A4_province_burden", "A5_transfusion_year", "A5_transfusion_band", "A5_transfusion_dependent", "A6_monitoring_proxy", "B_coverage", "C1_setting",
  "C1_los_class", "C2_ownership", "C2_igd_year", "D1_referrer", "D1_referral_geo", "F1_mortality_tf", "F1_mortality_year", "G1_comorbid", "G2_comorbid_count",
  "H1_cost_year", "H1_cost_per_pt", "H2_cost_setting", "H2_pareto", "H3_cbg_top", "H3a_claimed_verified", "H0_old_new_fkl47_fkl48", "I3_ses_gradient", "I3_ses_gradient_tf",
  "I4_inverse_care_law", "I5_ses_gradient_test", "I7_age_standardised", "I1_repr_index", "Q2_qa_validator")
write_workbook <- function() {
  XL2 <- XL[!vapply(XL, is.null, logical(1))]
  XL2 <- XL2[c(intersect(SHEET_ORDER, names(XL2)), setdiff(names(XL2), SHEET_ORDER))]
  XL2 <- lapply(XL2, function(d) { d <- as.data.frame(d)
    d[] <- lapply(d, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); d })
  names(XL2) <- substr(make.unique(names(XL2)), 1, 31)
  writexl::write_xlsx(XL2, file.path(OUT_DIR, "tables_en.xlsx"))
  for (n in names(XL2)) utils::write.csv(XL2[[n]], file.path(OUT_DIR, "tables", paste0(n, ".csv")), row.names = FALSE)
  invisible(length(XL2))
}
