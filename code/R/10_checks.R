# Step 10. Checks and sensitivity of the choices of the analysis: what is empty in the claims by year, how the package text splits one package over several
# spellings, the denominator of the shares of other diseases, the effect of rounding on the inverse care law ratio, the claims on which the claimed and the
# verified amounts differ, and the split of spending by package in the years without package text. The tables of the paper keep the choices of the earlier
# editions; the figures below size the effect of the other choices. Reads A, pt and CL (R/05_load.R, R/06_house.R); writes outputs/tables/check_*.csv.
CK <- list()
thc <- CL$th_claims
blank <- function(x) is.na(x) | trimws(x) == ""

# 1. Share of the hospital claims of the patients with an empty field, by year of the claim
CK$empty <- thc |> group_by(Year = as.integer(year)) |>
  summarise(`Claims in the sample` = n(),
            `Main diagnosis empty (%)` = round(100 * mean(blank(FKL15A)), 1),
            `Package text a number (%)` = round(100 * mean(grepl("^[0-9]+$", trimws(FKL19A))), 1),
            `Referral number empty (%)` = round(100 * mean(blank(FKP02)), 1), .groups = "drop") |> as.data.frame()

# 2. The package text: one package under several spellings, and numeric codes in 2015 and 2016
fk <- CL$fkrtl[!is.na(CL$fkrtl$cbg) & CL$fkrtl$cbg != "", ]
fk$numeric <- grepl("^[0-9]+$", fk$cbg)
fk$norm <- gsub("[^A-Z0-9]", "", fk$cbg)
pg <- function(d) data.frame(claims = nrow(d), bil = round(sum(d$cost * d$w, na.rm = TRUE) / 1e9, 2))
txt <- fk[!fk$numeric, ]
merged <- do.call(rbind, lapply(split(txt, txt$norm), function(d) cbind(
  Package = d$cbg[which.max(table(d$cbg)[d$cbg])], Spellings = length(unique(d$cbg)), pg(d))))
merged <- merged[order(-merged$bil), ][1:6, ]
numc <- fk[fk$numeric, ]
CK$cbg_merged <- rbind(
  setNames(merged, c("Package text", "Spellings", "Claims (sample)", "Spend (IDR billion, weighted)")),
  setNames(data.frame(Package = "Numeric code instead of text (claims of 2015 and 2016)", Spellings = length(unique(numc$cbg)), pg(numc)),
           c("Package text", "Spellings", "Claims (sample)", "Spend (IDR billion, weighted)")))
rownames(CK$cbg_merged) <- NULL
CK$cbg_numeric_years <- range(numc$yr)
CK$cbg_numeric_n17 <- sum(fk$numeric & fk$yr == 2017)

# 3. Shares of other diseases: all patients and the hospital patients only
hp <- sum(pt$any_fkrtl); ap <- nrow(pt)
CK$comorb <- A$comorbid |> transmute(`Other disease` = komorbid, Patients = n_pts,
  `% of all patients` = round(100 * n_pts / ap, 1), `% of hospital patients` = round(100 * n_pts / hp, 1))

# 4. The inverse care law ratios on the rounded rate of the table and on the unrounded rate
sg <- A$ses_gradient
icl_r <- arc_icl(eqraw$seg_canon, eqraw$genpop_wt, eqraw$rate_per100k)
icl_u <- arc_icl(eqraw$seg_canon, eqraw$genpop_wt, eqraw$prop * 1e5)
CK$icl_u <- icl_u
CK$icl <- data.frame(Measure = c("Not subsidised against subsidised, ratio", "Self-paying against the mean of the subsidised segments, ratio",
                                 "Rate of the subsidised segments, per 100,000", "Rate of the other segments, per 100,000"),
                     `Rounded rate of the table` = c(icl_r$icl_aggregate, icl_r$icl_pbpu, icl_r$r_pbi, icl_r$r_nonpbi),
                     `Unrounded rate` = c(icl_u$icl_aggregate, icl_u$icl_pbpu, icl_u$r_pbi, icl_u$r_nonpbi), check.names = FALSE)

# 5. Hospital claims on which the claimed and the verified amounts differ
d47 <- thc$FKL47 != thc$FKL48
CK$fkl <- list(n_diff = sum(d47, na.rm = TRUE), n_claims = nrow(thc),
               diff_idr = sum(thc$FKL47[d47] - thc$FKL48[d47], na.rm = TRUE))

# 6. Spending in the years without package text: the transfusion package cannot be identified before 2017
cy <- A$cost_year; tc <- A$tf_cost_year
sp <- function(yrs) data.frame(spend = sum(cy$total_bil_idr[cy$yr %in% yrs]), tf = sum(tc$tf_bil[tc$yr %in% yrs]))
a1 <- sp(2015:2016); a2 <- sp(2017:2024)
CK$tfsplit <- data.frame(Period = c("2015-2016", "2017-2024"), `Spend (IDR billion)` = c(a1$spend, a2$spend),
                         `of which transfusion package (IDR billion)` = c(NA, a2$tf), check.names = FALSE)

# 7. Patients without a province, and the provinces named
CK$prov <- list(n_na = sum(is.na(pt$prov)), n_91_94 = sum(pt$prov %in% c(91, 94)),
                n_new_codes = sum(pt$prov %in% 95:98, na.rm = TRUE))

for (n in c("empty", "cbg_merged", "comorb", "icl", "tfsplit"))
  utils::write.csv(CK[[n]], file.path(OUT_DIR, "tables", paste0("check_", n, ".csv")), row.names = FALSE)
