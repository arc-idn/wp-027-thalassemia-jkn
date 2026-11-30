# Step 8. Equity measures and the arithmetic checks of the tables: served rate by membership segment, inverse care law ratio, concentration index of the served
# rate, chi-square test of admission by segment, the weighted share ever admitted by segment, and the three consistency checks. The calculations are those
# of the earlier editions, moved here from the text of the paper. Reads A and pt (R/05_load.R and R/06_house.R) and the equity method of R/arc_equity.R;
# writes nothing. Result: the objects ci, icl, i6, i6_chi, i6_cramer, i6_pstr and the table qa.
source("R/arc_equity.R")
segmap <- c("1"="Bukan Pekerja","2"="PBI APBN","3"="PBI APBD","4"="PBPU (Mandiri)","5"="PPU")
eqraw <- A$ses_gradient
eqraw$seg_canon <- segmap[as.character(eqraw$seg)]
ci  <- arc_ci(seg=eqraw$seg_canon, pop=eqraw$genpop_wt, rate=eqraw$prop, index="kakwani")
icl <- arc_icl(seg=eqraw$seg_canon, pop=eqraw$genpop_wt, rate=eqraw$rate_per100k)

# chi-square test and Cramer V of the segment against admission, on the unweighted patients; the share ever admitted is weighted by PSTV15
i6d <- pt |> dplyr::filter(!is.na(seg_lab), !seg_lab %in% c("Missing"))
i6 <- i6d |> group_by(seg_lab) |> summarise(n=dplyr::n(), pct_inp=round(weighted.mean(any_inp, w)*100,1),.groups="drop") |> arrange(seg_lab)
i6_ct <- table(i6d$seg_lab, i6d$any_inp); i6_chi <- suppressWarnings(chisq.test(i6_ct, correct=FALSE))
i6_N <- sum(i6_ct); i6_k <- min(dim(i6_ct)); i6_cramer <- sqrt(as.numeric(i6_chi$statistic)/(i6_N*(i6_k-1)))
i6_pstr <- ifelse(i6_chi$p.value < 0.001, "< 0.001", sprintf("= %.3f", i6_chi$p.value))

# arithmetic checks over the tables of the analysis (strata sum = cohort, weighted >= raw, Table 1 columns sum to about 100)
qsp <- A$strata_patient
qa_c1o <- round(sum(qsp$raw)); qa_c1e <- round(as.numeric(A$cohort_flow$analytic_cohort))
qa_c2  <- as.integer(all(qsp$weighted >= qsp$raw))
qa_t1  <- A$table1 |> group_by(char) |> summarise(s=sum(Overall,na.rm=TRUE),.groups="drop")
qa_c3o <- round(qa_t1$s[which.max(abs(qa_t1$s-100))],1)
qa <- tibble::tibble(
  check=c("Sum(strata raw) == cohort N", "Weighted >= raw (strata)", "Table 1 Overall percent ~100 (per char)"),
  observed=c(qa_c1o, qa_c2, qa_c3o),
  expected=c(qa_c1e, 1, 100),
  status=c(ifelse(qa_c1o==qa_c1e,"OK","FLAG"), ifelse(qa_c2==1,"OK","FLAG"), ifelse(abs(qa_c3o-100)<=1.5,"OK","FLAG")))
qa_npass <- sum(qa$status=="OK")
if (qa_npass != nrow(qa)) stop("arithmetic check failed: see qa")
