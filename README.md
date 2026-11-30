# Thalassaemia in National Health Insurance, 2015-2024

ARC Working Paper No. 27, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/27/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-027-thalassemia-jkn/releases/tag/v1) (ARC-WP-027-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Thalassaemia is an inherited haemoglobin disorder whose severe forms require lifelong regular blood transfusion. In Indonesia, on the thalassaemia belt, about 3.0% to 10.0% of the population carry beta-thalassaemia (Wahidiyat et al., 2022). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for transfusion and iron chelation, but little is known from JKN claims about how many patients with thalassaemia and other hereditary haemolytic anaemias the scheme serves, who the patients are, how much transfusion care patients receive, what care costs, or whether patients are served equally across membership segments. The analysis described patients served by JKN from 2015 to 2024 and addressed eight research questions on patient numbers and profiles, geography, transfusion care, place of care, hospital stays, deaths, other diseases, costs and equity.

<details><summary>Abstract</summary>

Background. Thalassaemia is an inherited haemoglobin disorder whose severe forms require lifelong regular blood transfusion. In Indonesia, on the thalassaemia belt, about 3.0% to 10.0% of the population carry beta-thalassaemia (Wahidiyat et al., 2022). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for transfusion and iron chelation, but little is known from JKN claims about how many patients with thalassaemia and other hereditary haemolytic anaemias the scheme serves, who the patients are, how much transfusion care patients receive, what care costs, or whether patients are served equally across membership segments. The analysis described patients served by JKN from 2015 to 2024 and addressed eight research questions on patient numbers and profiles, geography, transfusion care, place of care, hospital stays, deaths, other diseases, costs and equity.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, weighted to national projections. The sample included 1,253 patients with a claim coded D56, D57 or D58 (946 with a hospital claim, 692 with a primary-care claim, and 385 with both). The analysis described patients served per 100,000 members and compared patients with all members by age, sex, segment and province. The analysis covered transfusion packages in hospital claims from 2017, primary and hospital care, referral, length of stay, deaths, other diseases, the amount verified by BPJS Kesehatan and spending concentration. Equity across membership segments was assessed with a representation index, the inverse care law ratio, a concentration index, a chi-square test and age-standardised rates. The descriptive analysis interpreted exhibits against the framework’s five hypotheses.

Findings. JKN served 16,966 weighted patients in 2015 and 26,111 in 2024, while the rate per 100,000 members fell from 10.8 to 9.4 because membership grew faster than patient numbers. Children younger than 18 years made up 36.7% of patients and 18.5% of members. Women represented 55.1% of patients. Of the weighted patients, 74.5% had a hospital contact, and outpatient visits made up 82.7% of hospital contacts. Weighted transfusion packages rose from 84,165 in 2017 to 204,336 in 2024, and the share of transfused patients with eight or more packages in a year rose from 47.0% to 70.9%. Inpatient case fatality was 0.45%. The verified amount of hospital claims was IDR 750.1 billion in 2024 and IDR 6.27 trillion over the ten years, with the costliest 10% of patients accounting for 67.8% of the ten-year amount. Members of the informal self-paying segment were served at 3.50 times the mean rate of the subsidised segments.

Interpretation. JKN claims record a growing number of young patients receiving regular transfusion in hospital outpatient clinics, with high and concentrated costs. JKN claims also show a gradient in patients served across membership segments that does not follow need. The number of patients is a lower bound because only diagnosed and enrolled patients appear in claims. Recording thalassaemia type, haemoglobin and ferritin values, and iron chelators dispensed, and monitoring the proportion of members served by segment and province, would allow tracking of thalassaemia care.

Keywords: thalassaemia; haemolytic anaemia; national health insurance; claims data; blood transfusion; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_thalassemia_jkn.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (17 scripts in R, with the style files of the render; 21 files in all). |
| `outputs/` | Empty in version 1: no table of this analysis passed the disclosure check below; the withheld tables are listed there. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 39 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `dplyr`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `lubridate`, `readxl`, `scales`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`.
5. The render reads intermediate files written by the analysis steps (`engine_cost_tables_fkl47.rds`, `fkrtl_th_claims.rds`, `fktp_th_claims.rds`, `member_latest.rds`, `member_th.rds`, `ref_counts.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_thalassemia_jkn.qmd`. The header comment of `report_thalassemia_jkn.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/27/ and update the suppression first.

## Disclosure control in the code

No count of people, claims, episodes or deaths under 10 may reach the paper, and the code enforces the rule each time
the paper is rendered, not only in this version:

- `code/R/sdc.R` is sourced by the number register: a registered count of 1 to 9 prints as "fewer than 10" in the text
  (numbers that are not counts of people, such as medians of days or numbers of checks, are listed in `SDC_KEEP`), and
  `sdc_fold()` folds the categories of a bar chart that hold fewer than 10 into a larger category;
- `paper/disclosure/gate.py` runs after every render (post-render step in `paper/_quarto.yml`). In every table it
  writes a count under 10 as `<10`, a value computed from it as `n<10`, and a further cell as `withheld` where a total
  or another printed number would reveal the hidden count by subtraction; it then stops the render with an error when a
  count under 10 is still written in the text or in a figure label. The phrases it accepts (proportions, category labels,
  definitions) are listed in `paper/disclosure/allow.json`;
- `.github/workflows/disclosure.yml` runs the same gate on every push and pull request (`gate.py --tree .`).

The gate needs Python 3 with `beautifulsoup4` (`pip install -r paper/disclosure/requirements.txt`).

## Disclosure check of the tables

Every table of the analysis was checked before it entered `outputs/`, and anything the check could not verify was left out. A table is kept only when it holds aggregates, with no row-level or person-level column; when every row that carries a number also carries the raw number of people it describes and that number is 10 or more; when every count cell is 10 or more; when no share implies a group of fewer than 10 people; and when no cell can be recovered by subtracting it from a total or from another published number of the paper or of another table.

<details><summary>Tables available on request under the data owner's terms (39)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A1_served_rate_year.csv`
- `tables/A1_subgroup_year.csv`
- `tables/A2_stable_cohort.csv`
- `tables/A3_age_sex.csv`
- `tables/A3_paed_share.csv`
- `tables/A4_geo_island.csv`
- `tables/A4_province_burden.csv`
- `tables/A5_transfusion_band.csv`
- `tables/A5_transfusion_dependent.csv`
- `tables/A5_transfusion_year.csv`
- `tables/A6_monitoring_proxy.csv`
- `tables/B_coverage.csv`
- `tables/C1_los_class.csv`
- `tables/C1_setting.csv`
- `tables/C2_igd_year.csv`
- `tables/C2_ownership.csv`
- `tables/D1_referral_geo.csv`
- `tables/D1_referrer.csv`
- `tables/F1_cohort_flow.csv`
- `tables/F1_mortality_tf.csv`
- `tables/F1_mortality_year.csv`
- `tables/F3_casedef_sensitivity.csv`
- `tables/F6_table1.csv`
- `tables/G1_comorbid.csv`
- `tables/G2_comorbid_count.csv`
- `tables/H0_old_new_fkl47_fkl48.csv`
- `tables/H1_cost_per_pt.csv`
- `tables/H1_cost_year.csv`
- `tables/H2_cost_setting.csv`
- `tables/H2_pareto.csv`
- `tables/H3_cbg_top.csv`
- `tables/H3a_claimed_verified.csv`
- `tables/I1_repr_index.csv`
- `tables/I3_ses_gradient.csv`
- `tables/I3_ses_gradient_tf.csv`
- `tables/I4_inverse_care_law.csv`
- `tables/I5_ses_gradient_test.csv`
- `tables/I7_age_standardised.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Thalassaemia in National Health Insurance, 2015-2024* (ARC Working Paper No. 27, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/27/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
