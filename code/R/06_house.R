# Step 6. House look of the exhibits: the chart colours of the paper (the colours of the earlier editions, kept), the English labels of the data
# categories (EN_LAB: the labels of the earlier editions and of the companion workbook, applied to the tables A and pt), the display labels of the page
# (DISP: the same categories in the wording of the paper, used by dl() in the chunks that draw an exhibit), the chart theme with black x and y axes and no
# title (title, unit, limit and source of each exhibit are written in its caption), number formats and the helper that writes the numbers behind every
# exhibit. Reads R/arc_style.R (through R/04_setup.R) and the list A of R/05_load.R; writes nothing by itself.

# ---- colours: the colours of the earlier editions; text that names a colour matches these values -------------------------------
NAVY<-"#1E3A5F"; BLUE<-"#7FA8C9"; RED<-"#8f3b17"; AMBER<-"#C9A04F"
TEAL<-"#3d7f86"; GREY<-"#6b7280"; GREEN<-"#5b8a5a"; PURPLE<-"#6b5b95"; ORANGE<-"#c06a3d"
COLS6 <- c(NAVY,BLUE,TEAL,AMBER,RED,PURPLE)
ISL_COLS <- c(setNames(c(NAVY,BLUE,TEAL,AMBER,PURPLE,RED),
  c("Java","Sumatra","Bali-Nusra","Kalimantan","Sulawesi","Maluku-Papua")))

# ---- labels of the earlier editions and of the companion workbook (the data keep these category names) ---------------------------
EN_LAB <- c(
  "Talasemia (D56)"="Thalassemia (D56)",
  "Anemia hemolitik herediter lain (D57/D58)"="Other hereditary haemolytic anaemia (D57/D58)",
  "Lainnya"="Other",
  "Anak (<18)"="Children (<18)", "Dewasa (>=18)"="Adults (>=18)",
  "Laki-laki"="Male","Perempuan"="Female","Tidak diketahui"="Unknown",
  "Bukan Pekerja"="Non-worker","PBI APBN"="PBI APBN","PBI APBD"="PBI APBD",
  "PBPU (Mandiri)"="PBPU (Self-paying)","PPU"="PPU","Missing"="Missing",
  "PBI (Disubsidi)"="PBI (Subsidised)","PBI (disubsidi)"="PBI (subsidised)","Non-PBI"="Non-PBI",
  "Kelas I"="Class I","Kelas II"="Class II","Kelas III"="Class III",
  "Jawa"="Java","Sumatera"="Sumatra","Bali-Nusra"="Bali-Nusra","Kalimantan"="Kalimantan",
  "Sulawesi"="Sulawesi","Maluku-Papua"="Maluku-Papua",
  "FKTP (Primer)"="FKTP (Primary)","FKRTL Rawat Jalan"="FKRTL Outpatient","FKRTL Rawat Inap"="FKRTL Inpatient",
  "FKTP saja"="FKTP only","FKRTL saja"="FKRTL only","FKTP + FKRTL"="FKTP + FKRTL",
  "Rawat Jalan (RJTL)"="Outpatient (RJTL)","Rawat Inap (RITL)"="Inpatient (RITL)",
  "Publik"="Public","Swasta"="Private","Lainnya"="Other",
  "Transfusi (prosedur)"="Transfusion (procedure)","Splenektomi/limpa"="Splenectomy/spleen",
  "Rawat inap (non-transfusi)"="Inpatient (non-transfusion)","Rawat jalan (non-transfusi)"="Outpatient (non-transfusion)",
  "Pernah transfusi"="Ever transfused","Tanpa transfusi terekam"="No recorded transfusion",
  "Tanpa transfusi (terekam)"="No transfusion (recorded)","Transfusi jarang (1-3 total)"="Sparse transfusion (1-3 total)",
  "Transfusi berulang (>=4 total)"="Repeat transfusion (>=4 total)",
  "1-5 (sesekali)"="1-5 (occasional)","6-12 (~tiap bulan)"="6-12 (~monthly)",
  "13-25 (~tiap 2-4 mgg)"="13-25 (~every 2-4 wks)","26+ (sangat sering)"="26+ (very frequent)",
  "Gagal Jantung (I50)"="Heart Failure (I50)","Penyakit Jantung Iskemik (I20-25)"="Ischaemic Heart Disease (I20-25)",
  "Diabetes (E10-14)"="Diabetes (E10-14)","Penyakit Hati (K70-77)"="Liver Disease (K70-77)",
  "Hepatitis B kronik (B18)"="Chronic Hepatitis B (B18)","Gangguan Endokrin/Tiroid (E00-07)"="Endocrine/Thyroid disorder (E00-07)",
  "Batu Empedu (K80)"="Gallstones (K80)","Penyakit Ginjal (N17-19)"="Kidney Disease (N17-19)",
  "Gangguan Pertumbuhan/Gizi (E44-45)"="Growth/Nutrition disorder (E44-45)","Infeksi (A/B)"="Infection (A/B)",
  "Puskesmas"="Public Health Center","Rumah Sakit"="Hospital","Klinik Pratama"="Primary Clinic",
  "Dokter Umum"="General Practitioner","Klinik Utama"="Main Clinic","Pemerintah"="Government",
  "Jenis Kelamin"="Sex","Kelompok Usia"="Age Group","Segmentasi (Membership)"="Membership Segment",
  "Kelas Rawat"="Ward Class","Pulau"="Island","Kelompok Diagnostik"="Diagnostic Group",
  "RS Kelas A"="Hospital Class A","RS Kelas B"="Hospital Class B","RS Kelas C"="Hospital Class C",
  "RS Kelas D"="Hospital Class D","Klinik"="Clinic","RS Khusus/Lain"="Special/Other Hospital"
)
EN_LAB_COLS <- c("grp","grp2","level","grpc","setting","owner","kategori","pbi","segmen","seg_lab",
                 "komorbid","perujuk","band","island","sex_lab","prov_name","kelas_lab","char",
                 "paed","tf_intensity","kelas_rs","age_kat6","status","group")
.relab <- function(x){
  if (is.factor(x)) { lv<-levels(x); hit<-lv %in% names(EN_LAB); if(any(hit)){lv[hit]<-unname(EN_LAB[lv[hit]]); levels(x)<-lv}; x }
  else if (is.character(x)) { hit<-!is.na(x)&x %in% names(EN_LAB); if(any(hit)) x[hit]<-unname(EN_LAB[x[hit]]); x }
  else x }
.relab_df <- function(d){ if(is.data.frame(d)) for(cn in intersect(names(d),EN_LAB_COLS)) d[[cn]] <- .relab(d[[cn]]); d }
A <- lapply(A, .relab_df)
pt <- A$pt

# ---- display labels of the page (the wording of the paper; the workbook keeps the labels above) --------------------------------
DISP <- c(
  "Thalassemia (D56)"="Thalassaemia (D56)",
  "Children (<18)"="Under 18 years", "Adults (>=18)"="18 years and over",
  "PBPU (Self-paying)"="Informal self-paying (PBPU)", "PPU"="Formal-sector employee (PPU)", "Non-worker"="Non-worker (BP)",
  "PBI APBN"="PBI central-subsidised", "PBI APBD"="PBI regional-subsidised",
  "PBI (Subsidised)"="Subsidised (PBI)", "PBI (subsidised)"="Subsidised (PBI)", "Non-PBI"="Not subsidised",
  "Class I"="Ward class I", "Class II"="Ward class II", "Class III"="Ward class III",
  "Bali-Nusra"="Bali and Nusa Tenggara", "Maluku-Papua"="Maluku and Papua",
  "FKTP only"="Primary care only", "FKRTL only"="Hospital only", "FKTP + FKRTL"="Primary care and hospital",
  "Outpatient (RJTL)"="Hospital outpatient", "Inpatient (RITL)"="Hospital inpatient",
  "Transfusion (procedure)"="Transfusion package", "Splenectomy/spleen"="Spleen procedure",
  "Inpatient (non-transfusion)"="Inpatient, no transfusion package", "Outpatient (non-transfusion)"="Outpatient, no transfusion package",
  "Ever transfused"="Ever had a transfusion package", "No recorded transfusion"="No transfusion package recorded",
  "1-5 (occasional)"="1 to 5 claims", "6-12 (~monthly)"="6 to 12 claims", "13-25 (~every 2-4 wks)"="13 to 25 claims", "26+ (very frequent)"="26 or more claims",
  "Heart Failure (I50)"="Heart failure (I50)", "Ischaemic Heart Disease (I20-25)"="Ischaemic heart disease (I20-25)",
  "Liver Disease (K70-77)"="Liver disease (K70-77)", "Chronic Hepatitis B (B18)"="Chronic hepatitis B (B18)",
  "Endocrine/Thyroid disorder (E00-07)"="Endocrine or thyroid disorder (E00-07)", "Gallstones (K80)"="Gallstones (K80)",
  "Kidney Disease (N17-19)"="Kidney disease (N17-19)", "Growth/Nutrition disorder (E44-45)"="Growth or nutrition disorder (E44-45)",
  "Infection (A/B)"="Infection (codes A and B)",
  "Public Health Center"="Health centre (Puskesmas)", "Primary Clinic"="Primary clinic", "General Practitioner"="General practitioner",
  "Main Clinic"="Main clinic", "Apotik"="Pharmacy",
  "Sex"="Sex", "Age Group"="Age group", "Membership Segment"="Membership segment", "Ward Class"="Ward class", "Island"="Island",
  "Diagnostic Group"="Diagnostic group",
  "Hospital Class A"="Hospital class A", "Hospital Class B"="Hospital class B", "Hospital Class C"="Hospital class C", "Hospital Class D"="Hospital class D",
  "Special/Other Hospital"="Special or other hospital")
# dl(): display label; keeps a label that has no entry in DISP and replaces any en or em dash by a hyphen
dl <- function(x, map = DISP) {
  if (is.factor(x)) { lv <- levels(x); hit <- lv %in% names(map); lv[hit] <- unname(map[lv[hit]]); lv <- gsub("[\u2013\u2014]", "-", lv); levels(x) <- lv; return(x) }
  x <- as.character(x); hit <- !is.na(x) & x %in% names(map); x[hit] <- unname(map[x[hit]]); gsub("[\u2013\u2014]", "-", x)
}

# ---- a chart has no title, subtitle or source line of its own and a table has no header or source note of its own: the caption in the text carries all ----
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)
tab_header <- function(data, ...) data
tab_source_note <- function(data, ...) data

th <- function(b = 12) theme_arc(b)
gfmt <- function(g) gt_arc(g)
fmt <- function(x) formatC(round(x), format="d", big.mark=",")
yrx <- function() scale_x_continuous(breaks=2015:2024, labels=function(x) paste0("'",substr(x,3,4)))

# ---- companion tables: addXL keeps the numbers behind an exhibit for the workbook (the sheet names of the earlier editions) -------
XL <- list()
addXL <- function(name, df){ XL[[name]] <<- as.data.frame(df); invisible(df) }

# Members of the national scheme in each year (millions), the totals used by the earlier editions to turn weighted patients into a rate per 100,000
# members; the source file of these totals is not in the folder.
denom <- tibble::tibble(yr=2015:2024,
  jkn=c(156.79,171.94,187.98,208.05,224.15,222.46,235.72,248.77,267.31,277.86)*1e6)
jkn24 <- denom$jkn[denom$yr==2024]
