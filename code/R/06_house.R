# Step 6. House look of the exhibits: the chart colours of the paper (the colours of the earlier editions, kept), the English labels of the data categories
# (EN_LAB: the labels of the earlier editions and of the companion workbook, applied to the list A and to the patients pt), the display labels of the page (DISP: the
# same categories in the wording of the paper, used by dl() in the chunks that draw an exhibit), the chart theme with black x and y axes and no title (title, unit,
# limit and source of each exhibit are written in its caption), number formats, the table helper gtab() and the helper that keeps the numbers behind every exhibit for
# the companion workbook. Reads R/arc_style.R (through R/04_setup.R) and the list A of R/05_load.R; writes nothing by itself.

# ---- colours: the colours of the earlier editions; text that names a colour matches these values ---------------------------------
NAVY <- arc_palette("NCD-Y-02", "lead"); BLUE <- arc_palette("NCD-Y-02", "tint")   # centre colours from R/arc_style.R (non-communicable diseases: navy)
RED <- ARC_FIX[["rust"]]; AMBER <- ARC_FIX[["gold"]]
TEAL <- ARC_FIX[["teal"]]; GREY <- ARC_FIX[["grey"]]; GREEN <- ARC_FIX[["green"]]; PURPLE <- ARC_FIX[["purple"]]; ORANGE <- ARC_FIX[["orange"]]
COLS7 <- c(NAVY, BLUE, TEAL, AMBER, RED, PURPLE, GREY)

# ---- labels of the earlier editions and of the companion workbook (the data keep these category names) -------------------------------
EN_LAB <- c(
  "Migrain (G43)"="Migraine (G43)",
  "Nyeri Kepala Lain/Tegang (G44)"="Other/Tension Headache (G44)",
  "Nyeri Kepala Tak Spesifik (R51)"="Unspecified Headache (R51)",
  "Depresi (F32-33)"="Depression (F32-33)","Ansietas (F40-41)"="Anxiety (F40-41)",
  "Hipertensi (I10-15)"="Hypertension (I10-15)","Vertigo/Pusing (H81/R42)"="Vertigo/Dizziness (H81/R42)",
  "Gangguan Tidur (G47/F51)"="Sleep Disorder (G47/F51)","Sinusitis (J01/J32)"="Sinusitis (J01/J32)",
  "Stroke (I60-69)"="Stroke (I60-69)","Dispepsia/GERD (K21/K30)"="Dyspepsia/GERD (K21/K30)",
  "Diabetes (E10-14)"="Diabetes (E10-14)","Gangguan Refraksi Mata (H52-53)"="Refractive Error (H52-53)",
  "Klaim dengan neuroimaging (CT/MRI)"="Claims with neuroimaging (CT/MRI)",
  "Rawat inap nyeri kepala (non-imaging)"="Headache inpatient (non-imaging)",
  "Rawat jalan nyeri kepala (non-imaging)"="Headache outpatient (non-imaging)",
  "Rawat jalan (potensi bernilai-rendah)"="Outpatient (potential low-value)",
  "Rawat inap (evaluasi)"="Inpatient (evaluation)",
  "Kronik (proxy: >=4 kunjungan/tahun)"="Chronic (proxy: >=4 visits/year)",
  "Episodik (<4 kunjungan/tahun)"="Episodic (<4 visits/year)",
  "2 (Ringan)"="2 (Mild)","3 (Sedang)"="3 (Moderate)","4 (Berat)"="4 (Severe)","Tidak tercatat"="Not recorded",
  "FKTP + spesialis (FKRTL)"="FKTP + specialist (FKRTL)","FKTP saja (primer)"="FKTP only (primary)",
  "Spesialis (FKRTL) saja"="Specialist (FKRTL) only",
  "FKTP saja"="FKTP only","FKRTL saja"="FKRTL only","Lainnya"="Other",
  "FKTP (Primer)"="FKTP (Primary)","FKRTL Rawat Jalan"="FKRTL Outpatient","FKRTL Rawat Inap"="FKRTL Inpatient",
  "Rawat Jalan (RJTL)"="Outpatient (RJTL)","Rawat Inap (RITL)"="Inpatient (RITL)",
  "Publik"="Public","Swasta"="Private",
  "Puskesmas"="Community Health Centre (Puskesmas)","Rumah Sakit"="Hospital","Klinik Pratama"="Primary Clinic",
  "Dokter Umum"="General Practitioner","Klinik Utama"="Main Clinic","Apotik"="Pharmacy","Pemerintah"="Government",
  "Laboratorium"="Laboratory","Dokter Gigi"="Dentist",
  "PBI (disubsidi)"="PBI (subsidised)","PBPU (Mandiri)"="PBPU (Self-paying)","Bukan Pekerja"="Non-worker",
  "Laki-laki"="Male","Perempuan"="Female",
  "Kelas I"="Class I","Kelas II"="Class II","Kelas III"="Class III",
  "RS Kelas A"="Hospital Class A","RS Kelas B"="Hospital Class B","RS Kelas C"="Hospital Class C",
  "RS Kelas D"="Hospital Class D","Klinik"="Clinic","RS Khusus/Lain"="Special/Other Hospital",
  "Jawa"="Java","Sumatera"="Sumatra","Bali-Nusra"="Bali-Nusra","Kalimantan"="Kalimantan","Sulawesi"="Sulawesi",
  "Maluku-Papua"="Maluku-Papua","Tidak diketahui"="Unknown",
  "Jenis Kelamin"="Sex","Kelompok Usia"="Age Group","Segmentasi (Membership)"="Membership Segment",
  "Kelas Rawat"="Ward Class","Pulau"="Island","Kelompok Diagnostik"="Diagnostic Group"
)
EN_LAB_COLS <- c("grp","level","grpc","setting","owner","kategori","pbi","segmen","seg_lab",
                 "komorbid","perujuk","island","sex_lab","kelas_lab","char","severity","care_path","frekuensi")
.relab <- function(x) {
  if (is.factor(x)) { lv <- levels(x); hit <- lv %in% names(EN_LAB); if (any(hit)) { lv[hit] <- unname(EN_LAB[lv[hit]]); levels(x) <- lv }; x }
  else if (is.character(x)) { hit <- !is.na(x) & x %in% names(EN_LAB); if (any(hit)) x[hit] <- unname(EN_LAB[x[hit]]); x } else x }
.relab_df <- function(d) { if (is.data.frame(d)) for (cn in intersect(names(d), EN_LAB_COLS)) d[[cn]] <- .relab(d[[cn]]); d }
A <- lapply(A, .relab_df); A$pt <- .relab_df(A$pt)
pt <- A$pt

# ---- display labels of the page (the wording of the paper; the workbook keeps the labels above) --------------------------------------
DISP <- c(
  "Migraine (G43)" = "Migraine (G43)", "Other/Tension Headache (G44)" = "Other headache syndromes, mainly tension-type (G44)",
  "Unspecified Headache (R51)" = "Headache recorded as a symptom (R51)",
  "Depression (F32-33)" = "Depression (F32-F33)", "Anxiety (F40-41)" = "Anxiety (F40-F41)", "Hypertension (I10-15)" = "Hypertension (I10-I15)",
  "Vertigo/Dizziness (H81/R42)" = "Vertigo and dizziness (H81, R42)", "Sleep Disorder (G47/F51)" = "Sleep disorder (G47, F51)",
  "Sinusitis (J01/J32)" = "Sinusitis (J01, J32)", "Stroke (I60-69)" = "Stroke (I60-I69)", "Dyspepsia/GERD (K21/K30)" = "Dyspepsia and reflux (K21, K30)",
  "Diabetes (E10-14)" = "Diabetes (E10-E14)", "Refractive Error (H52-53)" = "Refractive error (H52-H53)",
  "Claims with neuroimaging (CT/MRI)" = "Claims with a CT scan or MRI", "Headache inpatient (non-imaging)" = "Admissions without imaging",
  "Headache outpatient (non-imaging)" = "Outpatient claims without imaging",
  "Outpatient (potential low-value)" = "Outpatient context", "Inpatient (evaluation)" = "Admission context",
  "Chronic (proxy: >=4 visits/year)" = "Four or more visit dates in a year", "Episodic (<4 visits/year)" = "Fewer than four visit dates in every year",
  "2 (Mild)" = "Mild (2)", "3 (Moderate)" = "Moderate (3)", "4 (Severe)" = "Severe (4)", "Not recorded" = "Not recorded",
  "FKTP only" = "Primary care only", "FKRTL only" = "Hospital only", "FKTP + FKRTL" = "Primary care and hospital",
  "FKTP (Primary)" = "Primary care", "FKRTL Outpatient" = "Hospital outpatient", "FKRTL Inpatient" = "Hospital inpatient",
  "Outpatient (RJTL)" = "Hospital outpatient", "Inpatient (RITL)" = "Hospital inpatient",
  "Public" = "Public hospitals", "Private" = "Private hospitals",
  "PBI (subsidised)" = "Subsidised (PBI)", "PBPU (Self-paying)" = "Informal self-paying (PBPU)", "Non-worker" = "Non-worker (BP)", "PPU" = "Formal-sector employee (PPU)",
  "PBI APBN" = "PBI central-subsidised", "PBI APBD" = "PBI regional-subsidised",
  "Community Health Centre (Puskesmas)" = "Community health centre (Puskesmas)", "Primary Clinic" = "Primary clinic", "General Practitioner" = "General practitioner",
  "Main Clinic" = "Main clinic", "Government" = "Government facility",
  "Class I" = "Ward class I", "Class II" = "Ward class II", "Class III" = "Ward class III",
  "Hospital Class A" = "Hospital class A", "Hospital Class B" = "Hospital class B", "Hospital Class C" = "Hospital class C", "Hospital Class D" = "Hospital class D",
  "Special/Other Hospital" = "Special or other hospital",
  "RS Kelas A" = "Hospital class A", "RS Kelas B" = "Hospital class B", "RS Kelas C" = "Hospital class C", "RS Kelas D" = "Hospital class D",
  "Klinik" = "Clinic", "RS Khusus/Lain" = "Special or other hospital",
  "Bali-Nusra" = "Bali and Nusa Tenggara", "Maluku-Papua" = "Maluku and Papua", "Java" = "Java", "Sumatra" = "Sumatra",
  "Sex" = "Sex", "Age Group" = "Age group", "Membership Segment" = "Membership segment", "Ward Class" = "Ward class", "Island" = "Island", "Diagnostic Group" = "Diagnostic group")
# dl(): display label; keeps a label that has no entry in DISP and replaces any en or em dash by a hyphen
dl <- function(x, map = DISP) {
  if (is.factor(x)) { lv <- levels(x); hit <- lv %in% names(map); lv[hit] <- unname(map[lv[hit]]); lv <- gsub("[\u2013\u2014]", "-", lv); levels(x) <- lv; return(x) }
  x <- as.character(x); hit <- !is.na(x) & x %in% names(map); x[hit] <- unname(map[x[hit]]); gsub("[\u2013\u2014]", "-", x)
}
GRP3 <- setNames(c(NAVY, BLUE, TEAL), levels(pt$grp))      # one colour for each diagnostic group, by name

# ---- a chart has no title, subtitle or source line of its own and a table has no header or source note of its own: the caption in the text carries all ----
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)

th <- function(b = 12) theme_arc(b)
gfmt <- function(g) gt_arc(g)
fmt <- function(x) formatC(round(x), format = "d", big.mark = ",")
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))

# ---- companion tables: addXL keeps the numbers behind an exhibit for the workbook (the sheet names of the earlier editions) -------
XL <- list()
addXL <- function(name, df) { XL[[name]] <<- as.data.frame(df); invisible(df) }

# gtab(): the table of the paper. `df` is the table as the analysis made it (it goes to the workbook under `name`); `labels` renames columns
# (c(column = "Label")); columns in `dec1` and `dec2` show one and two decimals, every other numeric column shows whole numbers with a thousands separator.
gtab <- function(df, name = NULL, labels = NULL, dec1 = character(), dec2 = character(), group = NULL, raw = NULL) {
  if (!is.null(name)) addXL(name, if (is.null(raw)) df else raw)
  d <- as.data.frame(df)
  num <- names(d)[vapply(d, is.numeric, logical(1))]
  g <- if (is.null(group)) gt::gt(d) else gt::gt(d, groupname_col = group)
  d0 <- setdiff(num, c(dec1, dec2))
  if (length(d0)) g <- g |> gt::fmt_number(columns = tidyselect::all_of(d0), decimals = 0, use_seps = TRUE)
  if (length(dec1)) g <- g |> gt::fmt_number(columns = tidyselect::all_of(dec1), decimals = 1, use_seps = TRUE)
  if (length(dec2)) g <- g |> gt::fmt_number(columns = tidyselect::all_of(dec2), decimals = 2, use_seps = TRUE)
  if (!is.null(labels)) g <- g |> gt::cols_label(.list = as.list(labels))
  g |> gt::sub_missing(columns = tidyselect::everything(), missing_text = "-") |> gfmt()
}

# Members of the national scheme in each year (millions), the totals used by the earlier editions to turn weighted patients into a rate per 100,000
# members; the source file of these totals is not in the folder.
denom <- tibble::tibble(yr = 2015:2024,
  jkn = c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6)
jkn24 <- denom$jkn[denom$yr == 2024]
per100k <- function(wt, yr) { d <- denom$jkn[match(yr, denom$yr)]; round(wt / d * 1e5, 0) }

# External community benchmarks of the earlier editions, kept as rounded round numbers (per 100,000 of the population): migraine about 10 per cent and any
# active headache disorder about 50 per cent. The sources of these figures are in the register of numbers (R/11_numbers.R).
BENCH_MIGRAINE <- 10000
BENCH_ANYHEAD  <- 50000
