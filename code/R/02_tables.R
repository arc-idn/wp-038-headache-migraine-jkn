## ============================================================================
## NCD-Y-02  STEP 2: TABLES (mh + pt + hdrrtl -> list A)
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
q_type7 <- function(x, p) unname(quantile(x, p, type = 7))   # = PostgreSQL percentile_cont
rnum <- function(x) as.numeric(x)

A <- list()
A$meta <- list(built = as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def="Pasien nyeri kepala/migrain = >=1 klaim ICD-10 G43 (migrain), G44 (nyeri kepala lain, termasuk tipe tegang), atau R51 (nyeri kepala simtomatik/tak spesifik) pada FKL15A/16/17A/18/SDX (FKRTL) atau FKP15 (FKTP), 2015-2024. Subgrup: migrain (G43), nyeri kepala lain/tegang (G44), tak spesifik (R51).",
  tier2_def="TIER-2 (served-versus-need): klaim terlayani = puncak gunung es. Nyeri kepala/migrain adalah salah satu penyebab YLD (years lived with disability) terbesar namun hampir seluruhnya rawat jalan dan sangat undertreated; angka terlayani JKN adalah fraksi kecil beban populasi sebenarnya. Rate terlayani = gradien DETEKSI & AKSES, BUKAN peta prevalensi/beban.",
  bench_def="Patokan EKSTERNAL perkiraan (jelas dilabeli): prevalensi migrain 1-tahun global ~10% (GBD/literatur); prevalensi SEMUA gangguan nyeri kepala jauh lebih tinggi (~50%+ tipe tegang). Numerator di sini mencakup semua nyeri kepala; perbandingan terhadap patokan migrain-saja bersifat konservatif.",
  neuroimg_def="Neuroimaging bernilai-rendah (proxy): CT scan atau MRI pada klaim nyeri kepala (INA-CBG FKL19A, string; hanya valid 2017+). Choosing Wisely merekomendasikan MENGHINDARI neuroimaging rutin untuk nyeri kepala tanpa komplikasi; sebagian imaging tetap tepat (red flags) -> ini PROXY over-use, bukan angka bernilai-rendah tervalidasi.",
  chronic_def="Kronik vs episodik (proxy frekuensi): 'kronik' = pasien dengan >=4 tanggal-kunjungan nyeri kepala berbeda dalam satu tahun kalender (proxy kontak intensitas tinggi), sisanya 'episodik'. Klaim tak mengukur hari-nyeri/bulan (definisi klinis migrain kronik >=15 hari/bulan) -> ini proxy, bukan diagnosis kronik.",
  r51_note="R51 (nyeri kepala tak spesifik) adalah KODE SIMTOM, bukan diagnosis gangguan; disertakan sebagai subgrup namun ditandai non-spesifik di semua tampilan (celah kualitas coding / kapasitas diagnostik).",
  cost_def="Biaya = FKL48 (biaya verifikasi / verified-paid), tertimbang PSTV15, /1e9 = miliar Rupiah.",
  years="2015-2024", weight="PSTV15 (proyeksi nasional)", rank_lab=RANK_LAB,
  mh_rows = nrow(mh), mh_pids = length(mhpid), case_pids = length(hmpid), fktp_tabs = FKTP_TABLES)
## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
A$cohort_flow <- data.frame(
  member_cohort = ref_counts$member_cohort, any_fkrtl_claim = ref_counts$any_fkrtl_claim,
  hdr_dx_pts = n_distinct(mh$pid[mh$hdr_strict & mh$src == "FKRTL" & !is.na(mh$code)]),
  migraine_pts = n_distinct(mh$pid[mh$migraine %in% TRUE]),
  fktp_hdr_pts = n_distinct(mh$pid[mh$src == "FKTP"]),
  analytic_cohort = length(mhpid))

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
## subtype trend (migraine/other/unspecified per year)
A$subtype_year <- A$prev_year |> group_by(yr, grp) |>
  summarise(raw_pts = sum(raw_pts), wt_pts = sum(wt_pts), .groups = "drop")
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

## ===========================================================================
## THEME-SPECIFIC: low-value neuroimaging / management-intensity proxy / chronic-episodic / age-sex
## ===========================================================================
## --- low-value NEUROIMAGING (Choosing Wisely overuse) proxy; text-identified, so valid 2017+ only ---
fk <- mh |> filter(src == "FKRTL")
A$neuroimg_year <- fk |> filter(!is.na(d)) |> mutate(dy = as.integer(format(d, "%Y"))) |> group_by(pid, dy) |>
  summarise(w = mxn(w), img = if (all(is.na(neuroimg))) NA else any(neuroimg, na.rm = TRUE), .groups = "drop") |>
  filter(dy >= 2017) |> group_by(yr = dy) |>
  summarise(raw_pts = n(), raw_img = sum(img %in% TRUE), wt_pts = wsum(w), wt_img = wsum(w[img %in% TRUE]),
            pct_img = pg_round(100 * sum(img %in% TRUE) / n(), 1), .groups = "drop") |> arrange(yr) |> as.data.frame()
# overall coverage among headache patients with any 2017+ FKRTL contact
npo <- fk |> filter(yr >= 2017) |> group_by(pid) |>
  summarise(img = if (all(is.na(neuroimg))) NA else any(neuroimg, na.rm = TRUE),
            outp = any(lvl == "fkrtl_out"), inp = any(lvl == "fkrtl_inp"), .groups = "drop")
A$neuroimg_overall <- data.frame(n_pts = nrow(npo), n_img = sum(npo$img %in% TRUE),
  pct_img = pg_round(100 * sum(npo$img %in% TRUE) / nrow(npo), 1),
  n_img_outp_only = sum(npo$img %in% TRUE & npo$outp & !npo$inp)) |>
  mutate(pct_img_that_is_outp_only = pg_round(100 * n_img_outp_only / n_img, 1))
A$neuroimg_overall <- A$neuroimg_overall[, c("n_pts", "n_img", "pct_img", "n_img_outp_only", "pct_img_that_is_outp_only")]
# neuroimaging split: outpatient-context (more likely low-value) vs inpatient-context
A$neuroimg_setting <- fk |> filter(neuroimg %in% TRUE, yr >= 2017) |>
  group_by(setting = ifelse(lvl == "fkrtl_inp", "Rawat inap (evaluasi)", "Rawat jalan (potensi bernilai-rendah)")) |>
  summarise(raw_claims = n(), wt_claims = wsum(w), .groups = "drop") |> arrange(desc(wt_claims)) |> as.data.frame()

## --- management-intensity proxy: FKTP visits per patient-year ---
A$mgmt_intensity_year <- mh |> filter(src == "FKTP") |> group_by(pid, yr) |> summarise(n = n(), .groups = "drop") |>
  group_by(yr) |> summarise(n_pt_years = n(), mean_visits = pg_round(mean(n), 2), median_visits = q_type7(n, .5), .groups = "drop") |>
  arrange(yr) |> as.data.frame()

## --- chronic vs episodic (visit-frequency proxy) ---
vy <- mh |> filter(!is.na(d)) |> group_by(pid, yr) |> summarise(nd = n_distinct(d), w = mxn(w), .groups = "drop")
pm <- vy |> group_by(pid) |> summarise(mx = max(nd), w = max(w), .groups = "drop")
A$chronic <- pm |> group_by(frekuensi = ifelse(mx >= 4, "Kronik (proxy: >=4 kunjungan/tahun)", "Episodik (<4 kunjungan/tahun)")) |>
  summarise(raw_pts = n(), wt_pts = wsum(w), .groups = "drop") |> arrange(desc(wt_pts)) |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |> as.data.frame()
A$chronic_year <- vy |> group_by(yr) |>
  summarise(raw_pts = n(), wt_pts = wsum(w), wt_chronic = wsum(w[nd >= 4]), pct_chronic = pg_round(100 * sum(w[nd >= 4]) / sum(w), 1), .groups = "drop") |>
  arrange(yr) |> as.data.frame()
# migraine-specific chronic proxy (G43 patients only)
vym <- mh |> filter(migraine %in% TRUE, !is.na(d)) |> group_by(pid, yr) |> summarise(nd = n_distinct(d), w = mxn(w), .groups = "drop")
pmm <- vym |> group_by(pid) |> summarise(mx = max(nd), w = max(w), .groups = "drop")
A$chronic_migraine <- pmm |> summarise(n_migraine_pts = n(), n_chronic = sum(mx >= 4),
  pct_chronic = pg_round(100 * sum(mx >= 4) / n(), 1), wt_migraine = wsum(w), wt_chronic = wsum(w[mx >= 4])) |> as.data.frame()

## --- age-sex structure (headache: working-age and female skew) ---
A$peds_elderly <- pt |> filter(!is.na(age)) |> summarise(
  n_raw = n(), wt = round(sum(w)),
  pct_peds = round(100 * sum(w[age < 18]) / sum(w), 1),
  pct_18_59 = round(100 * sum(w[age >= 18 & age < 60]) / sum(w), 1),
  pct_elderly = round(100 * sum(w[age >= 60]) / sum(w), 1),
  raw_peds = sum(age < 18), raw_elderly = sum(age >= 60))
A$sex_share <- pt |> filter(sex %in% c(1, 2)) |> summarise(
  n_raw = n(), pct_female = round(100 * sum(w[sex == 2]) / sum(w), 1),
  pct_female_migraine = round(100 * sum(w[sex == 2 & any_migraine]) / pmax(sum(w[any_migraine]), 1), 1))
A$age_dist <- pt |> filter(!is.na(age_kat)) |> count(age_kat, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, !is.na(age_kat)), age_kat, name = "raw_pts"), by = "age_kat") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1))

## ---- PILLAR B: FKTP ---------------------------------------------------------
A$fktp_dx <- mh |> filter(src == "FKTP") |> group_by(grank) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |>
  arrange(desc(wt)) |> mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$fktp_year <- mh |> filter(src == "FKTP") |> group_by(yr) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(yr)
ptc <- pt |> mutate(grpc = case_when(any_fktp & any_fkrtl ~ "FKTP + FKRTL", any_fktp & !any_fkrtl ~ "FKTP saja",
                                     !any_fktp & any_fkrtl ~ "FKRTL saja", TRUE ~ "Lainnya"))
A$coverage <- ptc |> count(grpc, wt = w, name = "wt") |> left_join(count(ptc, grpc, name = "raw"), by = "grpc") |>
  mutate(pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL severity/LOS/setting ----------------------------------
A$util_year <- mh |> group_by(yr, lvl) |> summarise(raw_visits = n(), wt_visits = wsum(w), .groups = "drop") |>
  arrange(yr, lvl) |>
  mutate(level = recode(lvl, fktp = "FKTP (Primer)", fkrtl_out = "FKRTL Rawat Jalan", fkrtl_inp = "FKRTL Rawat Inap"))
los_rows <- mh |> filter(lvl == "fkrtl_inp", hdr_strict, !is.na(dis), !is.na(d)) |> mutate(los = as.numeric(dis - d)) |>
  filter(los >= 0, los <= 365)
A$los <- los_rows |> group_by(grank) |>
  summarise(n_inp = n(), mean_los = pg_round(mean(los), 1), median_los = q_type7(los, .5),
            q1 = q_type7(los, .25), q3 = q_type7(los, .75), .groups = "drop") |> arrange(grank) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$los_class <- los_rows |>
  mutate(kelas_rs = case_when(htype %in% c(1, 5, 9) ~ "RS Kelas A", htype %in% c(2, 6, 10) ~ "RS Kelas B",
    htype %in% c(3, 7, 11) ~ "RS Kelas C", htype %in% c(4, 8, 12) ~ "RS Kelas D", htype %in% 25 ~ "Klinik", TRUE ~ "RS Khusus/Lain")) |>
  group_by(kelas_rs) |> summarise(n_inp = n(), mean_los = pg_round(mean(los), 1), median_los = q_type7(los, .5), .groups = "drop") |>
  arrange(desc(n_inp))
A$setting_split <- mh |> filter(src == "FKRTL") |>
  group_by(setting = ifelse(lvl == "fkrtl_inp", "Rawat Inap (RITL)", "Rawat Jalan (RJTL)")) |>
  summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt))
A$ownership <- mh |> filter(src == "FKRTL") |>
  group_by(owner = ifelse(own %in% 9, "Swasta", ifelse(own %in% 1:8, "Publik", "Lainnya"))) |>
  summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt))
A$emergency_year <- mh |> filter(src == "FKRTL") |> group_by(yr) |>
  summarise(raw_igd = sum(poli %in% c(7, 14)), tot_fkrtl = n(), wt_igd = wsum(w[poli %in% c(7, 14)]), .groups = "drop") |>
  arrange(yr) |> mutate(pct_igd = round(100 * raw_igd / tot_fkrtl, 1))
# severity distribution (FKL23 INA-CBG casemix severity; 2 = mild, 3 = moderate, 4 = severe; 1 = outpatient label)
A$severity_dist <- mh |> filter(lvl == "fkrtl_inp", hdr_strict) |>
  group_by(severity = case_when(sev %in% 2 ~ "2 (Ringan)", sev %in% 3 ~ "3 (Sedang)", sev %in% 4 ~ "4 (Berat)", TRUE ~ "Tidak tercatat")) |>
  summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(severity) |>
  mutate(pct = round(100 * raw / sum(raw), 1))

## ---- PILLAR D: referral & connectivity (all hospital claims of the patients) ----
A$referral_rate_year <- hdrrtl |> mutate(yr = as.integer(year), via = !is.na(FKP02) & btrim(FKP02) != "") |>
  group_by(yr) |> summarise(pct_via_fktp = pg_round(100 * sum(via) / n(), 1), .groups = "drop") |> arrange(yr)
A$referrer_type <- hdrrtl |> filter(!is.na(FKL28), FKL28 != 98) |> group_by(code = as.integer(FKL28)) |>
  summarise(raw = n(), .groups = "drop") |> arrange(desc(raw)) |>
  mutate(perujuk = recode(code, `1` = "Puskesmas", `2` = "Rumah Sakit", `3` = "Klinik Pratama", `4` = "Dokter Umum",
    `5` = "Klinik Utama", `6` = "Apotik", `7` = "Dokter Gigi", `8` = "Laboratorium", `9` = "Pemerintah", .default = "Lainnya"),
    pct = round(100 * raw / sum(raw), 1))
rg <- hdrrtl |> filter(!is.na(FKL25), FKL25 != 98)
A$referral_geo <- data.frame(
  same_kab = sum(rg$FKL05 == rg$FKL25 & rg$FKL06 == rg$FKL26, na.rm = TRUE),
  cross_kab = sum(rg$FKL05 == rg$FKL25 & rg$FKL06 != rg$FKL26, na.rm = TRUE),
  cross_prov = sum(rg$FKL05 != rg$FKL25, na.rm = TRUE), tot = nrow(rg))

## ---- PILLAR E: member <-> facility geography -------------------------------
mm <- members[!is.na(members$PSTV09) & !is.na(members$PSTV13), ]
A$mf_geo <- data.frame(tot = nrow(mm), same_prov = pg_round(100 * sum(mm$PSTV09 == mm$PSTV13) / nrow(mm), 1),
                       same_kab = pg_round(100 * sum(mm$PSTV10 == mm$PSTV14, na.rm = TRUE) / nrow(mm), 1))
A$mf_geo_prov <- mm |> group_by(prov = as.integer(PSTV09)) |>
  summarise(members = n(), pct_same_kab = pg_round(100 * sum(PSTV10 == PSTV14, na.rm = TRUE) / n(), 1), .groups = "drop") |>
  filter(members >= 50) |> as.data.frame()

## ---- PILLAR F: process / outcome / mortality -------------------------------
A$mort_inhosp <- mh |> filter(src == "FKRTL", fkl14 %in% 3) |> group_by(yr) |>
  summarise(raw_deaths = n(), wt_deaths = wsum(w), .groups = "drop") |> arrange(yr)
A$mort_overall <- list(n_pts = nrow(pt), deaths_pstv18 = sum(!is.na(pt$dyear)),
  deaths_pstv18_wt = round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct = round(100 * sum(!is.na(pt$dyear)) / nrow(pt), 2))
A$cfr_inp <- mh |> filter(lvl == "fkrtl_inp", hdr_strict) |>
  summarise(n_inp = n(), n_death = sum(fkl14 %in% 3)) |> mutate(cfr_pct = pg_round(100 * n_death / n_inp, 3))
# continuity: interval between successive headache hospital visits (follow-up proxy)
gp_ <- fk |> filter(!is.na(d)) |> arrange(pid, d) |> group_by(pid) |> mutate(gap = as.numeric(d - lag(d))) |> ungroup()
gp_ <- gp_[!is.na(gp_$gap) & gp_$gap > 0, ]
A$visit_gap <- data.frame(n_gaps = nrow(gp_), median_gap = round(q_type7(gp_$gap, .5)),
                          pct_gap_gt365 = pg_round(100 * sum(gp_$gap > 365) / nrow(gp_), 1))
# retention / disengagement (chronic headache needs continuous management)
A$retention <- pt |> summarise(n = n(),
  median_years_active = median(n_years_active, na.rm = TRUE),
  pct_single_year = round(100 * mean(n_years_active == 1), 1),
  pct_ge3_years = round(100 * mean(n_years_active >= 3), 1),
  wt_pct_single = round(100 * sum(w[n_years_active == 1]) / sum(w), 1))

## ---- PILLAR G: comorbidity (FKL15A + SDX) ----------------------------------
N_HDR <- nrow(pt); A$n_hdr_pts <- N_HDR
cm <- hdrrtl[hdrrtl$PSTV01 %in% mhpid, ]
dx <- toupper(cm$FKL15A); sdx <- toupper(cm$SDX)
# Edition 3 (PI decision A, 10 Oct 2026): the code pattern is anchored as a whole. In editions 1 and 2 an alternation such as
# 'H81|R42' was written "^H81|R42", so only the first branch was anchored to the start of the code (the SQL did the same).
cmd <- function(p) n_distinct(cm$PSTV01[or3(rx(dx, paste0("^(", p, ")")), rx(sdx, paste0("(^|[^A-Z])(", p, ")"))) %in% TRUE])
cm_n <- c(depression = cmd("F3[2-3]"), anxiety = cmd("F4[0-1]"), ht = cmd("I1[0-5]"), vertigo = cmd("H81|R42"),
          sleep = cmd("G47|F51"), sinus = cmd("J01|J32"), stroke = cmd("I6"), dyspepsia = cmd("K21|K30"),
          dm = cmd("E1[0-4]"), refraction = cmd("H5[2-3]"))
A$comorbid <- data.frame(key = names(cm_n), n_pts = unname(cm_n)) |>
  mutate(komorbid = recode(key, depression = "Depresi (F32-33)", anxiety = "Ansietas (F40-41)",
    ht = "Hipertensi (I10-15)", vertigo = "Vertigo/Pusing (H81/R42)", sleep = "Gangguan Tidur (G47/F51)",
    sinus = "Sinusitis (J01/J32)", stroke = "Stroke (I60-69)", dyspepsia = "Dispepsia/GERD (K21/K30)",
    dm = "Diabetes (E10-14)", refraction = "Gangguan Refraksi Mata (H52-53)"),
    n_pts = as.numeric(n_pts), pct = round(100 * n_pts / N_HDR, 1)) |> arrange(desc(n_pts)) |> select(komorbid, n_pts, pct)
# Count of comorbidity groups per patient. As in the original query the tests read FKL15A and SDX as stored (not
# upper-cased); a patient whose claims are all missing in a group has a missing total, and a missing total falls
# into the "3+" row (SQL: the CASE finds no match and takes ELSE).
flag <- function(p1, p2 = p1) as.integer(or3(rx(cm$FKL15A, paste0("^", p1)), rx(cm$SDX, paste0("(^|[^A-Z])", p2))))
ncc_part <- function(v) tapply(v, cm$PSTV01, function(x) if (all(is.na(x))) NA_integer_ else max(x, na.rm = TRUE))
ncc <- ncc_part(flag("F3[2-3]")) + ncc_part(flag("F4[0-1]")) + ncc_part(flag("I1[0-5]")) +
  ncc_part(as.integer(or3(rx(cm$FKL15A, "^H81|^R42"), rx(cm$SDX, "(^|[^A-Z])H81|(^|[^A-Z])R42")))) +
  ncc_part(as.integer(or3(rx(cm$FKL15A, "^G47|^F51"), rx(cm$SDX, "(^|[^A-Z])G47|(^|[^A-Z])F51"))))
A$comorbid_count <- data.frame(ncc = as.vector(ncc)) |>
  mutate(n_komorbid = ifelse(ncc %in% 0, "0", ifelse(ncc %in% 1, "1", ifelse(ncc %in% 2, "2", "3+")))) |>
  count(n_komorbid, name = "n_pts") |> arrange(n_komorbid) |>
  mutate(n_pts = as.numeric(n_pts), pct = round(100 * n_pts / sum(n_pts), 1))

## ---- PILLAR H: economics (FKL48 verified-paid) -----------------------------
cst <- mh |> filter(src == "FKRTL", !is.na(cost))
bil1 <- function(x) pg_round(sum(x) / 1e9, 1)
bil2 <- function(x) pg_round(sum(x) / 1e9, 2)
A$cost_year <- cst |> group_by(yr) |>
  summarise(n_claims = n(), total_bil_idr = bil1(cost * w), mean_cost = pg_round(mean(cost)), median_cost = q_type7(cost, .5), .groups = "drop") |>
  arrange(yr)
# neuroimaging cost trend vs all-headache cost (2017+ for the imaging series)
A$cost_neuroimg_year <- cst |> filter(yr >= 2017) |> group_by(yr) |>
  summarise(neuroimg_bil = bil2((cost * w)[neuroimg %in% TRUE]), all_hdr_bil = bil2(cost * w),
            n_neuroimg_claims = sum(neuroimg %in% TRUE), .groups = "drop") |> arrange(yr)
A$cost_setting <- cst |> group_by(kategori = ifelse(neuroimg %in% TRUE, "Klaim dengan neuroimaging (CT/MRI)",
    ifelse(lvl == "fkrtl_inp", "Rawat inap nyeri kepala (non-imaging)", "Rawat jalan nyeri kepala (non-imaging)"))) |>
  summarise(n_claims = n(), total_bil_idr = bil2(cost * w), mean_cost = pg_round(mean(cost)), .groups = "drop") |>
  arrange(desc(total_bil_idr))
A$cbg_top <- cst |> filter(!is.na(cbg), cbg != "") |> group_by(cbg) |>
  summarise(n_claims = n(), total_bil_idr = bil2(cost * w), mean_cost = pg_round(mean(cost)), .groups = "drop") |>
  arrange(desc(total_bil_idr)) |> slice_head(n = 15)
# Pareto (weighted cost concentration)
pc <- pt |> filter(!is.na(total_cost) & total_cost > 0) |> arrange(desc(total_cost)) |>
  mutate(wc = total_cost * w, cum = cumsum(wc) / sum(wc), cump = cumsum(w) / sum(w))
A$pareto <- data.frame(top_pct = c(1, 5, 10, 20),
  spend_share = sapply(c(.01, .05, .10, .20), function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
A$cost_total_bil <- round(sum(pt$total_cost * pt$w, na.rm = TRUE) / 1e9, 1)
A$neuroimg_cost_total_bil <- round(sum(pt$neuroimg_cost * pt$w, na.rm = TRUE) / 1e9, 1)

## ===========================================================================
## Table 1 - sample characteristics (FKTP / FKRTL / Overall / General Pop)
## ===========================================================================
isl_of <- function(prov) ifelse(prov >= 11 & prov <= 21, "Sumatera", ifelse(prov >= 31 & prov <= 36, "Jawa",
  ifelse(prov >= 51 & prov <= 53, "Bali-Nusra", ifelse(prov >= 61 & prov <= 65, "Kalimantan",
  ifelse(prov >= 71 & prov <= 76, "Sulawesi", ifelse(prov >= 81, "Maluku-Papua", NA_character_))))))
g1 <- bind_rows(
  genm |> filter(sex %in% c(1, 2)) |> mutate(chr = "Jenis Kelamin", level = ifelse(sex == 1, "Laki-laki", "Perempuan")),
  genm |> filter(age >= 0 & age <= 110) |> mutate(chr = "Kelompok Usia", level = case_when(age < 18 ~ "<18", age < 40 ~ "18-39", age < 60 ~ "40-59", TRUE ~ ">=60")),
  genm |> filter(seg %in% 1:5) |> mutate(chr = "Segmentasi (Membership)", level = recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN",
    `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")),
  genm |> filter(kelas %in% 1:3) |> mutate(chr = "Kelas Rawat", level = recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III")),
  genm |> filter(!is.na(prov)) |> mutate(chr = "Pulau", level = isl_of(prov)))
gen <- g1 |> filter(!is.na(level)) |> group_by(chr, level) |> summarise(w = sum(w), n = sum(n), .groups = "drop") |>
  group_by(chr) |> mutate(pct = pg_round(100 * w / sum(w), 1)) |> ungroup() |> select(chr, level, pct, n) |> as.data.frame()
A$genpop_dist <- gen |> rename(char = chr)
gp_n <- data.frame(raw = sum(genm$n), wt = pg_round(sum(genm$w)))
pt$island <- coalesce(prov_lu$island[match(pt$prov, prov_lu$prov)], "Tidak diketahui")
wdist <- function(df, var, lab) {
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing", "Tidak diketahui")) |>
    count(level = as.character(.data[[var]]), wt = w, name = "n") |>
    mutate(pct = round(100 * n / sum(n), 1), char = lab) |> select(char, level, pct)
}
col_long <- function(df, with_grp) {
  out <- bind_rows(wdist(df, "sex_lab", "Jenis Kelamin"), wdist(df, "age_kat", "Kelompok Usia"),
    wdist(df, "seg_lab", "Segmentasi (Membership)"), wdist(df, "kelas_lab", "Kelas Rawat"),
    wdist(df, "island", "Pulau"))
  if (with_grp) out <- bind_rows(out, wdist(df, "grp", "Kelompok Diagnostik"))
  out
}
char_order <- c("Jenis Kelamin", "Kelompok Usia", "Segmentasi (Membership)", "Kelas Rawat", "Pulau", "Kelompok Diagnostik")
o  <- col_long(pt, TRUE) |> rename(Overall = pct)
ff <- col_long(filter(pt, any_fktp), TRUE) |> rename(FKTP = pct)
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
## NOTE (Tier-2): served-rate = DETECTION & ACCESS gradient, NOT prevalence/burden.
## ===========================================================================
A$genpop_prov <- genm |> filter(!is.na(prov)) |> group_by(prov) |> summarise(raw = sum(n), wt = pg_round(sum(w)), .groups = "drop") |> as.data.frame()
A$genpop_seg <- genm |> filter(seg %in% 1:5) |> group_by(seg) |> summarise(raw = sum(n), wt = pg_round(sum(w)), .groups = "drop") |> arrange(seg) |> as.data.frame()
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, served_wt = wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt = wt), by = "prov") |>
  filter(!is.na(genpop_wt) & genpop_wt > 0 & !is.na(prov_name)) |>
  mutate(rate_per100k = round(served_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
hdr_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt = w, name = "served_wt")
A$ses_gradient <- hdr_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
  mutate(segmen = seg_lab_map[as.character(seg)],
         pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
         rate_per1000 = round(served_wt / genpop_wt * 1000, 2)) |> arrange(desc(rate_per1000))
# SPECIALIST (FKRTL) headache access by segment (neurology access)
spec_seg <- pt |> filter(seg %in% 1:5, any_fkrtl) |> count(seg, wt = w, name = "spec_wt")
A$ses_gradient_spec <- spec_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
  mutate(segmen = seg_lab_map[as.character(seg)],
         pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
         rate_per100k = round(spec_wt / genpop_wt * 1e5, 1)) |> arrange(desc(rate_per100k))
# SPECIALIST (FKRTL) headache served-rate per province (specialist-access map / deserts)
spec_prov <- pt |> filter(any_fkrtl) |> count(prov, wt = w, name = "spec_wt")
A$spec_rate_prov <- spec_prov |> left_join(prov_lu, by = "prov") |>
  left_join(A$genpop_prov |> select(prov, genpop_wt = wt), by = "prov") |>
  filter(!is.na(genpop_wt) & genpop_wt > 0 & !is.na(prov_name)) |>
  mutate(rate_per100k = round(spec_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop > 0) |>
  mutate(repr = round(Overall / GeneralPop, 2)) |> select(char, level, Overall, GeneralPop, repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(served_wt = sum(served_wt), genpop_wt = sum(genpop_wt), .groups = "drop") |>
  mutate(rate_per100k = round(served_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))
# age-standardised served-rate by segment (direct standardisation to the general-pop age structure)
agek <- function(a) case_when(a < 18 ~ "<18", a < 40 ~ "18-39", a < 60 ~ "40-59", TRUE ~ ">=60")
genm_age_seg <- genm |> filter(seg %in% 1:5, age >= 0, age <= 110) |> group_by(seg, ak = agek(age)) |>
  summarise(wt = pg_round(sum(w)), .groups = "drop")
genm_age_std <- genm |> filter(age >= 0, age <= 110) |> group_by(ak = agek(age)) |> summarise(wt = pg_round(sum(w)), .groups = "drop")
hdr_age_seg <- pt |> filter(seg %in% 1:5, !is.na(age_kat)) |> count(seg, ak = as.character(age_kat), wt = w, name = "served_wt")
std_w <- genm_age_std |> mutate(sw = wt / sum(wt)) |> select(ak, sw)
A$age_std_seg <- hdr_age_seg |> left_join(genm_age_seg |> select(seg, ak, genpop_wt = wt), by = c("seg", "ak")) |>
  filter(!is.na(genpop_wt) & genpop_wt > 0) |>
  mutate(rate = served_wt / genpop_wt) |> left_join(std_w, by = "ak") |>
  group_by(seg) |> summarise(std_rate_per1000 = round(sum(rate * sw, na.rm = TRUE) * 1000, 2), .groups = "drop") |>
  mutate(segmen = seg_lab_map[as.character(seg)], pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI")) |>
  arrange(desc(std_rate_per1000))

A$pt <- pt
message(sprintf("02_tables: %d objects", length(A)))
