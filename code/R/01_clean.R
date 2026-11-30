## ============================================================================
## NCD-Y-02  STEP 1: CLEANING (analysis/data/ -> headache and migraine claims and patients)
##
## Reads only files in analysis/data/ (made once by 00_extract.R) and builds:
##   hdrrtl      every FKRTL claim 2015-2024 of every person with a headache hospital claim
##   mh          one row per headache contact: FKRTL claims that meet the case definition
##               plus FKTP claims coded G43/G44/R51, with the member's demographics attached
##   pt          one row per headache patient (all their contacts summarised)
##   genm        the general JKN membership (one record per person) used as comparison
##
## Sourced by the report (report_headache_migraine.Rmd); can also be run on its own:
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

# Case definition. A person is a headache or migraine patient when ANY hospital (FKRTL) claim of 2015-2024
# carries G43 (migraine), G44 (other headache syndromes, including tension-type) or R51 (headache, a
# symptom code, non-specific):
#   (a) the diagnosis field FKL15A, FKL16, FKL17A or FKL18 starts with G43, G44 or R51; or
#   (b) the secondary diagnoses SDX contain one of them (not glued to a letter before it).
# A primary-care (FKTP) contact counts when the first three characters of FKP15 are G43, G44 or R51.
HM_CODES <- c("G43", "G44", "R51")
HM_RX <- "^(G43|G44|R51)"
SDX_RX <- "(^|[^A-Z])(G43|G44|R51)"

# Cost field: FKL48 (verified / paid amount), kept when it is above zero.
# Low-value neuroimaging proxy: the INA-CBG package text (FKL19A) names a CT scan or an MRI. FKL19A holds
# numeric codes before 2017 and text from 2017, so this series only exists from 2017 (see the report).
NEUROIMG_RX <- "CT[ -]?SCAN|CTSCAN|MAGNETIC RESONANCE|\\bMRI\\b|TOMOGRAFI KOMPUTER"

# Diagnostic group: migraine (G43) first, other/tension headache (G44) second, the symptom code R51 last.
# A patient takes the most specific group among all their contacts (the smallest rank).
RANK_LAB <- c("Migrain (G43)", "Nyeri Kepala Lain/Tegang (G44)", "Nyeri Kepala Tak Spesifik (R51)")
glab <- function(r) ifelse(!is.na(r) & r >= 1 & r <= 3, RANK_LAB[r], "Nyeri Kepala Tak Spesifik (R51)")
grank_of <- function(code) ifelse(code %in% "G43", 1L, ifelse(code %in% "G44", 2L, 3L))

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
rx <- function(x, p, perl = FALSE) ifelse(is.na(x), NA, grepl(p, x, perl = perl))   # NA stays NA, like SQL ~
or3 <- function(...) Reduce(function(a, b) ifelse(a %in% TRUE | b %in% TRUE, TRUE, ifelse(is.na(a) | is.na(b), NA, FALSE)), list(...))
left_n <- function(x, n) substr(x, 1, n)
code3 <- function(x) toupper(left_n(btrim(x), 3))                      # upper(left(trim(x), 3))
in_codes <- function(x) ifelse(is.na(x), NA, code3(x) %in% HM_CODES)
mxn <- function(x) if (all(is.na(x))) x[NA_integer_][1] else max(x, na.rm = TRUE)   # SQL max()
mnn <- function(x) if (all(is.na(x))) x[NA_integer_][1] else min(x, na.rm = TRUE)   # SQL min()

# Does this FKRTL claim carry a headache code? (NA when every diagnosis field is missing and nothing matched)
hm_dx_bool <- function(d) or3(rx(toupper(d$FKL15A), HM_RX), rx(toupper(d$FKL16), HM_RX), rx(toupper(d$FKL17A), HM_RX),
                              rx(toupper(d$FKL18), HM_RX), rx(toupper(d$SDX), SDX_RX))
# Migraine (G43) on any diagnosis field of the claim.
migraine_bool <- function(d) or3(rx(toupper(d$FKL15A), "^G43"), rx(toupper(d$FKL16), "^G43"), rx(toupper(d$FKL17A), "^G43"),
                                 rx(toupper(d$FKL18), "^G43"), rx(toupper(d$SDX), "(^|[^A-Z])G43"))
# The code a claim is filed under: first match in FKL15A, FKL17A, FKL16, FKL18, then the first one inside SDX.
nc <- function(x) ifelse(code3(x) %in% HM_CODES, code3(x), NA_character_)
sdx_code <- function(sdx) { u <- toupper(sdx); m <- regexpr("G43|G44|R51", u); ifelse(m > 0, substr(u, m, m + 2), NA_character_) }
hm_dx_code <- function(d) dplyr::coalesce(nc(d$FKL15A), nc(d$FKL17A), nc(d$FKL16), nc(d$FKL18), sdx_code(d$SDX))

## ---- 3. HOSPITAL CLAIMS: who is a patient, and which claims count ------------------
fkrtl_raw <- readRDS(file.path(DATA, "fkrtl_hm_claims.rds"))
fkrtl_raw <- fkrtl_raw[fkrtl_raw$year %in% YEARS, ]
fkrtl_raw$hm_hit <- hm_dx_bool(fkrtl_raw) %in% TRUE
hmpid <- unique(fkrtl_raw$PSTV01[fkrtl_raw$hm_hit])      # people with a headache FKRTL claim (the case pids)
hdrrtl <- fkrtl_raw[fkrtl_raw$PSTV01 %in% hmpid, ]       # all their FKRTL claims

hit <- hdrrtl[hdrrtl$hm_hit, ]
fkrtl_mh <- hit |>
  transmute(pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), birth = as.Date(PSTV03), seg = as.integer(PSTV08),
    kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10), dyear = as.integer(PSTV18),
    yr = as.integer(year), src = "FKRTL", lvl = ifelse(FKL10 %in% 2, "fkrtl_inp", "fkrtl_out"),
    d = as.Date(FKL03), dis = as.Date(FKL04), cost = ifelse(FKL48 > 0, FKL48, NA_real_), fkl14 = as.integer(FKL14),
    own = as.integer(FKL07), htype = as.integer(FKL09), poli = as.integer(FKL11), sev = as.integer(FKL23),
    cbg = toupper(btrim(FKL19A)), code = hm_dx_code(hit), hdr_strict = TRUE,
    migraine = migraine_bool(hit), neuroimg = rx(toupper(FKL19A), NEUROIMG_RX, perl = TRUE))

## ---- 4. PRIMARY-CARE CLAIMS ----------------------------------------------------
fktp_raw <- readRDS(file.path(DATA, "fktp_hm_claims.rds"))
fktp_raw$yr <- as.integer(format(fktp_raw$date_kap, "%Y"))
fktp_raw <- fktp_raw[fktp_raw$yr %in% YEARS & in_codes(fktp_raw$FKP15) %in% TRUE, ]
fktp_mh <- fktp_raw |>
  transmute(pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), birth = as.Date(PSTV03), seg = as.integer(PSTV08),
    kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10), dyear = NA_integer_, yr = yr,
    src = "FKTP", lvl = "fktp", d = as.Date(date_kap), dis = as.Date(date_kap), cost = NA_real_, fkl14 = NA_integer_,
    own = NA_integer_, htype = NA_integer_, poli = NA_integer_, sev = NA_integer_, cbg = NA_character_,
    code = code3(FKP15), hdr_strict = TRUE, migraine = rx(toupper(FKP15), "^G43"), neuroimg = FALSE)
FKTP_TABLES <- sort(unique(readRDS(file.path(DATA, "fktp_hm_claims.rds"))$source_table))

mh <- bind_rows(fkrtl_mh, fktp_mh)
mh$grank <- grank_of(mh$code)
mhpid <- unique(mh$pid)

## ---- 5. PATIENTS: one row per person ---------------------------------------------
pt <- mh |> group_by(pid) |>
  summarise(w = mxn(w), sex = mxn(sex), birth = mnn(birth), seg = mxn(seg), kelas = mxn(kelas), prov = mxn(prov),
    kab = mxn(kab), dyear = mxn(dyear), first_yr = min(yr), last_yr = max(yr), n_years_active = n_distinct(yr),
    n_fktp = sum(lvl == "fktp"), n_rjtl = sum(lvl == "fkrtl_out"), n_ritl = sum(lvl == "fkrtl_inp"),
    any_migraine = if (all(is.na(migraine))) NA else any(migraine, na.rm = TRUE),
    any_neuroimg = if (all(is.na(neuroimg))) NA else any(neuroimg, na.rm = TRUE),
    n_neuroimg_dates = n_distinct(d[neuroimg %in% TRUE & !is.na(d)]),
    total_cost = if (all(is.na(cost))) NA_real_ else sum(cost, na.rm = TRUE),
    neuroimg_cost = if (all(is.na(cost[neuroimg %in% TRUE]))) NA_real_ else sum(cost[neuroimg %in% TRUE], na.rm = TRUE),
    primary_rank = min(grank), .groups = "drop")
pt <- pt |> mutate(across(c(any_migraine, any_neuroimg), ~ coalesce(.x, FALSE)), n_neuroimg_dates = coalesce(n_neuroimg_dates, 0L))
pt <- pt |> mutate(grp = factor(glab(primary_rank), levels = RANK_LAB),
  age = first_yr - year(birth), age = ifelse(age < 0 | age > 110, NA, age),
  age_kat = cut(age, c(-Inf, 17, 39, 59, Inf), labels = c("<18", "18-39", "40-59", ">=60")),
  sex_lab = recode(sex, `1` = "Laki-laki", `2` = "Perempuan", .default = "Tidak diketahui"),
  seg_lab = recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU", .default = "Missing"),
  pbi = case_when(seg %in% c(2, 3) ~ "PBI (Disubsidi)", seg %in% c(1, 4, 5) ~ "Non-PBI", TRUE ~ "Missing"),
  kelas_lab = recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III", .default = "Missing"),
  # care pathway: managed at FKTP only vs reaching a specialist (neurology) FKRTL
  care_path = case_when(n_fktp > 0 & (n_rjtl + n_ritl) > 0 ~ "FKTP + spesialis (FKRTL)",
                        n_fktp > 0 ~ "FKTP saja (primer)",
                        (n_rjtl + n_ritl) > 0 ~ "Spesialis (FKRTL) saja", TRUE ~ "Lainnya"),
  visits_total = coalesce(n_fktp, 0L) + coalesce(n_rjtl, 0L) + coalesce(n_ritl, 0L),
  any_inp = n_ritl > 0, any_fktp = n_fktp > 0, any_fkrtl = (n_rjtl + n_ritl) > 0,
  ge2_fktp = n_fktp >= 2)
pt <- as.data.frame(pt)

## ---- 6. COMPARISON: the general JKN membership ------------------------------------
# One record per person (latest membership year), counted and weighted by segment x province x sex x class x age.
genm <- readRDS(file.path(DATA, "member_latest.rds"))
members <- readRDS(file.path(DATA, "member_hm.rds"))
members <- members[members$PSTV01 %in% mhpid, ]
ref_counts <- readRDS(file.path(DATA, "ref_counts.rds"))
message(sprintf("01_clean: %d headache patients, %d contacts", nrow(pt), nrow(mh)))
