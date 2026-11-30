# Step 11. The register of numbers: every number quoted in the text of the paper is made here once, from the tables of the analysis (list A), the patients (pt), the objects of
# the run (CL) and the checks (CK), and registered under a key with num(key, value, text). The text of the paper prints N$key$text; a number is never typed in the text.
# The figures of the literature and of the national social security council are typed here, each next to its source. Reads A, pt, CL, CK, ci, icl and denom (R/05 to R/10);
# writes nothing. write_numbers() in the last chunk of the paper saves the register to outputs/_numbers.csv.

# ---- figures of the literature, each with its source ---------------------------------------------------------------------------------------------
# Stovner et al. 2022 (J Headache Pain 23:34), the abstract: global prevalence of active headache disorder, migraine, tension-type headache and headache on at least 15 days a month
num("stov_any", 52.0, "52.0% (95% confidence interval 48.9% to 55.4%)"); num("stov_mig", 14.0, "14.0% (12.9% to 15.2%)")
num("stov_tth", 26.0, "26.0% (22.7% to 29.5%)");                        num("stov_h15", 4.6, "4.6% (3.9% to 5.5%)")
num("stov_any_v", 52.0, "52.0%"); num("stov_mig_v", 14.0, "14.0%"); num("stov_tth_v", 26.0, "26.0%")
# GBD 2016 Headache Collaborators 2018 (Lancet Neurol 17:954-976), the abstract: people with migraine and tension-type headache in 2016 (billions) and years lived with disability (millions)
num("gbd_mig", 1.04, "1.04"); num("gbd_tth", 1.89, "1.89"); num("gbd_yld_m", 45.1, "45.1"); num("gbd_yld_t", 7.2, "7.2")
# Lipton et al. 2007 (Neurology 68:343-349), the abstract: one-year prevalence of migraine in the United States, preventive treatment
num("lip_prev", 11.7, "11.7%"); num("lip_f", 17.1, "17.1%"); num("lip_m", 5.6, "5.6%"); num("lip_offer", 25.7, "25.7%"); num("lip_use", 13.0, "13.0%")
# Natoli et al. 2010 (Cephalalgia 30:599-609), the abstract: prevalence of chronic migraine, typical range
num("nat_lo", 1.4, "1.4%"); num("nat_hi", 2.2, "2.2%")
# Spector et al. 2010 (Am J Med 123:612-624), the abstract: pooled adjusted odds ratio of ischaemic stroke in migraine
num("spec_or", 2.30, "2.30 (95% confidence interval 1.91 to 2.76)")
# Linde et al. 2012 (Eur J Neurol 19:703-711), the abstract: mean annual cost per person with migraine and the share of indirect cost
num("linde_cost", 1222, "EUR 1,222"); num("linde_ind", 93, "93%")
# Rattanawong et al. 2026 (J Headache Pain 27:47), the abstract: physicians surveyed in Southeast and East Asia
num("rat_n", 686, "686"); num("rat_clin", 70.0, "70.0%"); num("rat_diag", 60.0, "60%"); num("rat_delay", 44.9, "44.9%")
# National social security council: members of the national scheme (millions), kept from the earlier editions
num("djsn15", denom$jkn[denom$yr == 2015] / 1e6, f(denom$jkn[denom$yr == 2015] / 1e6, 2)); num("djsn24", jkn24 / 1e6, f(jkn24 / 1e6, 2))
# benchmarks of the earlier editions (per 100,000 of the population)
num("bm_mig", BENCH_MIGRAINE, f(BENCH_MIGRAINE, 0)); num("bm_any", BENCH_ANYHEAD, f(BENCH_ANYHEAD, 0))
num("bm_mig_pct", BENCH_MIGRAINE / 1000, "10%"); num("bm_any_pct", BENCH_ANYHEAD / 1000, "50%")

# ---- the sample and the cohort -------------------------------------------------------------------------------------------------------------------------
cfw <- A$cohort_flow; mh <- CL$mh
num("n_pat", nrow(pt), f(nrow(pt), 0)); num("n_hosp_pts", length(CL$hmpid), f(length(CL$hmpid), 0))
num("n_fktp_pts", cfw$fktp_hdr_pts, f(cfw$fktp_hdr_pts, 0)); num("n_both_pts", sum(pt$any_fktp & pt$any_fkrtl), f(sum(pt$any_fktp & pt$any_fkrtl), 0))
num("n_fktp_only", sum(pt$any_fktp & !pt$any_fkrtl), f(sum(pt$any_fktp & !pt$any_fkrtl), 0))
num("n_members", cfw$member_cohort, f(cfw$member_cohort, 0)); num("n_anyfkrtl", cfw$any_fkrtl_claim, f(cfw$any_fkrtl_claim, 0))
num("wt_pat", sum(pt$w), f(sum(pt$w), 0)); num("w_members", CK$w_members / 1e6, f(CK$w_members / 1e6, 1))
num("n_pat_claims", CK$n_pat_claims, f(CK$n_pat_claims, 0)); num("n_hosp_claims", CK$n_hosp_claims, f(CK$n_hosp_claims, 0))
num("n_fktp_claims", sum(mh$src == "FKTP"), f(sum(mh$src == "FKTP"), 0))
cov <- A$coverage; cvp <- function(l) cov$pct[cov$grpc == l]
num("cov_fktp", cvp("FKTP only"), pct(cvp("FKTP only"))); num("cov_fkrtl", cvp("FKRTL only"), pct(cvp("FKRTL only"))); num("cov_both", cvp("FKTP + FKRTL"), pct(cvp("FKTP + FKRTL")))
num("fktp_ratio", sum(mh$src == "FKTP") / CK$n_hosp_claims, f(sum(mh$src == "FKTP") / CK$n_hosp_claims, 1))
# data checks
em_ <- CK$empty; ev <- function(col, y) em_[[col]][em_$Year == as.character(y)]
num("empty15", ev("First diagnosis field empty (%)", 2015), pct(ev("First diagnosis field empty (%)", 2015), 0)); num("empty16", ev("First diagnosis field empty (%)", 2016), pct(ev("First diagnosis field empty (%)", 2016), 0))
num("empty17", ev("First diagnosis field empty (%)", 2017), pct(ev("First diagnosis field empty (%)", 2017))); num("empty18", ev("First diagnosis field empty (%)", 2018), pct(ev("First diagnosis field empty (%)", 2018)))
num("num17", ev("Package text a numeric code (%)", 2017), pct(ev("Package text a numeric code (%)", 2017))); num("ref_empty17", ev("Referral number empty (%)", 2017), pct(ev("Referral number empty (%)", 2017)))
num("nocost", CK$n_nocost, f(CK$n_nocost, 0))
num("nomember", CK$n_nomember, f(CK$n_nomember, 0)); num("nomember_pct", 100 * CK$w_nomember / sum(pt$w), pct(100 * CK$w_nomember / sum(pt$w)))
num("n_known", nrow(pt) - CK$n_nomember, f(nrow(pt) - CK$n_nomember, 0))
num("parity_ok", sum(PARITY$identical), f(sum(PARITY$identical), 0)); num("parity_n", nrow(PARITY), f(nrow(PARITY), 0))

# ---- patients served each year ---------------------------------------------------------------------------------------------------------------------
P <- A$prev_year_total; wy <- function(y) P$wt_pts[P$yr == y]; ry <- function(y) per100k(wy(y), y)
for (y in c(15, 19, 20, 21, 22, 24)) { num(paste0("y", y), wy(2000 + y), f(wy(2000 + y), 0)); num(paste0("rate", y), ry(2000 + y), f(ry(2000 + y), 0)) }
num("served24_pct", round(ry(2024) / 1000, 2), pct(round(ry(2024) / 1000, 2), 2))
num("mem_rise", 100 * (jkn24 / denom$jkn[denom$yr == 2015] - 1), pct(100 * (jkn24 / denom$jkn[denom$yr == 2015] - 1), 0))
num("pat_rise", 100 * (wy(2024) / wy(2015) - 1), pct(100 * (wy(2024) / wy(2015) - 1), 0))
num("new16", CK$new_share_2016, pct(CK$new_share_2016))
S <- A$stable_prev; num("stable_n", A$stable_n, f(A$stable_n, 0))
num("st19", S$wt_pts[S$yr == 2019], f(S$wt_pts[S$yr == 2019], 0)); num("st20", S$wt_pts[S$yr == 2020], f(S$wt_pts[S$yr == 2020], 0))
num("st_fall", 100 * (1 - S$wt_pts[S$yr == 2020] / S$wt_pts[S$yr == 2019]), pct(100 * (1 - S$wt_pts[S$yr == 2020] / S$wt_pts[S$yr == 2019])))
num("all_fall", 100 * (1 - wy(2020) / wy(2019)), pct(100 * (1 - wy(2020) / wy(2019))))
mid <- S$raw_pts[S$yr %in% 2017:2022] / A$stable_n * 100
num("st_lo", min(mid), pct(min(mid))); num("st_hi", max(mid), pct(max(mid)))

# ---- who the patients are ---------------------------------------------------------------------------------------------------------------------------
t1 <- A$table1; t1v <- function(col, lv) t1[[col]][as.character(t1$level) == lv][1]
num("female", A$sex_share$pct_female, pct(A$sex_share$pct_female)); num("female_mem", t1v("GeneralPop", "Female"), pct(t1v("GeneralPop", "Female")))
ri <- A$repr_index; rv <- function(lv) ri$repr[as.character(ri$level) == lv][1]
num("repr_f", rv("Female"), f(rv("Female"), 2))
num("pct_18_59", A$peds_elderly$pct_18_59, pct(A$peds_elderly$pct_18_59)); num("pct_peds", A$peds_elderly$pct_peds, pct(A$peds_elderly$pct_peds)); num("pct_elderly", A$peds_elderly$pct_elderly, pct(A$peds_elderly$pct_elderly))
m1859 <- t1v("GeneralPop", "18-39") + t1v("GeneralPop", "40-59")
num("mem_18_59", m1859, pct(m1859)); num("mem_u18", t1v("GeneralPop", "<18"), pct(t1v("GeneralPop", "<18"))); num("mem_60", t1v("GeneralPop", ">=60"), pct(t1v("GeneralPop", ">=60")))
num("h_60", t1v("FKRTL", ">=60"), pct(t1v("FKRTL", ">=60"))); num("f_60", t1v("FKTP", ">=60"), pct(t1v("FKTP", ">=60")))
num("h_kelas1", t1v("FKRTL", "Class I"), pct(t1v("FKRTL", "Class I"))); num("f_kelas1", t1v("FKTP", "Class I"), pct(t1v("FKTP", "Class I")))
num("h_r51", t1v("FKRTL", "Unspecified Headache (R51)"), pct(t1v("FKRTL", "Unspecified Headache (R51)"))); num("h_g44", t1v("FKRTL", "Other/Tension Headache (G44)"), pct(t1v("FKRTL", "Other/Tension Headache (G44)")))
num("f_g44", t1v("FKTP", "Other/Tension Headache (G44)"), pct(t1v("FKTP", "Other/Tension Headache (G44)")))
tn <- A$table1_n; num("t1n_fktp", tn$wt[tn$kolom == "FKTP"], f(tn$wt[tn$kolom == "FKTP"], 0)); num("t1n_fkrtl", tn$wt[tn$kolom == "FKRTL"], f(tn$wt[tn$kolom == "FKRTL"], 0))
num("t1n_all", tn$wt[tn$kolom == "Overall"], f(tn$wt[tn$kolom == "Overall"], 0)); num("t1n_mem", tn$wt[tn$kolom == "GeneralPop"], f(tn$wt[tn$kolom == "GeneralPop"], 0))
gi <- A$geo_island; giv <- function(i) gi$pct[as.character(gi$island) == i]
num("java", giv("Java"), pct(giv("Java"))); num("sumatra", giv("Sumatra"), pct(giv("Sumatra"))); num("sulawesi", giv("Sulawesi"), pct(giv("Sulawesi")))
num("kalimantan", giv("Kalimantan"), pct(giv("Kalimantan"))); num("balinusra", giv("Bali-Nusra"), pct(giv("Bali-Nusra"))); num("malpap", giv("Maluku-Papua"), pct(giv("Maluku-Papua")))
num("java_mem", t1v("GeneralPop", "Java"), pct(t1v("GeneralPop", "Java"))); num("mal_mem", t1v("GeneralPop", "Maluku-Papua"), pct(t1v("GeneralPop", "Maluku-Papua")))
gp <- A$geo_prov |> dplyr::filter(!prov_name %in% c("Tidak diketahui", "Unknown"))
num("prov1", 1, gp$prov_name[1]); num("prov2", 2, gp$prov_name[2]); num("prov3", 3, gp$prov_name[3])
num("prov3_share", sum(gp$pct[1:3]), pct(sum(gp$pct[1:3])))

# ---- how the headache is recorded and how often the patients return -------------------------------------------------------------------------
sp <- A$strata_patient; spv <- function(g, col) sp[[col]][grepl(g, sp$grp)]
num("g_r51", spv("R51", "pct_w"), pct(spv("R51", "pct_w"))); num("g_g44", spv("G44", "pct_w"), pct(spv("G44", "pct_w"))); num("g_g43", spv("G43", "pct_w"), pct(spv("G43", "pct_w")))
num("w_r51", spv("R51", "weighted"), f(spv("R51", "weighted"), 0)); num("w_g44", spv("G44", "weighted"), f(spv("G44", "weighted"), 0)); num("w_g43", spv("G43", "weighted"), f(spv("G43", "weighted"), 0))
fd <- A$fktp_dx; fdr <- fd$wt[grepl("R51", as.character(fd$grp))] / sum(fd$wt) * 100
num("prim_r51", fdr, pct(fdr))
sy <- A$subtype_year; syv <- function(g, y) sy$wt_pts[grepl(g, as.character(sy$grp)) & sy$yr == y]
for (g in c("r51", "g44", "g43")) for (y in c(15, 24)) num(paste0(g, "_", y), syv(toupper(g), 2000 + y), f(syv(toupper(g), 2000 + y), 0))
for (y in c(15, 24)) { sh <- 100 * syv("R51", 2000 + y) / wy(2000 + y); num(paste0("r51sh_", y), sh, pct(sh)) }
rt_ <- A$retention
num("single", rt_$wt_pct_single, pct(rt_$wt_pct_single)); num("single_raw", rt_$pct_single_year, pct(rt_$pct_single_year)); num("ge3", rt_$pct_ge3_years, pct(rt_$pct_ge3_years))
num("med_years", rt_$median_years_active, f(rt_$median_years_active, 0))
mi <- A$mgmt_intensity_year
num("mgmt15", mi$mean_visits[mi$yr == 2015], f(mi$mean_visits[mi$yr == 2015], 2)); num("mgmt24", mi$mean_visits[mi$yr == 2024], f(mi$mean_visits[mi$yr == 2024], 2))
stopifnot(all(mi$median_visits == mi$median_visits[1])); num("mgmt_med", mi$median_visits[1], f(mi$median_visits[1], 0))
num("gap_med", A$visit_gap$median_gap, f(A$visit_gap$median_gap, 0)); num("gap_365", A$visit_gap$pct_gap_gt365, pct(A$visit_gap$pct_gap_gt365))
ch <- A$chronic; chv <- ch$pct[grepl("Chronic", as.character(ch$frekuensi))]
num("chronic", chv, pct(chv)); cyr <- A$chronic_year
num("chr15", cyr$pct_chronic[cyr$yr == 2015], pct(cyr$pct_chronic[cyr$yr == 2015])); num("chr24", cyr$pct_chronic[cyr$yr == 2024], pct(cyr$pct_chronic[cyr$yr == 2024]))
num("chronic_mig", A$chronic_migraine$pct_chronic, pct(A$chronic_migraine$pct_chronic))

# ---- where the care is delivered ------------------------------------------------------------------------------------------------------------------
ss <- A$setting_split; sv <- function(l, col) ss[[col]][grepl(l, as.character(ss$setting))]
num("out_share", 100 * sv("RJTL", "wt") / sum(ss$wt), pct(100 * sv("RJTL", "wt") / sum(ss$wt))); num("inp_share", 100 * sv("RITL", "wt") / sum(ss$wt), pct(100 * sv("RITL", "wt") / sum(ss$wt)))
num("n_out", sv("RJTL", "raw"), f(sv("RJTL", "raw"), 0)); num("n_inp", sv("RITL", "raw"), f(sv("RITL", "raw"), 0))
ow <- A$ownership; ov <- function(l, col) ow[[col]][as.character(ow$owner) == l]
num("own_priv", 100 * ov("Private", "wt") / sum(ow$wt), pct(100 * ov("Private", "wt") / sum(ow$wt))); num("own_pub", 100 * ov("Public", "wt") / sum(ow$wt), pct(100 * ov("Public", "wt") / sum(ow$wt)))
num("n_priv", ov("Private", "raw"), f(ov("Private", "raw"), 0)); num("n_pub", ov("Public", "raw"), f(ov("Public", "raw"), 0))
ey <- A$emergency_year
num("igd15", ey$pct_igd[ey$yr == 2015], pct(ey$pct_igd[ey$yr == 2015])); num("igd24", ey$pct_igd[ey$yr == 2024], pct(ey$pct_igd[ey$yr == 2024]))
stopifnot(ey$yr[which.max(ey$pct_igd)] == 2023); num("igd_max", max(ey$pct_igd), pct(max(ey$pct_igd)))
rr <- A$referral_rate_year; rrv <- function(y) rr$pct_via_fktp[rr$yr == y]
for (y in c(18, 19, 20, 24)) num(paste0("ref", y), rrv(2000 + y), pct(rrv(2000 + y)))
num("ref24_hdr", CK$ref_year$hdr[CK$ref_year$yr == 2024], pct(CK$ref_year$hdr[CK$ref_year$yr == 2024]))
rf <- A$referrer_type; rfv <- function(l) rf$pct[as.character(rf$perujuk) == l][1]
num("rt_pusk", rfv("Community Health Centre (Puskesmas)"), pct(rfv("Community Health Centre (Puskesmas)"))); num("rt_klin", rfv("Primary Clinic"), pct(rfv("Primary Clinic")))
num("rt_hosp", rfv("Hospital"), pct(rfv("Hospital"))); num("rt_gp", rfv("General Practitioner"), pct(rfv("General Practitioner")))
rg <- A$referral_geo; rgp <- function(x) 100 * x / rg$tot
num("rg_same", rgp(rg$same_kab), pct(rgp(rg$same_kab))); num("rg_cross", rgp(rg$cross_kab), pct(rgp(rg$cross_kab))); num("rg_prov", rgp(rg$cross_prov), pct(rgp(rg$cross_prov)))
num("mf_prov", A$mf_geo$same_prov, pct(A$mf_geo$same_prov)); num("mf_kab", A$mf_geo$same_kab, pct(A$mf_geo$same_kab))

# ---- imaging, admissions and other diseases ------------------------------------------------------------------------------------------------------
no <- A$neuroimg_overall; ni <- A$neuroimg_year; niv <- function(y) ni$pct_img[ni$yr == y]
num("img_pct", no$pct_img, pct(no$pct_img)); num("img_n_pts", no$n_pts, f(no$n_pts, 0)); num("img_n", no$n_img, f(no$n_img, 0)); num("img_noadm", no$pct_img_that_is_outp_only, pct(no$pct_img_that_is_outp_only))
nset <- A$neuroimg_setting; ic <- sum(nset$raw_claims); ico <- sum(nset$raw_claims[grepl("Outpatient", as.character(nset$setting))])
num("img_claims", ic, f(ic, 0)); num("img_claims_out", ico, if (ico == ic) "all" else f(ico, 0))
for (y in c(17, 20, 21, 24)) num(paste0("img", y), niv(2000 + y), pct(niv(2000 + y)))
num("img_cost", A$neuroimg_cost_total_bil, f(A$neuroimg_cost_total_bil, 1)); num("img_cost_share", 100 * A$neuroimg_cost_total_bil / A$cost_total_bil, pct(100 * A$neuroimg_cost_total_bil / A$cost_total_bil))
sv_ <- A$severity_dist; svp <- function(k) sv_$pct[grepl(k, as.character(sv_$severity))]
num("sev2", svp("^2"), pct(svp("^2"))); num("sev3", svp("^3"), pct(svp("^3"))); num("sev4", svp("^4"), pct(svp("^4")))
lo <- A$los; lov <- function(g) lo$mean_los[grepl(g, as.character(lo$grp))]
num("los_g43", lov("G43"), f(lov("G43"), 1)); num("los_g44", lov("G44"), f(lov("G44"), 1)); num("los_r51", lov("R51"), f(lov("R51"), 1))
lc <- A$los_class; lcv <- function(k) lc$mean_los[as.character(lc$kelas_rs) == k]
num("los_a", lcv("RS Kelas A"), f(lcv("RS Kelas A"), 1)); num("los_c", lcv("RS Kelas C"), f(lcv("RS Kelas C"), 1))
num("n_death", A$cfr_inp$n_death, f(A$cfr_inp$n_death, 0)); num("cfr", A$cfr_inp$cfr_pct, pct(A$cfr_inp$cfr_pct, 2))
num("deaths_pstv", A$mort_overall$deaths_pstv18, f(A$mort_overall$deaths_pstv18, 0)); num("deaths_pct", A$mort_overall$crude_pct, pct(A$mort_overall$crude_pct, 2))
cmb <- A$comorbid; cmv <- function(k) cmb$pct[grepl(k, as.character(cmb$komorbid))]
num("cm_dys", cmv("Dyspepsia"), pct(cmv("Dyspepsia"))); num("cm_ht", cmv("Hypertension"), pct(cmv("Hypertension"))); num("cm_dep", cmv("Depression"), pct(cmv("Depression")))
num("cm_anx", cmv("Anxiety"), pct(cmv("Anxiety"))); num("cm_str", cmv("Stroke"), pct(cmv("Stroke")))
chp <- CK$comorb; chv_ <- function(k) chp[[4]][grepl(k, chp$Disease)]
num("cm_dys_h", chv_("Dyspepsia"), pct(chv_("Dyspepsia"))); num("cm_ht_h", chv_("Hypertension"), pct(chv_("Hypertension"))); num("cm_ver_h", chv_("Vertigo"), pct(chv_("Vertigo")))
cc <- A$comorbid_count; ccp <- function(k) cc$pct[cc$n_komorbid == k]
num("cc0", ccp("0"), pct(ccp("0"))); num("cc1", ccp("1"), pct(ccp("1"))); num("cc2", ccp("2"), pct(ccp("2"))); num("cc3", ccp("3+"), pct(ccp("3+"))); num("cc_na", CK$cc_na, f(CK$cc_na, 0))

# ---- cost -------------------------------------------------------------------------------------------------------------------------------------------------
cy <- A$cost_year; cyv <- function(y, col) cy[[col]][cy$yr == y]
for (y in c(15, 19, 20, 21, 22, 24)) num(paste0("cost", y), cyv(2000 + y, "total_bil_idr"), f(cyv(2000 + y, "total_bil_idr"), 1))
num("cost_total", A$cost_total_bil, f(A$cost_total_bil, 0))
for (y in c(15, 24)) { num(paste0("mean", y), cyv(2000 + y, "mean_cost"), f(cyv(2000 + y, "mean_cost"), 0)); num(paste0("med", y), cyv(2000 + y, "median_cost"), f(cyv(2000 + y, "median_cost"), 0))
  num(paste0("claims", y), cyv(2000 + y, "n_claims"), f(cyv(2000 + y, "n_claims"), 0)) }
cs <- A$cost_setting; csv <- function(k, col) cs[[col]][grepl(k, as.character(cs$kategori))]
tot_amt <- sum(cs$total_bil_idr); tot_n <- sum(cs$n_claims)
num("cs_inp_share", 100 * csv("inpatient", "total_bil_idr") / tot_amt, pct(100 * csv("inpatient", "total_bil_idr") / tot_amt)); num("cs_img_share", 100 * csv("neuroimaging", "total_bil_idr") / tot_amt, pct(100 * csv("neuroimaging", "total_bil_idr") / tot_amt))
num("cs_out_share", 100 * csv("outpatient", "total_bil_idr") / tot_amt, pct(100 * csv("outpatient", "total_bil_idr") / tot_amt))
num("inp_claims_share", 100 * csv("inpatient", "n_claims") / tot_n, pct(100 * csv("inpatient", "n_claims") / tot_n))
num("cs_inp_mean", csv("inpatient", "mean_cost"), f(csv("inpatient", "mean_cost"), 0)); num("cs_out_mean", csv("outpatient", "mean_cost"), f(csv("outpatient", "mean_cost"), 0)); num("cs_img_mean", csv("neuroimaging", "mean_cost"), f(csv("neuroimaging", "mean_cost"), 0))
pa <- A$pareto; pav <- function(k) pa$spend_share[pa$top_pct == k]
num("par1", pav(1), pct(pav(1))); num("par10", pav(10), pct(pav(10))); num("par20", pav(20), pct(pav(20)))
cb <- A$cbg_top |> dplyr::filter(!grepl("^[0-9]+$", cbg))
num("cbg1_bil", cb$total_bil_idr[1], f(cb$total_bil_idr[1], 1)); num("cbg1_n", cb$n_claims[1], f(cb$n_claims[1], 0))
num("cbg2_bil", cb$total_bil_idr[2], f(cb$total_bil_idr[2], 1)); num("cbg2_n", cb$n_claims[2], f(cb$n_claims[2], 0)); num("cbg2_mean", cb$mean_cost[2], f(cb$mean_cost[2], 0))
stopifnot(grepl("^MIGREN", cb$cbg[2]), grepl("KRONIS KECIL", cb$cbg[1]))      # the text names these two packages

# ---- equity ---------------------------------------------------------------------------------------------------------------------------------------------
num("repr_ppu", rv("PPU"), f(rv("PPU"), 2)); num("repr_apbd", rv("PBI APBD"), f(rv("PBI APBD"), 2)); num("repr_pbpu", rv("PBPU (Self-paying)"), f(rv("PBPU (Self-paying)"), 2))
num("repr_apbn", rv("PBI APBN"), f(rv("PBI APBN"), 2)); num("repr_bp", rv("Non-worker"), f(rv("Non-worker"), 2)); num("repr_java", rv("Java"), f(rv("Java"), 2)); num("repr_malpap", rv("Maluku-Papua"), f(rv("Maluku-Papua"), 2))
srp <- A$served_rate_prov |> dplyr::filter(!prov_name %in% c("Tidak diketahui", "Unknown")) |> dplyr::arrange(dplyr::desc(rate_per100k))
num("sr_hi1", srp$rate_per100k[1], srp$prov_name[1]); num("sr_hi2", srp$rate_per100k[2], srp$prov_name[2]); num("sr_lo1", srp$rate_per100k[nrow(srp)], srp$prov_name[nrow(srp)])
si <- A$served_rate_island; siv <- function(i) si$rate_per100k[as.character(si$island) == i]
num("isl_java", siv("Java"), f(siv("Java"), 0)); num("isl_sum", siv("Sumatra"), f(siv("Sumatra"), 0)); num("isl_sul", siv("Sulawesi"), f(siv("Sulawesi"), 0))
num("isl_kal", siv("Kalimantan"), f(siv("Kalimantan"), 0)); num("isl_bali", siv("Bali-Nusra"), f(siv("Bali-Nusra"), 0)); num("isl_mal", siv("Maluku-Papua"), f(siv("Maluku-Papua"), 0))
num("isl_ratio", siv("Java") / siv("Maluku-Papua"), f(siv("Java") / siv("Maluku-Papua"), 1))
sg <- A$ses_gradient; sgv <- function(s) sg$rate_per1000[as.character(sg$segmen) == s]
num("seg_ppu", sgv("PPU"), f(sgv("PPU"), 1)); num("seg_pbpu", sgv("PBPU (Self-paying)"), f(sgv("PBPU (Self-paying)"), 1)); num("seg_apbn", sgv("PBI APBN"), f(sgv("PBI APBN"), 1))
num("seg_bp", sgv("Non-worker"), f(sgv("Non-worker"), 1)); num("seg_apbd", sgv("PBI APBD"), f(sgv("PBI APBD"), 1))
sa <- A$age_std_seg; sav <- function(s) sa$std_rate_per1000[as.character(sa$segmen) == s]
num("std_bp", sav("Non-worker"), f(sav("Non-worker"), 1)); num("std_apbn", sav("PBI APBN"), f(sav("PBI APBN"), 1))
num("icl_agg", icl$icl_aggregate, f(icl$icl_aggregate, 2)); num("icl_pbpu", icl$icl_pbpu, f(icl$icl_pbpu, 2)); num("ci_val", ci$CI, sprintf("%+.3f", ci$CI))
sgs <- A$ses_gradient_spec; sgsv <- function(s) sgs$rate_per100k[as.character(sgs$segmen) == s]
icl_sp <- arc_icl(seg_map_id[as.character(sgs$seg)], sgs$genpop_wt, sgs$spec_wt / sgs$genpop_wt * 1e5)
num("icl_spec", icl_sp$icl_aggregate, f(icl_sp$icl_aggregate, 2))
num("spec_pbpu", sgsv("PBPU (Self-paying)"), f(sgsv("PBPU (Self-paying)"), 0)); num("spec_ppu", sgsv("PPU"), f(sgsv("PPU"), 0))
num("spec_apbn", sgsv("PBI APBN"), f(sgsv("PBI APBN"), 0)); num("spec_apbd", sgsv("PBI APBD"), f(sgsv("PBI APBD"), 0))
sdp <- A$spec_rate_prov |> dplyr::filter(!prov_name %in% c("Tidak diketahui", "Unknown"))
num("hosp_hi1", sdp$rate_per100k[1], sdp$prov_name[1]); num("hosp_lo1", sdp$rate_per100k[nrow(sdp)], sdp$prov_name[nrow(sdp)])
num("hosp_hi1_rate", sdp$rate_per100k[1], f(sdp$rate_per100k[1], 0)); num("hosp_lo1_rate", sdp$rate_per100k[nrow(sdp)], f(sdp$rate_per100k[nrow(sdp)], 0))
num("hosp_hi_ratio", sdp$rate_per100k[1] / sdp$rate_per100k[nrow(sdp)], f(sdp$rate_per100k[1] / sdp$rate_per100k[nrow(sdp)], 1))

# ---- the sizing of the choices, the sources of the discussion and the counts of the appendix --------------------------------------------------------------
num("cc3_alt", CK$cc[["Without, per cent"]][CK$cc$Groups == "3+"], pct(CK$cc[["Without, per cent"]][CK$cc$Groups == "3+"]))
num("lead_share_claims", CK$lead_share_claims, pct(CK$lead_share_claims)); num("cost_lead_bil", CK$cost_lead_bil, f(CK$cost_lead_bil, 1))
num("cost_lead_share", 100 * CK$cost_lead_bil / CK$cost_all_bil, pct(100 * CK$cost_lead_bil / CK$cost_all_bil))
fm <- A$sex_share$pct_female_migraine; fmem <- t1v("GeneralPop", "Female") / 100
num("fem_mig", fm, pct(fm))
expf <- function(r) 100 * fmem * r / (fmem * r + (1 - fmem))
num("exp_f_lo", expf(2), pct(expf(2), 0)); num("exp_f_hi", expf(3), pct(expf(3), 0))
num("n_exh", nrow(read.csv("data/exhibit_map.csv")), f(nrow(read.csv("data/exhibit_map.csv")), 0))
num("n_refs", length(grep("^@", readLines("references.bib"))), f(length(grep("^@", readLines("references.bib"))), 0))
num("n_corr", 16, "16")
