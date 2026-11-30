# Step 10. Checks of the data and sizing of the choices of the analysis (the data chapter and Appendix A.1): the share of hospital claims with an empty or numeric field by
# year, the claims without a verified amount, the patients without a membership record, the referral measures on two scopes (all hospital claims of the patients, as
# published, and only the claims that carry a headache code), the other diseases on two denominators, the count of disease groups with and without the patients whose
# count could not be formed, the verified amount in claims whose leading diagnosis is a headache code, the inverse care law on rounded and unrounded rates and the
# weights against the totals of the national social security council. Reads the objects of R/05_load.R (A, CL) and R/06_house.R; writes the csv files
# outputs/tables/check_*.csv. Nothing here changes a table of the analysis.
CK <- list()
blank <- function(x) is.na(x) | trimws(as.character(x)) == ""
hdr <- as.data.frame(CL$hdrrtl)                    # all hospital claims of the patients with a hospital headache claim
hh  <- hdr[hdr$hm_hit, ]                           # the hospital claims that carry a headache code
yrs <- 2015:2024

# ---- fields that are empty or numeric, by year of the claim ----------------------------------------------------------------------------
CK$empty <- data.frame(
  Year = as.character(yrs),
  `Hospital claims with a headache code (sample)` = as.numeric(table(factor(hh$year, yrs))),
  `First diagnosis field empty (%)` = vapply(yrs, function(y) 100 * mean(blank(hh$FKL15A[hh$year == y])), 0),
  `Package text a numeric code (%)` = vapply(yrs, function(y) { p <- trimws(as.character(hh$FKL19A[hh$year == y])); 100 * mean(!blank(p) & grepl("^[0-9]+$", p)) }, 0),
  `Referral number empty (%)` = vapply(yrs, function(y) 100 * mean(blank(hdr$FKP02[hdr$year == y])), 0),
  check.names = FALSE)
utils::write.csv(CK$empty, file.path(OUT_DIR, "tables", "check_empty.csv"), row.names = FALSE)
CK$n_nocost <- sum(is.na(hh$FKL48) | hh$FKL48 <= 0)
CK$n_hosp_claims <- nrow(hh); CK$n_pat_claims <- nrow(hdr)

# ---- patients without a membership record -----------------------------------------------------------------------------------------------
CK$n_nomember <- sum(is.na(pt$prov)); CK$w_nomember <- sum(pt$w[is.na(pt$prov)]); CK$n_noage <- sum(is.na(pt$age))
CK$n_nosex <- sum(is.na(pt$sex_lab))

# ---- referral measures: all hospital claims of the patients (as published) against the claims that carry a headache code -------------------
via_year <- function(d) { d$yr <- as.integer(d$year); d$via <- !blank(d$FKP02)
  tapply(d$via, d$yr, function(v) 100 * mean(v)) }
ref_scope <- function(d) {
  g <- d[!is.na(d$FKL25) & d$FKL25 != 98, ]
  r <- d[!is.na(d$FKL28) & d$FKL28 != 98, ]
  c(claims = nrow(d), n_geo = nrow(g),
    same = 100 * mean(g$FKL05 == g$FKL25 & g$FKL06 == g$FKL26, na.rm = TRUE), cross_kab = 100 * mean(g$FKL05 == g$FKL25 & g$FKL06 != g$FKL26, na.rm = TRUE),
    cross_prov = 100 * mean(g$FKL05 != g$FKL25, na.rm = TRUE),
    ref24 = unname(via_year(d)["2024"]), puskesmas = 100 * mean(r$FKL28 == 1), hosp_ref = 100 * mean(r$FKL28 == 2))
}
rs_all <- ref_scope(hdr); rs_hdr <- ref_scope(hh)
CK$ref <- data.frame(Measure = c("Hospital claims (sample)", "Claims with a referring-facility geography (sample)", "Referred within the same district (%)",
                                 "Referred across districts within a province (%)", "Referred across provinces (%)", "Claims with a recorded referral in 2024 (%)",
                                 "Referring facility a community health centre (%)", "Referring facility a hospital (%)"),
                     `All hospital claims of the patients (as published)` = round(unname(rs_all), 1), `Hospital claims that carry a headache code` = round(unname(rs_hdr), 1),
                     check.names = FALSE)
CK$ref_year <- data.frame(yr = yrs, all = round(unname(via_year(hdr)[as.character(yrs)]), 1), hdr = round(unname(via_year(hh)[as.character(yrs)]), 1))
utils::write.csv(CK$ref, file.path(OUT_DIR, "tables", "check_referral.csv"), row.names = FALSE)

# ---- the other diseases on two denominators -------------------------------------------------------------------------------------------------
n_hosp <- sum(pt$any_fkrtl)
cmb <- A$comorbid
CK$comorb <- data.frame(Disease = dl(cmb$komorbid), `Patients with the disease (sample)` = cmb$n_pts,
                        `Per cent of all patients` = round(100 * cmb$n_pts / nrow(pt), 1),
                        `Per cent of patients with a hospital claim` = round(100 * cmb$n_pts / n_hosp, 1), check.names = FALSE)
CK$n_hosp_pts <- n_hosp
utils::write.csv(CK$comorb, file.path(OUT_DIR, "tables", "check_comorb.csv"), row.names = FALSE)

# ---- the count of disease groups: the patients whose count could not be formed ------------------------------------------------------------
# R/02_tables.R reads the first diagnosis field and the list of secondary diagnoses as stored. A patient whose claims are all empty in one group has no
# total, and the total that is missing falls in the group "3+" (the rule of the database CASE, kept in the earlier editions). Here the same flags are
# rebuilt, and the missing totals are counted and set to zero.
cm <- hdr[hdr$PSTV01 %in% CL$mhpid, ]
flag <- function(p1, p2 = p1) as.integer(CL$or3(CL$rx(cm$FKL15A, paste0("^", p1)), CL$rx(cm$SDX, paste0("(^|[^A-Z])", p2))))
part <- function(v) tapply(v, cm$PSTV01, function(x) if (all(is.na(x))) NA_integer_ else max(x, na.rm = TRUE))
pp <- list(part(flag("F3[2-3]")), part(flag("F4[0-1]")), part(flag("I1[0-5]")),
           part(as.integer(CL$or3(CL$rx(cm$FKL15A, "^H81|^R42"), CL$rx(cm$SDX, "(^|[^A-Z])H81|(^|[^A-Z])R42")))),
           part(as.integer(CL$or3(CL$rx(cm$FKL15A, "^G47|^F51"), CL$rx(cm$SDX, "(^|[^A-Z])G47|(^|[^A-Z])F51"))))
)
tot_pub <- Reduce(`+`, pp); tot0 <- Reduce(`+`, lapply(pp, function(v) ifelse(is.na(v), 0L, v)))
grp4 <- function(t) factor(ifelse(is.na(t), "3+", ifelse(t >= 3, "3+", as.character(t))), levels = c("0", "1", "2", "3+"))
CK$cc <- data.frame(Groups = c("0", "1", "2", "3+"),
                    `As published (missing counts in 3+)` = as.numeric(table(grp4(tot_pub))),
                    `Without the missing counts` = as.numeric(table(grp4(tot0))), check.names = FALSE)
CK$cc$`Published, per cent` <- round(100 * CK$cc[[2]] / sum(CK$cc[[2]]), 1); CK$cc$`Without, per cent` <- round(100 * CK$cc[[3]] / sum(CK$cc[[3]]), 1)
CK$cc_na <- sum(is.na(tot_pub)); CK$cc_n <- length(tot_pub)
stopifnot(identical(as.numeric(A$comorbid_count$n_pts), CK$cc[[2]]))        # the rebuilt counts must equal the published table
utils::write.csv(CK$cc, file.path(OUT_DIR, "tables", "check_comorb_count.csv"), row.names = FALSE)

# ---- the verified amount by the leading diagnosis of the claim -------------------------------------------------------------------------------
lead <- ifelse(!blank(hh$FKL15A), hh$FKL15A, ifelse(!blank(hh$FKL16), hh$FKL16, ifelse(!blank(hh$FKL17A), hh$FKL17A, hh$FKL18)))   # leading diagnosis field of the claim
l3 <- toupper(substr(trimws(lead), 1, 3)); lead_hm <- !is.na(l3) & l3 %in% CL$HM_CODES
amt <- ifelse(hh$FKL48 > 0, hh$FKL48, NA_real_) * hh$PSTV15
CK$cost_lead_bil <- sum(amt[lead_hm], na.rm = TRUE) / 1e9; CK$cost_all_bil <- sum(amt, na.rm = TRUE) / 1e9
CK$lead_share_claims <- 100 * mean(lead_hm)
CK$cost_by_lead <- data.frame(Scope = c("All hospital claims that carry a headache code (as published)", "Claims whose leading diagnosis is a headache code"),
                              `Claims (sample)` = c(nrow(hh), sum(lead_hm)), `Verified amount (IDR billion, weighted)` = round(c(CK$cost_all_bil, CK$cost_lead_bil), 1),
                              `Share of the amount (%)` = round(100 * c(1, CK$cost_lead_bil / CK$cost_all_bil), 1), check.names = FALSE)
utils::write.csv(CK$cost_by_lead, file.path(OUT_DIR, "tables", "check_cost_lead.csv"), row.names = FALSE)

# ---- the inverse care law on the rounded rates of the table and on the unrounded rates ---------------------------------------------------------
sgc <- A$ses_gradient
icl_raw <- arc_icl(seg_map_id[as.character(sgc$seg)], sgc$genpop_wt, sgc$served_wt / sgc$genpop_wt * 1000)
CK$icl <- data.frame(Measure = c("Non-PBI to PBI ratio (aggregate)", "PBPU to PBI ratio", "PBI rate per 1,000", "Non-PBI rate per 1,000"),
                     `Rates rounded to two decimals (as published)` = c(icl$icl_aggregate, icl$icl_pbpu, icl$r_pbi, icl$r_nonpbi),
                     `Unrounded rates` = c(icl_raw$icl_aggregate, icl_raw$icl_pbpu, icl_raw$r_pbi, icl_raw$r_nonpbi), check.names = FALSE)
utils::write.csv(CK$icl, file.path(OUT_DIR, "tables", "check_icl.csv"), row.names = FALSE)

# ---- the weights against the totals of the national scheme ------------------------------------------------------------------------------
CK$w_members <- A$table1_n$wt[A$table1_n$kolom == "GeneralPop"]
CK$weights <- data.frame(Measure = c("Weighted membership file (all sample members, latest year of each)", "Members of the national scheme in 2024 (national social security council)"),
                         `Millions of people` = c(CK$w_members / 1e6, jkn24 / 1e6), check.names = FALSE)
utils::write.csv(CK$weights, file.path(OUT_DIR, "tables", "check_weights.csv"), row.names = FALSE)

# ---- the dip of the stable cohort and the claims of 2015 and 2016 ------------------------------------------------------------------------
CK$new_share_2016 <- 100 * A$incidence$wt_new[A$incidence$yr == 2016] / A$prev_year_total$wt_pts[A$prev_year_total$yr == 2016]
