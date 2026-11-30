# Step 12. Companion workbook: one workbook of the numbers behind the exhibits (outputs/headache_migraine_tables_EN.xlsx, one sheet for each exhibit, in the order of the
# workbook of the earlier editions, under the same file name because the slide deck of the analysis reads it) and one csv for each sheet in outputs/tables/. Reads the list
# XL filled by addXL() in the chunks of the paper; writes the workbook and the csv files. The check of R/13_check_edition3.R reads the workbook.
SHEET_ORDER <- c("F1_cohort_flow", "F2_iceberg_served_vs_need", "Table1_characteristics", "A1_served_prev_per100k", "A2_stable_cohort", "A3_diagnostic_subgroups", "A4_age_sex",
  "A3_subtype_year", "A5_geo_island", "A5_geo_prov", "A6_neuroimaging_year", "A6_neuroimaging_overall", "A6_neuroimaging_cost", "A7_chronic_episodic", "A7_chronic_year",
  "A8_mgmt_intensity", "A9_demographics", "B2_coverage", "B1_fktp_dx", "C1_setting", "C3_severity", "C3_severity_tab", "C2_los_subtype", "C2_los_class", "C4_ownership",
  "C4_emergency", "D1_referral_rate", "D2_referrer", "D3_referral_geo", "E1_member_facility", "E2_out_of_district", "F3_continuity", "F1_cfr_mortality", "G1_comorbidity",
  "G2_comorbid_count", "H1_cost_year", "H2_cost_setting", "H3_pareto", "H4_cbg_top", "I1_representation_index", "I2_served_rate_prov", "I3_ses_gradient",
  "I3_ses_gradient_specialist", "I5_formal_equity", "I7_age_standardised", "I7_age_standardised_tab", "I4_specialist_deserts")
write_workbook <- function() {
  XL2 <- XL[!vapply(XL, is.null, logical(1))]
  XL2 <- XL2[c(intersect(SHEET_ORDER, names(XL2)), setdiff(names(XL2), SHEET_ORDER))]
  XL2 <- lapply(XL2, function(d) { d <- as.data.frame(d)
    d[] <- lapply(d, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); d })
  names(XL2) <- substr(make.unique(names(XL2)), 1, 31)
  writexl::write_xlsx(XL2, file.path(OUT_DIR, "headache_migraine_tables_EN.xlsx"))
  for (n in names(XL2)) utils::write.csv(XL2[[n]], file.path(OUT_DIR, "tables", paste0(n, ".csv")), row.names = FALSE)
  invisible(length(XL2))
}
