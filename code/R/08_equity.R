# Step 8. Equity measures and the arithmetic checks of the tables: the formal measures of the cumulative served rate by membership segment (Kakwani concentration
# index and inverse care law ratios, computed here with R/arc_equity.R from the table A$ses_gradient) and the three consistency checks. The segments enter with the
# canonical labels made from the numeric segment code, because the English display labels are not recognised by the equity method. Reads A and pt (R/05_load.R and
# R/06_house.R) and R/arc_equity.R; writes nothing. Result: the objects ci, icl, seg_tab (the rate of each segment) and qa (the checks).
source("R/arc_equity.R")
seg_map_id <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
sg2 <- A$ses_gradient |> dplyr::mutate(seg_canon = seg_map_id[as.character(seg)], rate_prop = served_wt / genpop_wt)
ci  <- arc_ci(sg2$seg_canon, sg2$genpop_wt, sg2$rate_prop, index = "kakwani")
icl <- arc_icl(sg2$seg_canon, sg2$genpop_wt, sg2$rate_per1000)
seg_tab <- A$ses_gradient

## arithmetic checks over the tables of the analysis (strata sum = cohort, weighted >= raw, Table 1 columns sum to about 100)
qsp <- A$strata_patient
qa_c1o <- round(sum(qsp$raw)); qa_c1e <- round(as.numeric(A$cohort_flow$analytic_cohort))
qa_c2  <- as.integer(all(qsp$weighted >= qsp$raw))
qa_t1  <- A$table1 |> dplyr::group_by(char) |> dplyr::summarise(s = sum(Overall, na.rm = TRUE), .groups = "drop")
qa_c3o <- round(qa_t1$s[which.max(abs(qa_t1$s - 100))], 1)
qa <- tibble::tibble(
  check = c("Sum(strata raw) == cohort N", "Weighted >= raw (strata)", "Table1 Overall percent sums ~100 (per char)"),
  observed = c(qa_c1o, qa_c2, qa_c3o), expected = c(qa_c1e, 1, 100),
  status = c(ifelse(qa_c1o == qa_c1e, "OK", "FLAG"), ifelse(qa_c2 == 1, "OK", "FLAG"), ifelse(abs(qa_c3o - 100) <= 1, "OK", "FLAG")))
if (any(qa$status != "OK")) stop("arithmetic check failed: see qa")
