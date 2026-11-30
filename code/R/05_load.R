# Step 5. Load: cleaning and tables run here from the files in data/ (R/01_clean.R, R/02_tables.R), once, with the decisions of R/01_clean.R section 1 as published
# in the earlier editions: list A (every table of the analysis) and the objects of the run (the cleaned contacts mh, the patients pt, the hospital claims of the
# patients hdrrtl) are the basis of every exhibit and number of the paper. Then the tables are checked against the engine run of 3 August 2026 (R/13_check_engine.R):
# every object of the list A must equal the object of the same name in headache_migraine_jkn_aggregates.rds, row by row once the rows are put in the same order, and
# the paper stops otherwise. Reads data/*.rds and the aggregate file of the engine run; writes nothing. Result: A, CL (environment of the run), PARITY (table of the
# comparisons).
fix64 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x, "integer64")) as.numeric(x) else x
}
CL <- new.env()
sys.source("R/01_clean.R", envir = CL)
sys.source("R/02_tables.R", envir = CL)
A <- fix64(CL$A)
source("R/13_check_engine.R")
PARITY <- engine_parity(A)
if (!all(PARITY$identical)) stop("Check against the engine run failed for: ", toString(PARITY$object[!PARITY$identical]))
