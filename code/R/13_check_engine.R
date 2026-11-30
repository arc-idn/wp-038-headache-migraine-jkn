# Step 13. Check of the tables against the engine run of 3 August 2026. The engine (SQL, run in the database) wrote the aggregate tables of the first two editions to
# headache_migraine_jkn_aggregates.rds; the cleaning and tables of R/01_clean.R and R/02_tables.R rebuild the same tables from the extracted rows. The function
# engine_parity(A) compares every object of the list A with the object of the same name in the engine file, after sorting the rows of each table by all columns (the
# database returned the groups in no fixed order). The text object meta is not compared. Reads the engine file (read only); writes nothing. Result: a table with
# one row for each object and a column that says whether the object is identical.
engine_parity <- function(A, file = "headache_migraine_jkn_aggregates.rds") {
  stopifnot(file.exists(file))
  B <- readRDS(file)
  canon <- function(x) {
    if (is.data.frame(x)) {
      x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else if (is.factor(c)) as.character(c) else c)
      x <- as.data.frame(x)
      if (nrow(x) > 1) x <- x[do.call(order, unname(as.list(x))), , drop = FALSE]
      rownames(x) <- NULL; x
    } else if (is.list(x)) lapply(x, canon) else if (inherits(x, "integer64")) as.numeric(x) else x
  }
  obj <- setdiff(names(A), "meta")
  data.frame(object = obj, identical = vapply(obj, function(n) !is.null(B[[n]]) &&
    isTRUE(all.equal(canon(A[[n]]), canon(B[[n]]), check.attributes = FALSE, tolerance = 1e-9)), logical(1)), row.names = NULL)
}
