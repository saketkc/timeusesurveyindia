# Build inst/extdata/sample/: 150 persons with a diary from each round, with
# all their activity rows, for examples and offline tests.
# Usage: Rscript data-raw/sample.R [data_dir]

args <- commandArgs(trailingOnly = TRUE)
data_dir <- path.expand(if (length(args) >= 1) args[1] else "~/data/timeuse_parquet")
out <- "inst/extdata/sample"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
pq <- function(f) sprintf("read_parquet('%s')", file.path(data_dir, f))
DBI::dbExecute(con, sprintf("
  CREATE TABLE pick AS
  SELECT round, hhid, person_id FROM (
    SELECT round, hhid, person_id,
      row_number() OVER (PARTITION BY round ORDER BY hash(round || hhid || person_id)) AS r
    FROM %s WHERE has_diary AND age >= 6
  ) WHERE r <= 150", pq("person.parquet")))
for (t in c("person", "activity")) {
  DBI::dbExecute(con, sprintf(
    "COPY (SELECT x.* FROM %s x SEMI JOIN pick USING (round, hhid, person_id) ORDER BY ALL)
     TO '%s/%s.parquet' (FORMAT parquet, COMPRESSION zstd)", pq(paste0(t, ".parquet")), out, t
  ))
}
print(DBI::dbGetQuery(con, sprintf("SELECT round, count(*) FROM '%s/activity.parquet' GROUP BY 1", out)))
DBI::dbDisconnect(con)
