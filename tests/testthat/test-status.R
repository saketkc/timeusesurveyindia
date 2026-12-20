test_that("tus_status derives each stage from the files", {
  s <- tus_status(tus_example_dir(), raw_dir = tempfile())
  expect_equal(s$stage, rep("ready", 3))
  expect_true(all(is.na(s$next_step)))

  d <- withr::local_tempdir()
  raw <- file.path(d, "raw", "IND-CSO-TUS-1998-v1.0")
  dir.create(raw, recursive = TRUE)
  file.create(file.path(raw, "TUS_1998_CSV.zip"))
  s <- tus_status(d, file.path(d, "raw"))
  expect_equal(s$stage, c("downloaded", "missing", "missing"))
  expect_match(s$next_step[1], "^tus_build\\(")

  file.create(file.path(d, paste0("tus1998_", c("household", "person", "day", "activity"), ".parquet")))
  expect_equal(tus_status(d, file.path(d, "raw"))$stage[1], "built")
})

test_that("query functions name the next step on a raw-only connection", {
  d <- withr::local_tempdir()
  con <- .tus_duckdb()
  DBI::dbExecute(con, sprintf("COPY (SELECT 1 AS x) TO %s (FORMAT parquet)", .sql_str(file.path(d, "tus2019_person.parquet"))))
  DBI::dbDisconnect(con)
  expect_message(con <- tus_connect(d), "tus_harmonize")
  on.exit(tus_disconnect(con))
  expect_error(tus_time_spent(con), "tus_harmonize")
})

test_that("major rule refuses 1998 and leaves it out by default", {
  con <- tus_connect(tus_example_dir())
  on.exit(tus_disconnect(con))
  expect_error(tus_time_spent(con, rounds = "TUS-1998", rule = "major"), "no major activity")
  m <- suppressMessages(tus_time_spent(con, by = NULL, rule = "major"))
  expect_false("TUS-1998" %in% m$round)
  expect_false(anyNA(m$minutes_per_person))
})

test_that("tus_harmonize refuses a partly built round and leaves no half files", {
  d <- withr::local_tempdir()
  file.create(file.path(d, "tus2019_person.parquet"))
  expect_error(suppressMessages(tus_harmonize(d)), "No round has all its raw tables")
  expect_length(list.files(d, "\\.tmp$"), 0)
})
