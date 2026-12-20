run <- function(...) .tus_cli_main(c(..., "--no-color"))
text <- function(expr) paste(capture.output(expr), collapse = "\n")

test_that("tus_install_cli() writes a launcher that runs the CLI and blocks -e injection", {
  expect_true(file.exists(tus_cli_path()))
  dir <- withr::local_tempdir()
  expect_message(path <- tus_install_cli(dir), "Installed")
  expect_error(tus_install_cli(dir), "overwrite")
  expect_no_error(suppressMessages(tus_install_cli(dir, overwrite = TRUE)))
  skip_on_cran()
  skip_on_os("windows")
  out <- system2(path, "help", stdout = TRUE, stderr = TRUE)
  expect_true(any(grepl("download", out)))
  inj <- suppressWarnings(
    system2(path, shQuote(c("-e", "cat('INJECTED')")), stdout = TRUE, stderr = TRUE)
  )
  expect_false(any(grepl("INJECTED", inj, fixed = TRUE)))
  expect_true(any(grepl("Unknown command", inj, fixed = TRUE)))
})

test_that("tus_install_cli() does not write to the home directory without consent", {
  skip_if(interactive())
  expect_error(tus_install_cli(), "No launcher directory")
})

test_that("tus_cli() returns the exit status", {
  expect_output(expect_equal(tus_cli(character(0)), 0L), "Usage: tus")
  expect_message(expect_equal(tus_cli("nope"), 1L), "Unknown command")
})

test_that("a wrong data directory never reads other data", {
  good <- withr::local_tempdir()
  file.create(file.path(good, "x.parquet"))
  withr::local_envvar(TUS_DATA_DIR = good)
  expect_equal(.tus_cli_resolve_data_dir(), normalizePath(good))
  expect_error(.tus_cli_resolve_data_dir(tempfile("no_data_")), "no Parquet files")
})

test_that("CLI discovery commands work without data", {
  out <- text(expect_message(run("indicators"), "--level code"))
  expect_match(out, "unpaid_domestic", fixed = TRUE)
  expect_match(text(run("indicators", "commuting", "--level", "code")), "code", fixed = TRUE)
  expect_match(text(run("indicators", "unpayd", "--level", "broad", "--fuzzy")), "unpaid_care", fixed = TRUE)
  expect_error(run("indicators", "--level", "nope"), "Unknown level")
  expect_match(text(run("explain", "unpaid_care")), "Comparable", fixed = TRUE)
  expect_match(text(run("explain", "31")), "311", fixed = TRUE)
  expect_error(run("explain", "unpaid_car"), "unpaid_care")
  expect_match(text(run("rounds")), "TUS-1998", fixed = TRUE)
  expect_match(text(run("labels", "day_of_week")), "Sunday", ignore.case = TRUE)
  expect_match(text(run("completion", "bash")), "1998 2019 2024 all", fixed = TRUE)
  expect_error(run("indicators", "--bogus"), "Unknown option")
})

test_that("CLI estimates agree with the R functions", {
  est <- function(...) run("estimate", ..., "--data-dir", tus_example_dir())
  con <- tus_connect(tus_example_dir())
  withr::defer(tus_disconnect(con))
  csv <- withr::local_tempfile(fileext = ".csv")

  suppressMessages(est("unpaid_domestic", "--by", "sex", "--out", csv))
  want <- tus_unpaid_work(con, by = "sex", rounds = "TUS-2024")
  want <- want[want$activity == "unpaid_domestic", ]
  got <- utils::read.csv(csv)
  expect_equal(got$minutes_per_person, want$minutes_per_person, tolerance = 1e-6)
  expect_equal(got$participation_pct, 100 * want$participation, tolerance = 1e-6)

  # a 1-digit code is the same activity as the major group
  suppressMessages(est("3", "--by", "sex", "--rounds", "2019,2024", "--out", csv))
  want <- tus_time_spent(con, by = "sex", activity = "major", rounds = c("TUS-2019", "TUS-2024"))
  expect_equal(utils::read.csv(csv)$minutes_per_person, want$minutes_per_person[want$activity == "3"], tolerance = 1e-6)

  expect_match(text(est("learning", "--by", "marital_status", "--se")), "never", ignore.case = TRUE)
  expect_match(text(est("self_care", "--by", "district", "--top", "2")), "district", fixed = TRUE)
  state <- tus_time_spent(con, by = "state_name", rounds = "TUS-2024")$state_name[1]
  expect_match(text(est("self_care", "--state", state)), substr(state, 1, 6), fixed = TRUE)
})

test_that("CLI options that cannot apply are errors", {
  est <- function(...) suppressMessages(run("estimate", ..., "--data-dir", tus_example_dir()))
  expect_error(est("3", "--rounds", "all"), "different meanings")
  expect_error(est("399x"), "Unknown activity")
  expect_error(est("self_care", "--rounds", "2011"), "Unknown round")
  expect_error(est("self_care", "--state", "Keralla"), "No state matches")
  expect_error(est("self_care", "--measure", "hours"), "must be")
  expect_error(est("self_care", "learning"), "Unexpected argument")
  # --by goes into SQL: only column names pass
  expect_error(est("self_care", "--by", "1; DROP TABLE x"), "Unknown column")
})

test_that("CLI runs the pipeline and a step that fails gives exit status 1", {
  dir <- withr::local_tempdir()
  quiet <- function(...) suppressMessages(tus_cli(c(..., "--data-dir", dir)))
  expect_match(text(run("status", "--data-dir", dir)), "tus download --rounds 2024", fixed = TRUE)
  expect_equal(quiet("build"), 1L)
  local_mocked_bindings(tus_download = function(...) invisible(NULL))
  expect_equal(quiet("download", "--rounds", "2024"), 1L)

  seen <- NULL
  local_mocked_bindings(
    tus_download = function(raw_dir, rounds, all_files) {
      r <- tus_rounds()[tus_rounds()$round == rounds, ]
      dir.create(file.path(raw_dir, r$idno), recursive = TRUE)
      file.create(file.path(raw_dir, r$idno, r$files[[1]][1]))
    },
    tus_build = function(...) seen <<- list(...),
    tus_harmonize = function(data_dir) file.copy(list.files(tus_example_dir(), full.names = TRUE), data_dir)
  )
  expect_equal(quiet("setup", "--rounds", "2024"), 0L)
  expect_equal(seen, list(file.path(dir, "raw"), dir, "TUS-2024"))
})

test_that("estimates include codes that are not in the code list, and groups with zero", {
  con <- tus_connect(tus_example_dir())
  withr::defer(tus_disconnect(con))
  for (r in tus_rounds()$round) {
    major <- tus_time_spent(con, by = NULL, activity = "major", rounds = r)
    for (m in stats::na.omit(major$activity)) {
      got <- .tus_estimate(con, .tus_activity(m, r), rounds = r)
      expect_equal(got$minutes_per_person, major$minutes_per_person[major$activity %in% m], label = paste(r, m))
    }
    broad <- tus_time_spent(con, by = NULL, activity = "broad", rounds = r)
    for (b in stats::na.omit(broad$activity)) {
      got <- .tus_estimate(con, .tus_activity(b, r), rounds = r)
      expect_equal(got$minutes_per_person, broad$minutes_per_person[broad$activity %in% b], label = paste(r, b))
    }
  }
  groups <- tus_time_spent(con, by = "district_name", activity = "broad", rounds = "TUS-2024")
  got <- .tus_estimate(con, .tus_activity("volunteer", "TUS-2024"), "district", "TUS-2024")
  expect_equal(nrow(got), length(unique(groups$district_name)))
  expect_error(.tus_estimate(con, .tus_activity("46", "TUS-2024"), rounds = "TUS-2024"), "No activity")
})

test_that("explain gives a command for the same classification", {
  expect_match(text(run("explain", "11", "--rounds", "1998")), "--by sex --rounds 1998", fixed = TRUE)
  expect_error(run("labels", "education", "--table", "mine"), "not|Unknown option")
})
