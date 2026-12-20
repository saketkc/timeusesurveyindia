# Stage 2: raw round tables -> person.parquet and activity.parquet

#' Harmonize the activity diaries of all rounds
#'
#' Reads the raw Parquet files that [tus_build()] wrote and writes two
#' tables with one schema for all rounds:
#'
#' * `person.parquet`: one row per household member, with `round`, `era`,
#'   `state`, `state_name`, `district`, `district_name`, `sector`, `hhid`,
#'   `person_id`, `sex`, `age`, household and person characteristics,
#'   `day_of_week`, `day_type`, `weight` and `has_diary`.
#' * `activity.parquet`: one row per person per diary activity, with the
#'   person's geography, `sex`, `age` and `weight`, and `slot_start`,
#'   `slot_end`, `minutes`, `minutes_major`, `activity_code`,
#'   `activity_major`, `activity_major_label`, `activity_broad`, `multiple`,
#'   `simultaneous`, `major`, `location`, `paid_code` and `paid`.
#'
#' Time rules:
#'
#' * 2019 and 2024: a diary slot can hold up to three activities. `minutes`
#'   gives each activity an equal share of the slot. `minutes_major` gives
#'   the whole slot to the major activity and 0 to the others. Both rules
#'   are in the README of the releases. For each person, both add up to
#'   1440 minutes.
#' * 1998: the release records the minutes of each activity, and the diary
#'   covers up to three day types (normal, weekly variant, abnormal).
#'   `minutes` is the weekly average: each day type has the weight of its
#'   number of days in the week. `minutes_major` is missing.
#'
#' Column mappings are in `inst/extdata/concordance/harmonize_specs.csv`.
#'
#' @param data_dir Directory with the raw Parquet files. The output is
#'   written there too.
#' @return Invisibly, `data_dir`.
#' @export
#' @examplesIf interactive() && dir.exists("~/data/timeuse_parquet")
#' tus_harmonize("~/data/timeuse_parquet")
tus_harmonize <- function(data_dir = .tus_default_dir()) {
  data_dir <- path.expand(data_dir)
  con <- .tus_duckdb()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  rounds <- tus_rounds()
  files <- .tus_raw_files(data_dir)
  ok <- vapply(files, function(f) all(file.exists(f)), logical(1))
  part <- !ok & vapply(files, function(f) any(file.exists(f)), logical(1))
  if (any(part)) {
    cli::cli_inform(c("!" = "Skipped {.val {rounds$round[part]}}: some raw tables are missing. Run {.fn tus_build} for {?it/them}."))
  }
  if (!any(ok)) {
    cli::cli_abort(c("No round has all its raw tables in {.path {data_dir}}.", "i" = "Run {.fn tus_build} first."))
  }
  built <- rounds[ok, ]
  .tus_register_parquet(con, unlist(files[ok]))
  .tus_register_macros(con)
  .tus_register_lookups(con)
  specs <- .tus_concordance("harmonize_specs.csv")

  # one round at a time; a sort of all rounds together fills the disk with spill files
  for (table in c("person", "activity")) {
    DBI::dbExecute(con, sprintf("CREATE TEMP TABLE %s_schema AS %s LIMIT 0", table, .tus_union(specs, built, table)))
  }
  part_dir <- tempfile("tus_parts")
  dir.create(part_dir)
  on.exit(unlink(part_dir, recursive = TRUE), add = TRUE)
  person_parts <- file.path(part_dir, sprintf("person%d.parquet", seq_len(nrow(built))))
  activity_parts <- file.path(part_dir, sprintf("activity%d.parquet", seq_len(nrow(built))))
  for (i in seq_len(nrow(built))) {
    for (table in c("person", "activity")) {
      DBI::dbExecute(con, sprintf(
        "CREATE OR REPLACE TEMP TABLE %1$s_raw AS SELECT * FROM %1$s_schema UNION ALL BY NAME %2$s",
        table, .tus_union(specs, built[i, ], table)
      ))
    }
    .tus_harmonize_round(con, person_parts[i], activity_parts[i])
  }

  # rename both at the end, so person and activity come from the same run
  person_out <- file.path(data_dir, "person.parquet")
  activity_out <- file.path(data_dir, "activity.parquet")
  on.exit(unlink(paste0(c(person_out, activity_out), ".tmp")), add = TRUE)
  .tus_write_parquet(con, paste("SELECT * FROM", .sql_parquet(person_parts)), person_out)
  .tus_write_parquet(con, paste("SELECT * FROM", .sql_parquet(activity_parts)), activity_out)
  .tus_commit(person_out)
  .tus_commit(activity_out)

  n <- DBI::dbGetQuery(con, sprintf(
    "SELECT round, count(*) AS n FROM %s GROUP BY round ORDER BY round", .sql_parquet(activity_out)
  ))
  for (i in seq_len(nrow(n))) {
    cli::cli_inform(c("v" = "{n$round[i]}: {format(n$n[i], big.mark = ',')} activity rows"))
  }
  invisible(data_dir)
}

#' Write the part files of the round that is in person_raw and activity_raw
#' @noRd
.tus_harmonize_round <- function(con, person_part, activity_part) {
  DBI::dbExecute(con, sprintf("COPY (
    SELECT p.*, s.state_name, d.district_name,
      CASE WHEN p.age < 6 THEN '0-5' WHEN p.age < 15 THEN '6-14' WHEN p.age < 30 THEN '15-29'
           WHEN p.age < 60 THEN '30-59' WHEN p.age IS NOT NULL THEN '60+' END AS age_group,
      EXISTS (SELECT 1 FROM activity_raw a WHERE a.hhid = p.hhid AND a.person_id = p.person_id) AS has_diary
    FROM person_raw p
    LEFT JOIN tus_state_names s ON s.round = p.round AND s.state = p.state
    LEFT JOIN tus_district_names d ON d.round = p.round
      AND d.state = TRY_CAST(p.state AS INTEGER) AND d.district = TRY_CAST(p.district AS INTEGER)
    ORDER BY p.state, p.hhid, p.person_id
  ) TO %s (FORMAT parquet)", .sql_str(person_part)))

  DBI::dbExecute(con, sprintf("COPY (
    SELECT a.round, a.era, p.state, p.state_name, p.district, p.district_name, p.sector,
      a.hhid, a.person_id, p.sex, p.age, p.weight,
      COALESCE(a.day_type, p.day_type) AS day_type,
      a.slot_start, a.slot_end, a.minutes, a.minutes_major,
      a.activity_code, substr(a.activity_code, 1, 1) AS activity_major,
      c.major_label AS activity_major_label, b.broad AS activity_broad,
      a.multiple, a.simultaneous, a.major, a.location, a.paid_code, a.paid
    FROM activity_raw a
    JOIN %s p ON p.hhid = a.hhid AND p.person_id = a.person_id
    LEFT JOIN (SELECT DISTINCT era, major, major_label FROM tus_activity_codes) c
      ON c.era = a.era AND c.major = substr(a.activity_code, 1, 1)
    LEFT JOIN tus_activity_broad b ON b.era = a.era AND b.major = substr(a.activity_code, 1, 1)
    ORDER BY p.state, a.hhid, a.person_id, a.slot_start
  ) TO %s (FORMAT parquet)", .sql_parquet(person_part), .sql_str(activity_part)))
}

#' One SELECT per round from the spec, joined with UNION ALL BY NAME
#' @noRd
.tus_union <- function(specs, rounds, table) {
  parts <- vapply(seq_len(nrow(rounds)), function(i) {
    s <- specs[specs$round == rounds$round[i] & specs$table == table, ]
    from <- s$expr[s$column == ".from"]
    s <- s[s$column != ".from", ]
    sprintf(
      "SELECT %s AS round, %s AS era, %s FROM %s",
      .sql_str(rounds$round[i]), .sql_str(rounds$era[i]),
      paste(sprintf("%s AS %s", s$expr, s$column), collapse = ", "), from
    )
  }, character(1))
  paste(parts, collapse = " UNION ALL BY NAME ")
}

#' Minutes between two "HH:MM" times on the 04:00-04:00 diary day
#' @noRd
.tus_register_macros <- function(con) {
  DBI::dbExecute(con, "CREATE MACRO tus_hhmm(t) AS
    CAST(substr(t, 1, 2) AS INTEGER) * 60 + CAST(substr(t, 4, 2) AS INTEGER)")
  DBI::dbExecute(con, "CREATE MACRO tus_slot_raw(a, b) AS (tus_hhmm(b) - tus_hhmm(a) + 1440) % 1440")
  # a slot from 04:00 to 04:00 is the whole day
  DBI::dbExecute(con, "CREATE MACRO tus_slot_minutes(a, b) AS
    CAST(CASE WHEN tus_slot_raw(a, b) = 0 THEN 1440 ELSE tus_slot_raw(a, b) END AS DOUBLE)")
}

#' @noRd
.tus_register_lookups <- function(con) {
  duckdb::duckdb_register(con, "tus_activity_codes", tus_activity_codes())
  duckdb::duckdb_register(con, "tus_activity_broad", .tus_concordance("activity_broad.csv"))
  duckdb::duckdb_register(con, "tus_district_names", tus_districts())
  duckdb::duckdb_register(con, "tus_state_names", .tus_state_names())
}

#' Code 25 was Daman & Diu before the 2020 merger (TUS 2019 report, Statement 7.1)
#' @noRd
.tus_state_names <- function() {
  d <- expand.grid(round = tus_rounds()$round, state = names(TUS_STATE_CODES), stringsAsFactors = FALSE)
  d$state_name <- unname(TUS_STATE_CODES[d$state])
  d$state_name[d$round %in% c("TUS-1998", "TUS-2019") & d$state == "25"] <- "Daman & Diu"
  d
}
