# the stage always comes from the files on disk, so it cannot drift

#' Pipeline stage of each round
#'
#' Tells how far each round is in the pipeline
#' [tus_download()] -> [tus_build()] -> [tus_harmonize()], and gives the
#' call to run next. The stage comes from the files in `raw_dir` and
#' `data_dir`:
#'
#' * `"missing"`: the data zip is not in `raw_dir`.
#' * `"downloaded"`: the data zip is in `raw_dir`, but the raw Parquet
#'   files are not all in `data_dir`.
#' * `"built"`: the raw Parquet files are in `data_dir`, but the round is
#'   not in `person.parquet`.
#' * `"stale"`: the round is in `person.parquet`, but a raw Parquet file
#'   of the round is newer than `person.parquet` or `activity.parquet`.
#' * `"ready"`: the round is in `person.parquet` and `activity.parquet`.
#'
#' @param data_dir Directory with the Parquet files.
#' @param raw_dir Directory with the downloaded files.
#' @return A tibble with one row per round: `round`, `stage` and `next_step`
#'   (the call to run, or `NA` when the round is ready).
#' @export
#' @examples
#' tus_status(tus_example_dir())
tus_status <- function(data_dir = .tus_default_dir(),
                       raw_dir = file.path(.tus_default_dir(), "raw")) {
  data_dir <- path.expand(data_dir)
  raw_dir <- path.expand(raw_dir)
  r <- tus_rounds()

  downloaded <- .tus_has_raw(raw_dir)
  raw_files <- .tus_raw_files(data_dir)
  built <- vapply(raw_files, function(f) all(file.exists(f)), logical(1))

  out <- file.path(data_dir, c("person.parquet", "activity.parquet"))
  harmonized <- rep(FALSE, nrow(r))
  stale <- rep(FALSE, nrow(r))
  if (all(file.exists(out))) {
    con <- .tus_duckdb()
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    in_out <- DBI::dbGetQuery(con, sprintf("SELECT DISTINCT round FROM %s", .sql_parquet(out[1])))$round
    harmonized <- r$round %in% in_out
    t_out <- min(file.mtime(out))
    stale <- harmonized & built & vapply(raw_files, function(f) any(file.mtime(f) > t_out), logical(1))
  }

  # later stages replace earlier ones
  stage <- rep("missing", nrow(r))
  stage[downloaded] <- "downloaded"
  stage[built] <- "built"
  stage[harmonized] <- "ready"
  stage[stale] <- "stale"

  rounds <- vapply(r$round, deparse, "")
  next_step <- rep(NA_character_, nrow(r))
  i <- stage == "missing"
  next_step[i] <- sprintf("tus_download(%s, rounds = %s)", deparse(raw_dir), rounds[i])
  i <- stage == "downloaded"
  next_step[i] <- sprintf("tus_build(%s, %s, rounds = %s)", deparse(raw_dir), deparse(data_dir), rounds[i])
  next_step[stage %in% c("built", "stale")] <- sprintf("tus_harmonize(%s)", deparse(data_dir))
  tibble::tibble(round = r$round, stage = stage, next_step = next_step)
}

#' @noRd
.check_harmonized <- function(con) {
  .check_con(con)
  missing <- setdiff(c("person", "activity"), tus_tables(con))
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "The connection has no {.field {missing}} table{?s}.",
      "i" = "Run {.fn tus_harmonize} on the data directory, then {.fn tus_connect} again.",
      "i" = "{.fn tus_status} shows the stage of each round."
    ))
  }
  invisible(TRUE)
}
