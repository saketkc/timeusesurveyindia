# Stage 1: raw round files -> one Parquet file per round and table

#' Source of each raw table; a missing key column means that the release layout changed
#'
#' The 2019 and 2024 zips have only a Nesstar file, without the text files that their README names.
#' @noRd
.TUS_RAW <- list(
  "TUS-1998" = list(
    household = list(csv = "Block-0-1-Identification", key = "Hhold_key"),
    person = list(csv = "Block-2-Particulars", key = "B2_c4"),
    day = list(csv = "Block-3-Time-disposition", key = "B3_q3_L2_c2"),
    activity = list(csv = "Block-3-Item-5", key = "B3_q5_c7")
  ),
  "TUS-2019" = list(
    household = list(dataset = 1L, key = "b2q2i"),
    person = list(dataset = 2L, key = "b3q4"),
    household_char = list(dataset = 3L, key = "b4q1"),
    day = list(dataset = 4L, key = "b5q6"),
    activity = list(dataset = 6L, key = "b6q10")
  ),
  "TUS-2024" = list(
    person_activity = list(dataset = 2L, key = "Activity_Code_3Digit"),
    household = list(dataset = 3L, key = "Household_Size")
  )
)

#' Build raw Parquet files from downloaded Time Use Survey data
#'
#' Reads the files that [tus_download()] put in `{raw_dir}/{idno}/` and
#' writes one Parquet file per round and table, named
#' `{round}_{table}.parquet` (for example `tus2019_activity.parquet`). All
#' columns keep the codes of the release; [tus_harmonize()] maps them to
#' one schema. 2019 and 2024 are read with \pkg{nesstarR}.
#'
#' @param raw_dir Directory with one subdirectory per round `idno`.
#' @param data_dir Output directory. Created if missing.
#' @param rounds Rounds to build. Default all.
#' @return Invisibly, `data_dir`.
#' @export
#' @examplesIf interactive() && dir.exists("~/data/timeuse_raw")
#' tus_build("~/data/timeuse_raw", tempfile())
tus_build <- function(raw_dir = file.path(.tus_default_dir(), "raw"),
                      data_dir = .tus_default_dir(),
                      rounds = NULL) {
  todo <- .tus_select_rounds(rounds)
  raw_dir <- path.expand(raw_dir)
  data_dir <- path.expand(data_dir)
  dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
  con <- .tus_duckdb()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  for (i in seq_len(nrow(todo))) {
    r <- todo[i, ]
    src <- file.path(raw_dir, r$idno)
    if (!dir.exists(src)) {
      cli::cli_abort(c("No raw data for {r$round} in {.path {src}}.", "i" = "Run {.fn tus_download} first."))
    }
    .tus_extract(src)
    specs <- .TUS_RAW[[r$round]]
    outs <- .tus_raw_files(data_dir)[[r$round]]
    nesstar <- NULL
    for (tbl in names(specs)) {
      spec <- specs[[tbl]]
      out <- outs[[tbl]]
      if (!is.null(spec$csv)) {
        .tus_csv_to_parquet(con, src, spec, out)
      } else {
        nesstar <- nesstar %||% .tus_open_nesstar(src)
        .tus_nesstar_to_parquet(con, nesstar, spec, out)
      }
      n <- DBI::dbGetQuery(con, sprintf("SELECT count(*) AS n FROM %s", .sql_parquet(out)))$n
      cli::cli_inform(c("v" = "{r$round} {tbl}: {format(n, big.mark = ',')} rows"))
    }
  }
  invisible(data_dir)
}

#' @noRd
.tus_csv_to_parquet <- function(con, src, spec, out) {
  csv <- list.files(src, pattern = paste0("^", spec$csv, ".*\\.csv$"), recursive = TRUE, full.names = TRUE)
  if (length(csv) != 1L) {
    cli::cli_abort("Expected one CSV file matching {.val {spec$csv}} in {.path {src}}, found {length(csv)}.")
  }
  # all_varchar keeps the leading zeros of codes
  rel <- sprintf("read_csv(%s, all_varchar = true, header = true)", .sql_str(csv))
  .tus_check_key(con, rel, spec$key)
  .tus_write_parquet(con, paste("SELECT * FROM", rel), out)
  .tus_commit(out)
}

#' @noRd
.tus_open_nesstar <- function(src) {
  if (!requireNamespace("nesstarR", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg nesstarR} is required to read the 2019 and 2024 releases.",
      "i" = "Install with {.code install.packages('nesstarR', repos = c('https://saketlab.r-universe.dev', getOption('repos')))}"
    ))
  }
  f <- list.files(src, pattern = "\\.Nesstar$", recursive = TRUE, full.names = TRUE)
  if (length(f) != 1L) {
    cli::cli_abort("Expected one {.file .Nesstar} file in {.path {src}}, found {length(f)}.")
  }
  nesstarR::nesstar_parse(f)
}

#' Read a Nesstar dataset in blocks, so that R never holds all of it
#' @noRd
.tus_nesstar_to_parquet <- function(con, nesstar, spec, out,
                                    block = getOption("tus.block_rows", 1e6)) {
  ds <- nesstarR::nesstar_datasets(nesstar)
  n <- ds$row_count[ds$dataset_number == spec$dataset]
  parts <- file.path(tempfile("tus_parts"), sprintf("part%04d.parquet", seq_len(max(1, ceiling(n / block)))))
  dir.create(dirname(parts[1]))
  on.exit(unlink(dirname(parts[1]), recursive = TRUE), add = TRUE)
  for (i in seq_along(parts)) {
    df <- nesstarR::nesstar_read_dataset(nesstar, spec$dataset, skip = (i - 1) * block, n_max = block)
    names(df) <- tolower(names(df))
    duckdb::duckdb_register(con, "tus_tmp", df)
    if (i == 1L) .tus_check_key(con, "tus_tmp", tolower(spec$key))
    DBI::dbExecute(con, sprintf("COPY tus_tmp TO %s (FORMAT parquet)", .sql_str(parts[i])))
    duckdb::duckdb_unregister(con, "tus_tmp")
    rm(df)
  }
  .tus_write_parquet(con, paste("SELECT * FROM", .sql_parquet(parts)), out)
  .tus_commit(out)
}

#' @noRd
.tus_check_key <- function(con, rel, key) {
  cols <- names(DBI::dbGetQuery(con, sprintf("SELECT * FROM %s LIMIT 0", rel)))
  if (!key %in% cols) {
    cli::cli_abort("Column {.field {key}} is not in the source table; the release layout has changed.")
  }
}
