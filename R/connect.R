#' Connect to the Time Use Survey data
#'
#' Opens an in-memory DuckDB connection and registers every Parquet file in
#' `data_dir` as a view: `person` and `activity` (from [tus_harmonize()])
#' and the raw round tables (from [tus_build()]). Use [dplyr::tbl()] for
#' lazy queries, or the `tus_*()` query functions.
#'
#' @param data_dir Directory with the Parquet files. Defaults to
#'   `getOption("tus.data_dir")`, else [tools::R_user_dir()].
#' @return A DBI connection (DuckDB).
#' @export
#' @examples
#' con <- tus_connect(tus_example_dir())
#' tus_tables(con)
#' tus_disconnect(con)
tus_connect <- function(data_dir = .tus_default_dir()) {
  data_dir <- path.expand(data_dir)
  files <- list.files(data_dir, pattern = "\\.parquet$", full.names = TRUE)
  if (length(files) == 0L) {
    cli::cli_abort(c(
      "No Parquet files in {.path {data_dir}}.",
      "i" = "Run {.fn tus_download}, {.fn tus_build} and {.fn tus_harmonize} first,",
      "i" = "or use {.code tus_connect(tus_example_dir())} for the bundled sample."
    ))
  }
  con <- .tus_duckdb()
  .tus_register_parquet(con, files)
  names <- tools::file_path_sans_ext(basename(files))
  attr(con, "tus_tables") <- names
  if (!all(c("person", "activity") %in% names)) {
    cli::cli_inform(c(
      "!" = "{.path {data_dir}} has no {.file person.parquet} and {.file activity.parquet}.",
      "i" = "Only the raw round tables are connected. Run {.fn tus_harmonize} for the query functions."
    ))
  } else if (any(file.mtime(files[!names %in% c("person", "activity")]) >
    min(file.mtime(files[names %in% c("person", "activity")])))) {
    cli::cli_inform(c(
      "!" = "Some raw Parquet files are newer than the harmonized tables.",
      "i" = "Run {.fn tus_harmonize} to update them. {.fn tus_status} shows the stage of each round."
    ))
  }
  con
}

#' Disconnect from the Time Use Survey data
#'
#' @param con A connection from [tus_connect()].
#' @return Invisibly, `NULL`.
#' @export
#' @examples
#' con <- tus_connect(tus_example_dir())
#' tus_disconnect(con)
tus_disconnect <- function(con) {
  DBI::dbDisconnect(con)
  invisible(NULL)
}

#' List the tables of a connection
#'
#' @param con A connection from [tus_connect()].
#' @return Character vector of view names.
#' @export
#' @examples
#' con <- tus_connect(tus_example_dir())
#' tus_tables(con)
#' tus_disconnect(con)
tus_tables <- function(con) {
  .check_con(con)
  attr(con, "tus_tables") %||% character(0)
}

#' Directory of the bundled sample data
#'
#' A small sample of `person.parquet` and `activity.parquet`: 150 persons
#' with a diary from each round, with all their activity rows. The weights
#' are the survey weights of those persons, so estimates from the sample
#' are not population estimates. Use it for examples and tests.
#'
#' @return Path to the directory.
#' @export
#' @examples
#' list.files(tus_example_dir())
tus_example_dir <- function() {
  .tus_extdata("sample")
}
