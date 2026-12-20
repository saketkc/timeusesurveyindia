`%||%` <- function(x, y) if (is.null(x)) y else x

#' @noRd
.check_con <- function(con) {
  if (!DBI::dbIsValid(con)) {
    cli::cli_abort("Connection is not valid. Reconnect with {.fn tus_connect}.")
  }
  invisible(TRUE)
}

#' CRAN forbids a default directory in the home directory
#' @noRd
.tus_default_dir <- function() {
  getOption("tus.data_dir", tools::R_user_dir("timeusesurveyindia", "data"))
}

#' @noRd
.tus_api_key <- function(api_key = NULL) {
  if (!requireNamespace("mospiR", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg mospiR} is required for downloading data.",
      "i" = "Install with {.code install.packages('mospiR', repos = c('https://saketlab.r-universe.dev', getOption('repos')))}"
    ))
  }
  api_key <- api_key %||% Sys.getenv("MOSPI_KEY", unset = NA_character_)
  if (is.na(api_key) || !nzchar(api_key)) {
    cli::cli_abort(c(
      "MoSPI API key not found.",
      "i" = "Set the {.envvar MOSPI_KEY} environment variable.",
      "i" = "Get a key from {.url https://microdata.gov.in}"
    ))
  }
  api_key
}

#' The caps let the pipeline and the article run in 4 GB of RAM; each thread has its own buffers
#' @noRd
.tus_duckdb <- function() {
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  spill <- file.path(tempdir(), "tus_duckdb_spill")
  DBI::dbExecute(con, sprintf("SET memory_limit = %s", .sql_str(getOption("tus.memory_limit", "1GB"))))
  DBI::dbExecute(con, sprintf("SET threads = %d", as.integer(getOption("tus.threads", 4L))))
  DBI::dbExecute(con, sprintf("SET temp_directory = %s", .sql_str(spill)))
  con
}

#' @noRd
.tus_extdata <- function(...) {
  system.file("extdata", ..., package = "timeusesurveyindia", mustWork = TRUE)
}

#' Text columns keep the leading zeros of codes
#' @noRd
.tus_concordance <- function(file) {
  utils::read.csv(.tus_extdata("concordance", file), colClasses = "character")
}

#' @noRd
.sql_str <- function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")

#' @noRd
.sql_ident <- function(x) paste0('"', gsub('"', '""', x, fixed = TRUE), '"')

#' @noRd
.sql_parquet <- function(files) sprintf("read_parquet([%s])", paste(.sql_str(files), collapse = ", "))

#' One view per file, with the name of the file
#' @noRd
.tus_register_parquet <- function(con, files) {
  for (f in files) {
    DBI::dbExecute(con, sprintf(
      "CREATE VIEW %s AS SELECT * FROM %s",
      .sql_ident(tools::file_path_sans_ext(basename(f))), .sql_parquet(normalizePath(f))
    ))
  }
}

#' The first entry of files in tus_rounds() is the data zip
#' @noRd
.tus_has_raw <- function(raw_dir) {
  r <- tus_rounds()
  file.exists(file.path(raw_dir, r$idno, vapply(r$files, `[`, "", 1L)))
}

#' Expected raw Parquet paths: one element per round, named by table
#' @noRd
.tus_raw_files <- function(data_dir) {
  r <- tus_rounds()
  prefix <- tolower(gsub("-", "", r$round))
  x <- lapply(seq_len(nrow(r)), function(i) {
    tables <- names(.TUS_RAW[[r$round[i]]])
    stats::setNames(file.path(data_dir, sprintf("%s_%s.parquet", prefix[i], tables)), tables)
  })
  names(x) <- r$round
  x
}

#' Writes {out}.tmp; .tus_commit() moves it into place
#' @noRd
.tus_write_parquet <- function(con, query, out) {
  DBI::dbExecute(con, sprintf(
    "COPY (%s) TO %s (FORMAT parquet, COMPRESSION zstd)", query, .sql_str(paste0(out, ".tmp"))
  ))
}

#' Move {out}.tmp into place, so that a failed write leaves no half file
#' @noRd
.tus_commit <- function(out) {
  .tus_swap_file(paste0(out, ".tmp"), out)
  invisible(out)
}
