#' Time Use Survey rounds
#'
#' The three Time Use Surveys (TUS) of India on the MoSPI microdata portal.
#' The 1998 pilot covered six states and used its own activity
#' classification. The 2019 and 2024 surveys cover all of India and use
#' ICATUS 2016. The `era` column tells which activity classification a round
#' uses. Do not pool rounds of different eras at the detailed activity level.
#'
#' @return A tibble with one row per round: `round`, `year`, `idno` (portal
#'   dataset id), `era`, `coverage`, and `files` (a list column of the
#'   portal files that [tus_download()] gets).
#' @export
#' @examples
#' tus_rounds()
tus_rounds <- function() {
  tibble::tibble(
    round = c("TUS-1998", "TUS-2019", "TUS-2024"),
    year = c(1998L, 2019L, 2024L),
    idno = c("IND-CSO-TUS-1998-v1.0", "DDI-IND-CSO-TUS-2019-19", "DDI-IND-NSO-TUS-2024-24"),
    era = c("tus1998", "icatus2016", "icatus2016"),
    coverage = c(
      "Haryana, Madhya Pradesh, Gujarat, Odisha, Tamil Nadu, Meghalaya",
      "All India", "All India"
    ),
    files = list(
      c("TUS_1998_CSV.zip", "Classification_TUS_98.pdf", "stcodes.pdf", "IND-CSO-TUS-1998-v1.0.xml"),
      c("Unit level data of TUS-2019.zip", "Data_Layout_TUS106.xls", "README_TUS106.pdf",
        "Estimation procedure_TUS.pdf", "State_District_List_TUS.pdf"),
      c("TUS2024.zip", "Data_Layout_TUS_2024 (1).xlsx", "CODEs for Blocks of Sch 10.6 (2).xlsx",
        "README_TUS_2024 (1).docx", "SampleDesign_EstimationProcedure_TUS 2024.pdf")
    )
  )
}

# hhid starts with the 5-digit first-stage unit in 2019 and 2024, see harmonize_specs.csv
.TUS_NO_MAJOR <- "TUS-1998"
.TUS_CLUSTER_SQL <- "CASE WHEN era = 'tus1998' THEN hhid ELSE substr(hhid, 1, 5) END"

#' Download Time Use Survey files from the MoSPI microdata portal
#'
#' Downloads the unit-level data zip and the main documentation of each
#' round (see the `files` column of [tus_rounds()]) into
#' `{raw_dir}/{idno}/`, then extracts the data zip. Files already in place
#' are not downloaded again. The portal needs an API key and permits about
#' 10 requests a minute.
#'
#' @param raw_dir Destination directory. Defaults to `raw` under
#'   `getOption("tus.data_dir")`, else under [tools::R_user_dir()].
#' @param rounds Rounds to download (the `round` column of [tus_rounds()]).
#'   Default all.
#' @param api_key MoSPI API key. If `NULL`, reads `MOSPI_KEY`.
#' @param all_files If `TRUE`, download every file of the dataset (reports,
#'   other data formats), not only the files that the build uses.
#' @return Invisibly, `raw_dir`, or `NULL` with a message if the portal
#'   cannot be reached.
#' @export
#' @examplesIf nzchar(Sys.getenv("MOSPI_KEY")) && interactive()
#' tus_download(tempfile(), rounds = "TUS-1998")
tus_download <- function(raw_dir = file.path(.tus_default_dir(), "raw"),
                         rounds = NULL,
                         api_key = NULL,
                         all_files = FALSE) {
  api_key <- .tus_api_key(api_key)
  todo <- .tus_select_rounds(rounds)
  raw_dir <- path.expand(raw_dir)
  for (i in seq_len(nrow(todo))) {
    r <- todo[i, ]
    dest <- file.path(raw_dir, r$idno)
    dir.create(dest, recursive = TRUE, showWarnings = FALSE)
    listing <- tryCatch(mospiR::list_files(r$idno, api_key), error = function(e) NULL)
    if (is.null(listing) || nrow(listing) == 0L) {
      cli::cli_inform(c("!" = "Cannot list the files of {.val {r$idno}}. Check the key and the network."))
      return(invisible(NULL))
    }
    wanted <- if (all_files) listing$name else intersect(r$files[[1]], listing$name)
    for (f in wanted[!file.exists(file.path(dest, wanted))]) {
      mospiR::download_file(r$idno, f, dest, api_key, .files_cache = listing)
    }
    .tus_extract(dest)
    cli::cli_inform(c("v" = "{r$round}: {.path {dest}}"))
  }
  invisible(raw_dir)
}

#' @noRd
.tus_extract <- function(dir) {
  zips <- list.files(dir, pattern = "\\.zip$", full.names = TRUE)
  for (z in zips) {
    listed <- utils::unzip(z, list = TRUE)$Name
    if (all(file.exists(file.path(dir, listed)))) next
    utils::unzip(z, exdir = dir)
  }
  invisible(dir)
}

#' @noRd
.tus_select_rounds <- function(rounds) {
  all <- tus_rounds()
  if (is.null(rounds)) {
    return(all)
  }
  bad <- setdiff(rounds, all$round)
  if (length(bad) > 0L) {
    cli::cli_abort("Unknown round{?s} {.val {bad}}. See {.fn tus_rounds}.")
  }
  all[all$round %in% rounds, ]
}
