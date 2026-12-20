#' NSS state codes used in the Time Use Surveys
#'
#' Named character vector: 2-digit NSS state code (the first two digits of
#' the NSS region) to state name, per the "State code" sheet of
#' `Data_Layout_TUS_2024 (1).xlsx`, with modern spellings. TUS 2019 has no
#' code 37 (Ladakh was part of Jammu & Kashmir). TUS 1998 used its own codes
#' 1-6, which [tus_harmonize()] maps to these codes.
#'
#' @format A named character vector of length 36.
#' @export
#' @examples
#' TUS_STATE_CODES[["32"]]
TUS_STATE_CODES <- c(
  "01" = "Jammu & Kashmir", "02" = "Himachal Pradesh", "03" = "Punjab",
  "04" = "Chandigarh", "05" = "Uttarakhand", "06" = "Haryana", "07" = "Delhi",
  "08" = "Rajasthan", "09" = "Uttar Pradesh", "10" = "Bihar", "11" = "Sikkim",
  "12" = "Arunachal Pradesh", "13" = "Nagaland", "14" = "Manipur",
  "15" = "Mizoram", "16" = "Tripura", "17" = "Meghalaya", "18" = "Assam",
  "19" = "West Bengal", "20" = "Jharkhand", "21" = "Odisha",
  "22" = "Chhattisgarh", "23" = "Madhya Pradesh", "24" = "Gujarat",
  "25" = "Dadra & Nagar Haveli and Daman & Diu", "26" = "Dadra & Nagar Haveli",
  "27" = "Maharashtra", "28" = "Andhra Pradesh", "29" = "Karnataka",
  "30" = "Goa", "31" = "Lakshadweep", "32" = "Kerala", "33" = "Tamil Nadu",
  "34" = "Puducherry", "35" = "Andaman & Nicobar Islands", "36" = "Telangana",
  "37" = "Ladakh"
)

#' District names of each round
#'
#' District codes are numbered within a state and differ between rounds.
#' The 2019 names come from the release's own list. The 2024 release has no
#' list; the names come from the PLFS calendar-2025 list, which contains
#' every district code in the TUS 2024 data. The 1998 release has no names.
#'
#' @param round `"TUS-2019"` or `"TUS-2024"`. `NULL` (default) gives both.
#' @return A tibble with `round`, `state` (integer), `district` (integer)
#'   and `district_name`.
#' @export
#' @examples
#' head(tus_districts("TUS-2024"))
tus_districts <- function(round = NULL) {
  d <- utils::read.csv(.tus_extdata("concordance", "district_names.csv"))
  if (!is.null(round)) d <- d[d$round %in% round, ]
  tibble::as_tibble(d)
}

#' State or district boundaries from geo.bharatviz.org
#'
#' Downloads LGD boundaries (cached for the session) for maps. Join them to
#' estimates by state or district name; spellings can differ, so check the
#' rows that do not match.
#'
#' @param level `"state"` or `"district"`.
#' @return An `sf` object, or `NULL` with a message if the download fails.
#' @export
#' @examplesIf interactive() && requireNamespace("sf", quietly = TRUE)
#' tus_boundaries("state")
tus_boundaries <- function(level = c("state", "district")) {
  level <- match.arg(level)
  if (!requireNamespace("sf", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg sf} is required. Install with {.code install.packages('sf')}.")
  }
  if (!is.null(.geo_cache[[level]])) {
    return(.geo_cache[[level]])
  }
  url <- switch(level,
    state = "https://geo.bharatviz.org/geojsons/admin/India-geodata-lgd-states.geojson",
    district = "https://geo.bharatviz.org/geojsons/admin/India-geodata-lgd-districts.geojson"
  )
  # GDAL buffers the whole file in memory when it reads from a URL
  local <- file.path(tempdir(), basename(url))
  geo <- tryCatch({
    if (!file.exists(local)) utils::download.file(url, local, quiet = TRUE, mode = "wb")
    sf::st_read(local, quiet = TRUE)
  }, error = function(e) {
    unlink(local)
    cli::cli_inform(c("!" = "Cannot download {.url {url}}: {conditionMessage(e)}"))
    NULL
  })
  if (!is.null(geo)) .geo_cache[[level]] <- geo
  geo
}

.geo_cache <- new.env(parent = emptyenv())
