.tus_round_era <- function(rounds) {
  all <- tus_rounds()
  unique(all$era[all$round %in% rounds])
}

.tus_catalogue <- function() {
  broad <- .tus_concordance("activity_broad.csv")
  broad <- unique(broad[c("broad", "broad_label")])
  codes <- tus_activity_codes()
  rows <- function(level, name, label) {
    out <- unique(data.frame(name = name, level = level, era = codes$era, label = label))
    out[!is.na(out$label), ]
  }
  out <- rbind(
    data.frame(name = broad$broad, level = "broad", era = "all rounds", label = broad$broad_label),
    rows("major", codes$major, codes$major_label),
    rows("division", codes$division, codes$division_label),
    rows("code", codes$code, codes$label)
  )
  tibble::as_tibble(out)
}

#' List or search the activities
#'
#' The catalogue of the activities that this package can estimate. It works
#' without the data. A broad group is comparable in all rounds. The other
#' levels are the activity codes: one digit (`major`), two digits
#' (`division`) and three digits (`code`). The command-line tool calculates
#' the time spent on one with `tus estimate <name>`.
#'
#' @param search Optional text to find in the name, level or label, in any
#'   case.
#' @param level Optional level: `"broad"`, `"major"`, `"division"` or `"code"`.
#' @param era Optional classification: `"icatus2016"` (2019, 2024) or
#'   `"tus1998"`. The broad groups are always in the result.
#' @param fuzzy If `TRUE`, `search` also matches near-spellings. The best match
#'   is first.
#' @param fuzzy_threshold Minimum similarity (0-1) for `fuzzy = TRUE`.
#' @return Tibble with `name`, `level`, `era` and `label` (plus `similarity`
#'   when `fuzzy = TRUE`).
#' @seealso [tus_time_spent()], [tus_activity_codes()], [tus_cli()]
#' @export
#' @examples
#' tus_indicators(level = "broad")
#' tus_indicators("meals", era = "icatus2016")
#' tus_indicators("meels", fuzzy = TRUE)
tus_indicators <- function(search = NULL, level = NULL, era = NULL, fuzzy = FALSE, fuzzy_threshold = 0.75) {
  out <- .tus_catalogue()
  if (!is.null(era)) {
    bad <- setdiff(era, tus_rounds()$era)
    if (length(bad)) cli::cli_abort("Unknown era {.val {bad}}. Choose {.or {.val {unique(tus_rounds()$era)}}}.")
    out <- out[out$level == "broad" | out$era %in% era, ]
  }
  .tus_filter_catalogue(out, search, level, fuzzy, fuzzy_threshold)
}

# the data can have codes that the code list does not have, see .tus_estimate()
.tus_activity <- function(name, rounds) {
  name <- tolower(name)
  cat <- .tus_catalogue()
  broad <- cat[cat$level == "broad", ]
  if (name %in% broad$name) {
    return(as.list(broad[broad$name == name, ]))
  }
  if (!grepl("^[0-9]{1,3}$", name)) {
    close <- broad$name[which.min(utils::adist(name, broad$name))]
    cli::cli_abort(c(
      "x" = "Unknown activity {.val {name}}.",
      "i" = "Did you mean {.val {close}}? To find an activity code, use {.code tus indicators {name}}."
    ))
  }
  era <- .tus_round_era(rounds)
  if (length(era) > 1L) {
    cli::cli_abort(c(
      "x" = "Code {.val {name}} has different meanings in 1998 and in later rounds.",
      "i" = "Use a broad group ({.val {broad$name}}), or give {.code --rounds} of one classification."
    ))
  }
  codes <- tus_activity_codes(era)$code
  codes <- codes[startsWith(codes, name)]
  label <- cat$label[cat$era == era & cat$name == name]
  list(name = name, level = c("major", "division", "code")[nchar(name)], era = era, label = c(label, "")[1L], codes = codes)
}

# state and district in by give names; coded columns get their labels
.tus_estimate <- function(con, ind, by = NULL, rounds = "TUS-2024", ...) {
  .check_harmonized(con)
  in_data <- DBI::dbGetQuery(con, "SELECT DISTINCT round FROM person")$round
  gone <- setdiff(rounds, in_data)
  if (length(gone)) cli::cli_abort("The data has no {.val {gone}}. Refer to {.code tus status}.")
  if (ind$level == "broad") {
    cond <- paste("activity_broad =", .sql_str(ind$name))
  } else {
    cond <- sprintf("starts_with(activity_code, %s)", .sql_str(ind$name))
  }
  cols <- unlist(lapply(by, function(v) switch(v, state = "state_name", district = c("state_name", "district_name"), v)))
  # codes keeps the groups in which no person did the activity
  res <- do.call(rbind, lapply(sort(rounds), function(r) {
    sql <- sprintf("SELECT DISTINCT activity_code FROM activity WHERE round = %s AND %s", .sql_str(r), cond)
    codes <- unique(c(ind$codes, DBI::dbGetQuery(con, sql)$activity_code))
    if (length(codes)) tus_time_spent(con, by = cols, rounds = r, codes = codes, ...)
  }))
  if (is.null(res)) cli::cli_abort("No activity {.val {ind$name}} in {.val {rounds}}.")
  res$activity <- rep(ind$name, nrow(res))

  labels <- tus_person_codes()
  all <- tus_rounds()
  era <- all$era[match(res$round, all$round)]
  for (v in intersect(cols, labels$variable)) {
    x <- labels[labels$variable == v, ]
    name <- x$label[match(paste(era, res[[v]]), paste(x$era, x$code))]
    res[[v]] <- ifelse(is.na(name), res[[v]], name)
  }
  res$participation <- 100 * res$participation
  names(res)[names(res) == "participation"] <- "participation_pct"
  names(res) <- sub("^(state|district)_name$", "\\1", names(res))
  res
}


.tus_filter_catalogue <- function(out, search, level, fuzzy, fuzzy_threshold) {
  if (length(fuzzy) != 1L || !is.logical(fuzzy) || is.na(fuzzy)) {
    cli::cli_abort("{.arg fuzzy} must be {.code TRUE} or {.code FALSE}.")
  }
  if (length(fuzzy_threshold) != 1L || !is.numeric(fuzzy_threshold) ||
    !is.finite(fuzzy_threshold) || fuzzy_threshold < 0 || fuzzy_threshold > 1) {
    cli::cli_abort("{.arg fuzzy_threshold} must be a single number between 0 and 1.")
  }
  if (!is.null(level)) {
    if (!.is_scalar_string(level)) cli::cli_abort("{.arg level} must be a single non-empty string.")
    levels <- unique(out$level)
    if (!tolower(level) %in% tolower(levels)) {
      cli::cli_abort(c("x" = "Unknown level {.val {level}}.", "i" = "Available levels: {.val {levels}}"))
    }
    out <- out[tolower(out$level) == tolower(level), ]
  }
  if (!is.null(search)) {
    if (!.is_scalar_string(search)) cli::cli_abort("{.arg search} must be a single non-empty string.")
    if (fuzzy) {
      out$similarity <- .tus_fuzzy_score(search, out$name, out$label, out$level)
      out <- out[out$similarity >= fuzzy_threshold, ]
      out <- out[order(-out$similarity), ]
    } else {
      out <- out[grepl(tolower(search), tolower(paste(out$name, out$level, out$label)), fixed = TRUE), ]
    }
  }
  out
}
