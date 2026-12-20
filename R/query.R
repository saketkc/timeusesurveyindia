#' Time spent on activities
#'
#' Weighted estimates of the three standard TUS indicators for each
#' activity group: average minutes in a day per person, the participation
#' rate, and average minutes per participant. The population is persons
#' with a diary of age `min_age` and above (up to `max_age`, if set).
#' The estimates are always computed separately for each round.
#'
#' @param con A connection from [tus_connect()].
#' @param by Person columns to group by, for example `c("sex", "sector")`,
#'   `"state_name"` or `c("state_name", "district_name")`. `NULL` gives
#'   estimates for all persons.
#' @param activity Activity grouping: `"major"` (1-digit code),
#'   `"broad"` (seven groups that are comparable across all rounds),
#'   `"division"` (2-digit) or `"code"` (3-digit). Ignored when `codes`
#'   is set.
#' @param rounds Rounds to include. Default all in the data.
#' @param min_age Minimum age. Default 6, as in the published tables.
#' @param rule `"all"` (default) shares the slot time equally among all
#'   activities in a slot, as in the published "all activities" tables.
#'   `"major"` gives the whole slot to the major activity, as in the
#'   published "major activity" tables. 1998 has only the `"all"` rule.
#' @param max_age Optional maximum age (inclusive).
#' @param where Optional named list of filters on columns of `person`, for
#'   example `list(activity_status = "91", day_type = "normal")` for
#'   students on normal days. Each element is a vector of accepted values.
#' @param codes Optional character vector of 3-digit `activity_code` values
#'   to combine into one activity before aggregating per person. Use this
#'   for composite indicators (such as all travel codes) so participation is
#'   not double-counted across codes.
#' @param se If `TRUE`, add `se`, the cluster-robust Taylor-linearized
#'   standard error of `minutes_per_person`, clustered by first-stage unit
#'   (FSU) in 2019 and 2024 and by household in 1998. This ignores
#'   stratification and finite-population correction, so it is a
#'   conservative design-aware standard error.
#' @return A tibble with `round`, the `by` columns, `activity`,
#'   `minutes_per_person`, `participation` (share, 0-1),
#'   `minutes_per_participant`, `n_persons` (sample persons) and
#'   `population` (weighted persons), plus `se` when `se = TRUE`. For
#'   standard `activity` groupings, cells with zero participants are
#'   omitted; when `codes` is set, every non-empty `by` group is kept with
#'   `0` minutes and `0` participation.
#' @export
#' @examples
#' con <- tus_connect(tus_example_dir())
#' tus_time_spent(con, by = "sex", activity = "broad")
#' tus_time_spent(con, by = "sex", rounds = "TUS-2024",
#'                where = list(activity_status = "91"), codes = "640")
#' tus_disconnect(con)
tus_time_spent <- function(con, by = "sex", activity = c("major", "broad", "division", "code"),
                           rounds = NULL, min_age = 6, rule = c("all", "major"),
                           max_age = NULL, where = NULL, codes = NULL, se = FALSE) {
  .check_harmonized(con)
  activity <- match.arg(activity)
  rule <- match.arg(rule)
  if (!is.null(max_age) && as.integer(max_age) < as.integer(min_age)) {
    cli::cli_abort("{.arg max_age} ({max_age}) must be at least {.arg min_age} ({min_age}).")
  }
  if (!is.null(codes)) {
    if (!is.character(codes) || length(codes) == 0L || anyNA(codes) || any(!nzchar(codes))) {
      cli::cli_abort("{.arg codes} must be a non-empty character vector of activity codes.")
    }
  }
  if (!is.logical(se) || length(se) != 1L || is.na(se)) {
    cli::cli_abort("{.arg se} must be TRUE or FALSE.")
  }
  if (rule == "major") {
    # without this, the 1998 rows come back NA
    if (any(.TUS_NO_MAJOR %in% rounds)) {
      cli::cli_abort("{(.TUS_NO_MAJOR)} has no major activity. Use {.code rule = \"all\"} for it.")
    }
    if (is.null(rounds)) {
      cli::cli_inform(c("i" = "{.code rule = \"major\"} leaves out {(.TUS_NO_MAJOR)}, which has no major activity."),
        .frequency = "once", .frequency_id = "tus_major_1998"
      )
    }
  }

  by <- if (is.null(by)) character(0) else setdiff(unique(as.character(by)), "round")
  .check_person_cols(con, by, arg = "by")
  keys <- c("round", by)
  q_keys <- .sql_ident(keys)

  min_col <- if (rule == "all") "minutes" else "minutes_major"
  where_sql <- .tus_person_filter(con, rounds, min_age, max_age, where)
  if (rule == "major") where_sql <- sprintf("%s AND round NOT IN (%s)", where_sql, paste(.sql_str(.TUS_NO_MAJOR), collapse = ", "))

  act_expr <- if (!is.null(codes)) {
    "'selected'"
  } else {
    switch(activity,
      major = "activity_major",
      broad = "activity_broad",
      division = "substr(activity_code, 1, 2)",
      code = "activity_code"
    )
  }
  act_filter <- if (!is.null(codes)) {
    sprintf("WHERE a.activity_code IN (%s)", paste(.sql_str(unique(codes)), collapse = ", "))
  } else {
    ""
  }

  # NULL-safe, because some grouping columns are NULL (day_type in 2019, district_name in 1998)
  key_join <- function(lhs, rhs) {
    paste(sprintf("%s.%s IS NOT DISTINCT FROM %s.%s", lhs, q_keys, rhs, q_keys), collapse = " AND ")
  }
  cols <- function(alias) paste0(alias, ".", q_keys, collapse = ", ")
  p_select <- paste(c(
    .sql_ident(unique(c("round", "hhid", "person_id", "weight", by))),
    if (se) paste(.TUS_CLUSTER_SQL, "AS cluster_id")
  ), collapse = ", ")
  keys_csv <- paste(q_keys, collapse = ", ")
  sums <- "sum(p.weight * pa.m) AS wm, sum(CASE WHEN pa.m > 0 THEN p.weight ELSE 0 END) AS wpart"

  if (se) {
    # Taylor-linearized SE; the expansion needs no rows for clusters with zero minutes:
    # sum_c (Y_c - ybar * W_c)^2 = sum_{c:Y_c>0} Y_c^2 - 2*ybar*sum_{c:Y_c>0} Y_c*W_c + ybar^2 * sum_c W_c^2
    tot_cte <- sprintf("
      cw AS (
        SELECT %1$s, cluster_id, count(*) AS n_c, sum(weight) AS w_c FROM p GROUP BY ALL
      ),
      tot AS (
        SELECT %1$s, sum(n_c) AS n_persons, sum(w_c) AS population,
          count(*) AS n_clusters, sum(w_c * w_c) AS sum_wc2
        FROM cw GROUP BY ALL
      )", keys_csv)
    agg_cte <- sprintf("
      ca AS (
        SELECT %s, p.cluster_id, pa.activity, %s
        FROM pa JOIN p USING (round, hhid, person_id)
        GROUP BY ALL
      ),
      agg AS (
        SELECT %s, ca.activity, sum(ca.wm) AS wm, sum(ca.wpart) AS wpart,
          sum(ca.wm * ca.wm) AS sum_yc2, sum(ca.wm * cw.w_c) AS sum_ycwc
        FROM ca JOIN cw ON %s AND ca.cluster_id IS NOT DISTINCT FROM cw.cluster_id
        GROUP BY ALL
      )", cols("p"), sums, cols("ca"), key_join("ca", "cw"))
    se_col <- ",
        CASE WHEN tot.n_clusters > 1 THEN
          sqrt(GREATEST(0.0,
            (COALESCE(agg.sum_yc2, 0.0) - 2.0 * minutes_per_person * COALESCE(agg.sum_ycwc, 0.0)
             + power(minutes_per_person, 2) * tot.sum_wc2)
            * (CAST(tot.n_clusters AS DOUBLE) / (tot.n_clusters - 1))
          )) / tot.population
        END AS se"
  } else {
    tot_cte <- sprintf("
      tot AS (
        SELECT %s, count(*) AS n_persons, sum(weight) AS population FROM p GROUP BY ALL
      )", keys_csv)
    agg_cte <- sprintf("
      agg AS (
        SELECT %s, pa.activity, %s
        FROM pa JOIN p USING (round, hhid, person_id)
        GROUP BY ALL
      )", cols("p"), sums)
    se_col <- ""
  }

  # LEFT keeps the groups in which no person did the activity
  sql <- paste0(
    sprintf("WITH p AS (SELECT %s FROM person %s),", p_select, where_sql),
    tot_cte,
    sprintf(",
      pa AS (
        SELECT a.round, a.hhid, a.person_id, %s AS activity, sum(a.%s) AS m
        FROM activity a
        SEMI JOIN p ON p.round = a.round AND p.hhid = a.hhid AND p.person_id = a.person_id
        %s
        GROUP BY ALL
      ),", act_expr, min_col, act_filter),
    agg_cte,
    sprintf("
      SELECT %s, %s AS activity,
        COALESCE(agg.wm, 0.0) / tot.population AS minutes_per_person,
        LEAST(COALESCE(agg.wpart, 0.0) / tot.population, 1) AS participation, -- float sums can exceed 1
        agg.wm / NULLIF(agg.wpart, 0) AS minutes_per_participant,
        tot.n_persons, tot.population%s
      FROM tot %s JOIN agg ON %s
      ORDER BY ALL",
      cols("tot"), if (is.null(codes)) "agg.activity" else act_expr, se_col,
      if (is.null(codes)) "INNER" else "LEFT", key_join("tot", "agg")
    )
  )
  tibble::as_tibble(DBI::dbGetQuery(con, sql))
}

#' Participation rate in an activity group
#'
#' Weighted share of persons who did the activity on the diary day. A
#' convenience wrapper around [tus_time_spent()].
#'
#' @inheritParams tus_time_spent
#' @return A tibble with `round`, the `by` columns, `activity` and
#'   `participation`.
#' @export
#' @examples
#' con <- tus_connect(tus_example_dir())
#' tus_participation(con, by = "sex", activity = "broad")
#' tus_disconnect(con)
tus_participation <- function(con, by = "sex", activity = "broad", rounds = NULL,
                              min_age = 6, max_age = NULL, where = NULL, codes = NULL) {
  out <- tus_time_spent(
    con, by = by, activity = activity, rounds = rounds,
    min_age = min_age, max_age = max_age, where = where, codes = codes
  )
  out[setdiff(names(out), c("minutes_per_person", "minutes_per_participant", "n_persons", "population"))]
}

#' Unpaid domestic and care work
#'
#' Minutes in a day per person, participation and minutes per participant
#' in unpaid domestic services (ICATUS major 3, 1998 group IV) and unpaid
#' caregiving for household members (ICATUS major 4, 1998 group V). This
#' is the headline indicator of the Time Use Surveys.
#'
#' @inheritParams tus_time_spent
#' @param by Person columns to group by. Default `c("sex", "sector")`.
#' @return A tibble as from [tus_time_spent()], with `activity` one of
#'   `unpaid_domestic` and `unpaid_care`.
#' @export
#' @examples
#' con <- tus_connect(tus_example_dir())
#' tus_unpaid_work(con, by = "sex")
#' tus_disconnect(con)
tus_unpaid_work <- function(con, by = c("sex", "sector"), rounds = NULL,
                            min_age = 6, max_age = NULL, where = NULL, se = FALSE) {
  out <- tus_time_spent(
    con, by = by, activity = "broad", rounds = rounds,
    min_age = min_age, max_age = max_age, where = where, se = se
  )
  out[out$activity %in% c("unpaid_domestic", "unpaid_care"), ]
}

#' Activity codes and labels
#'
#' @param era `"icatus2016"` (2019, 2024) or `"tus1998"`. `NULL` gives both.
#' @return A tibble with `era`, `code`, `label`, `division`,
#'   `division_label`, `major` and `major_label`. Labels of the 1998 codes
#'   come from a poor scan and some are approximate.
#' @export
#' @examples
#' head(tus_activity_codes("icatus2016"))
tus_activity_codes <- function(era = NULL) {
  d <- .tus_concordance("activity_codes.csv")
  if (!is.null(era)) d <- d[d$era %in% era, ]
  tibble::as_tibble(d)
}

#' Person and household variable code labels
#'
#' Codebook labels for coded columns in the `person` table of TUS 2019 and
#' TUS 2024 (`activity_status`, `marital_status`, `education`,
#' `social_group`, `religion`, `day_of_week`, and `subround`), from the
#' MoSPI Schedule 10.6 code list.
#'
#' @param variable Optional character vector of variable names to filter to.
#'   `NULL` (default) returns all coded variables.
#' @return A tibble with `era`, `variable`, `code` and `label`.
#' @export
#' @examples
#' tus_person_codes("activity_status")
#' tus_person_codes("social_group")
tus_person_codes <- function(variable = NULL) {
  d <- .tus_concordance("person_codes.csv")
  if (!is.null(variable)) {
    bad <- setdiff(variable, unique(d$variable))
    if (length(bad) > 0L) {
      cli::cli_abort(c(
        "Unknown variable{?s} {.val {bad}}.",
        "i" = "Valid variables: {.val {unique(d$variable)}}."
      ))
    }
    d <- d[d$variable %in% variable, ]
  }
  tibble::as_tibble(d)
}

#' @noRd
.check_person_cols <- function(con, cols, arg = "by") {
  if (length(cols) == 0L) return(invisible(TRUE))
  valid <- DBI::dbListFields(con, "person")
  bad <- setdiff(cols, valid)
  if (length(bad) > 0L) {
    cli::cli_abort(c(
      "{cli::qty(bad)}Unknown column{?s} in {.arg {arg}}: {.field {bad}}.",
      "i" = "Valid {.code person} columns: {.field {valid}}."
    ))
  }
  invisible(TRUE)
}

#' @noRd
.tus_person_filter <- function(con, rounds, min_age, max_age = NULL, where = NULL) {
  w <- c("has_diary", sprintf("age >= %d", as.integer(min_age)))
  if (!is.null(max_age)) w <- c(w, sprintf("age <= %d", as.integer(max_age)))
  if (!is.null(rounds)) w <- c(w, sprintf("round IN (%s)", paste(.sql_str(rounds), collapse = ", ")))
  if (!is.null(where)) {
    if (!is.list(where) || is.null(names(where)) || any(!nzchar(names(where)))) {
      cli::cli_abort("{.arg where} must be a named list of {.code person} column filters.")
    }
    .check_person_cols(con, names(where), arg = "where")
    for (nm in names(where)) {
      vals <- where[[nm]]
      if (length(vals) == 0L) {
        cli::cli_abort("Filter {.field {nm}} in {.arg where} cannot be empty.")
      }
      col <- .sql_ident(nm)
      has_na <- anyNA(vals)
      non_na <- vals[!is.na(vals)]
      parts <- character(0)
      if (length(non_na) > 0L) {
        lit <- if (is.logical(non_na)) {
          ifelse(non_na, "TRUE", "FALSE")
        } else if (is.numeric(non_na)) {
          format(non_na, scientific = FALSE, trim = TRUE)
        } else {
          .sql_str(as.character(non_na))
        }
        parts <- c(parts, sprintf("%s IN (%s)", col, paste(lit, collapse = ", ")))
      }
      if (has_na) parts <- c(parts, sprintf("%s IS NULL", col))
      w <- c(w, sprintf("(%s)", paste(parts, collapse = " OR ")))
    }
  }
  paste("WHERE", paste(w, collapse = " AND "))
}
