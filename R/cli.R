#' Path to the tus command-line script
#'
#' Returns the file path to the `tus` command-line executable shipped with the
#' package. Run [tus_install_cli()] to place `tus` onto your `PATH`.
#'
#' @return A character string with the executable path.
#' @seealso [tus_install_cli()]
#' @examples
#' tus_cli_path()
#' @export
tus_cli_path <- function() {
  system.file("bin", "tus", package = "timeusesurveyindia")
}


#' Install the tus command-line tool
#'
#' Writes a small launcher, `tus` (`tus.cmd` on Windows), into `dir`. The
#' launcher runs the command-line tool of the package with `Rscript`. After
#' this step, you can type `tus` in a terminal, if `dir` is on your `PATH`.
#' For the commands, refer to [tus_cli()].
#'
#' @param dir Directory for the launcher, for example `"~/.local/bin"`. The
#'   function makes the directory if it does not exist. If `NULL`, an
#'   interactive session asks before it writes to `"~/.local/bin"` (on Windows,
#'   to `tus/bin` in `LOCALAPPDATA`). A script must give `dir`.
#' @param overwrite If `TRUE`, the function replaces a launcher that is
#'   already in `dir`.
#' @return The path of the launcher, invisibly.
#' @seealso [tus_cli()], [tus_cli_path()]
#' @examples
#' \donttest{
#' tus_install_cli(tempdir())
#' }
#' @export
tus_install_cli <- function(dir = NULL, overwrite = FALSE) {
  .tus_cli_write_launcher(dir, overwrite)
}


#' Command-line interface
#'
#' Runs the `tus` command-line tool from R. To type `tus` in a terminal, use
#' [tus_install_cli()] one time. For the full list of commands and options,
#' use `tus help`:
#'
#' ```sh
#' tus indicators meals                 # search the activities
#' tus setup                            # download, build and harmonize
#' tus estimate unpaid_domestic --by sex
#' tus estimate 311 --by state,sex --rounds 2019,2024
#' ```
#'
#' An activity is a broad group, for example `unpaid_care`, or an activity
#' code with one, two or three digits. Codes of 1998 and codes of 2019 and 2024
#' have different meanings. Thus, `estimate` does not accept a code for rounds
#' of both classifications.
#'
#' The data directory is `--data-dir`, else the `TUS_DATA_DIR` environment
#' variable, else the `tus.data_dir` option, else
#' `tools::R_user_dir("timeusesurveyindia", "data")`. The raw files are in
#' `--raw-dir`, else in `raw` in the data directory.
#'
#' The API key is read from the `MOSPI_KEY` environment variable only, so it
#' never appears in the process list or shell history.
#'
#' @param args Character vector of command-line arguments.
#' @return Exit status (`0L` on success, `1L` on error), invisibly.
#' @seealso [tus_install_cli()], [tus_indicators()]
#' @export
#' @examples
#' tus_cli("help")
#' tus_cli(c("indicators", "meals"))
#' tus_cli(c("estimate", "unpaid_domestic", "--by", "sex", "--data-dir", tus_example_dir()))
tus_cli <- function(args = commandArgs(trailingOnly = TRUE)) {
  invisible(.tus_cli_run(args))
}


# options without a value
.TUS_CLI_FLAGS <- c("fuzzy", "append", "no-bar", "se", "all-files")

.tus_cli_default_dir <- function() .tus_default_dir()

# a build can start in an empty directory, which .tus_cli_resolve_data_dir() refuses
.tus_cli_output_dir <- function(dir = NULL) {
  env <- Sys.getenv("TUS_DATA_DIR")
  path.expand(dir %||% if (nzchar(env)) env else .tus_default_dir())
}

# --measure value = column of the estimate
.TUS_CLI_MEASURES <- c(
  minutes = "minutes_per_person", participation = "participation_pct", participant = "minutes_per_participant"
)

# values that shell completion offers
.tus_cli_choices <- function() {
  list(
    format = .TUS_CLI_FORMATS,
    by = c("sex", "sector", "state", "district", "age_group", "day_type"),
    level = c("broad", "major", "division", "code"),
    measure = names(.TUS_CLI_MEASURES),
    rounds = c(tus_rounds()$year, "all"),
    rule = c("all", "major")
  )
}

# the argument parser and the shell completions both read this table
.tus_cli_commands <- function() {
  out <- c("format", "out", "table", "append")
  raw <- c("raw-dir", "data-dir")
  # args: largest number of positional arguments
  cmd <- function(desc, ..., args = 0) list(desc = desc, opts = c(...), args = args)
  list(
    indicators = cmd("List or search the activities", "level", "rounds", "fuzzy", "threshold", "limit", out, args = Inf),
    explain    = cmd("Explain an activity", "rounds", args = 1),
    rounds     = cmd("List the survey rounds", out),
    labels     = cmd("Show the coded values of a variable", setdiff(out, "table"), args = 1),
    estimate   = cmd(
      "Compute weighted estimates", "by", "rounds", "measure", "state", "top", "sort", "min-age", "max-age",
      "rule", "se", "no-bar", "data-dir", out,
      args = 1
    ),
    download   = cmd("Download the raw files", "rounds", "all-files", raw),
    build      = cmd("Build the Parquet files from the raw files", "rounds", raw),
    harmonize  = cmd("Make the person and activity tables", "data-dir"),
    setup      = cmd("Download, build and harmonize", "rounds", "all-files", raw),
    status     = cmd("Show the stage of each round", raw, out),
    completion = cmd("Print shell tab completion", args = 1)
  )
}


.tus_cli_usage <- function() {
  dot <- paste0("  ", .tus_ui_sym("bullet"), "  ")
  cmd_row <- function(cmd, desc) {
    paste0("  ", cli::col_cyan(formatC(cmd, width = 42L, flag = "-")), " ", desc)
  }
  paste(
    c(
      .tus_ui_banner(
        paste0("tus ", .tus_cli_version(), dot, "Time Use Survey CLI"),
        paste0(
          "DuckDB/Parquet analysis", dot,
          "Data: ", cli::style_hyperlink("microdata.gov.in", "https://microdata.gov.in")
        )
      ),
      "",
      paste0(cli::style_bold("Usage: "), "tus ", cli::col_cyan("<command>"), " [arguments] ", cli::col_silver("[options]")),
      "",
      .tus_ui_rule("Search & Discovery", "no data needed"),
      cmd_row("indicators [query] [--level L] [--fuzzy]", "List or search the activities (broad, major, division, code)"),
      cmd_row("explain <activity>", "Explain an activity"),
      cmd_row("rounds", "List the survey rounds: 1998, 2019, 2024"),
      cmd_row("labels [variable]", "Show the coded values of a person variable"),
      "",
      .tus_ui_rule("Quick Analysis", "DuckDB on local Parquet"),
      cmd_row("estimate <activity> [--by sex,state]", "Minutes in a day and participation (--state, --top, --sort)"),
      cmd_row("  --rounds 2019,2024|all", "Rounds (default: 2024)"),
      cmd_row("  --measure minutes|participation|participant", "Column for --sort, --top and the bars"),
      cmd_row("  --min-age N --max-age N --rule all|major", "Population (default: age 6 and above) and time rule"),
      cmd_row("  --se", "Add the standard error of the minutes"),
      "",
      .tus_ui_rule("Data Setup & Management", "download needs MOSPI_KEY"),
      cmd_row("setup [--rounds 2019,2024]", "Download, build and harmonize"),
      cmd_row("download | build | harmonize", "One step of the setup"),
      cmd_row("status", "Show the stage of each round and the next command"),
      "",
      .tus_ui_rule("Output & Shell Options"),
      cmd_row("--data-dir DIR --raw-dir DIR", "Parquet and raw directories (or set TUS_DATA_DIR)"),
      cmd_row(paste0("--format ", paste(.TUS_CLI_FORMATS, collapse = "|")), "Output format (auto-inferred from --out extension)"),
      cmd_row("--out FILE [--table NAME] [--append]", "Export query results to CSV, TSV, JSON, Parquet, or DuckDB"),
      cmd_row("completion <bash|zsh> | --no-color", "Shell tab completion or plain output (--version for version)"),
      "",
      cli::col_silver(paste0("Default data directory: ", .tus_ui_shorten_home(.tus_cli_output_dir())))
    ),
    collapse = "\n"
  )
}


# "2019,2024" to c("TUS-2019", "TUS-2024"); "all" to every round
.tus_cli_rounds <- function(x, default = NULL) {
  if (is.null(x)) {
    return(default)
  }
  x <- toupper(trimws(strsplit(x, ",", fixed = TRUE)[[1L]]))
  if (identical(x, "ALL")) {
    return(tus_rounds()$round)
  }
  x <- unique(ifelse(grepl("^[0-9]{4}$", x), paste0("TUS-", x), x))
  bad <- setdiff(x, tus_rounds()$round)
  if (length(bad)) cli::cli_abort("Unknown round {.val {bad}}. Choose {.or {.val {tus_rounds()$round}}}, or all.")
  x
}

# The R call in tus_status() as a shell command
.tus_cli_next_step <- function(stage, round) {
  year <- sub("TUS-", "", round)
  out <- rep("-", length(stage))
  out[stage %in% c("built", "stale")] <- "tus harmonize"
  i <- stage == "missing"
  out[i] <- paste("tus download --rounds", year[i])
  i <- stage == "downloaded"
  out[i] <- paste("tus build --rounds", year[i])
  out
}


# ctx comes from .tus_cli_context()
.tus_cli_command <- function(cmd, pos, ctx) {
  opt <- ctx$opt
  emit <- ctx$emit
  query <- if (length(pos)) paste(pos, collapse = " ")
  need <- function(n, usage) if (length(pos) < n) cli::cli_abort("Usage: tus {usage}")
  heading <- function(left, right) cat(.tus_ui_rule(left, right), "\n", sep = "")
  one_of <- function(name, choices) {
    x <- tolower(opt(name, choices[1L]))
    if (!x %in% choices) cli::cli_abort("{.code --{name}} must be {.or {.val {choices}}}.")
    x
  }

  if (cmd == "indicators") {
    lim <- ctx$int("limit", Inf)
    era <- .tus_round_era(.tus_cli_rounds(opt("rounds"), "TUS-2024"))
    res <- tus_indicators(query, level = opt("level"), era = era, fuzzy = isTRUE(opt("fuzzy")), fuzzy_threshold = ctx$threshold)
    if (ctx$to_screen) {
      if (is.null(query) && is.null(opt("level"))) {
        res <- res[res$level %in% c("broad", "major"), ]
        cli::cli_alert_info("Give a search text, or {.code --level division} or {.code --level code}, for the detailed activities.")
      }
      if (nrow(res) == 0L && !isTRUE(opt("fuzzy"))) cli::cli_alert_info("No activity matches. Try {.code --fuzzy}.")
    }
    return(emit(res, lim))
  }

  if (cmd == "explain") {
    need(1L, "explain <activity>")
    rounds <- .tus_cli_rounds(opt("rounds"), "TUS-2024")
    ind <- .tus_activity(pos[1L], rounds)
    if (ind$level != "broad" && !length(ind$codes)) {
      cli::cli_abort("No activity code starts with {.val {ind$name}} in {.val {rounds}}.")
    }
    cat(.tus_ui_banner(ind$name, cli::col_silver(ind$level)), "\n", sep = "")
    cat(paste(.tus_ui_kv(
      c("Activity", "Classification", "Codes", "Weight", "Shell"),
      c(
        ind$label,
        if (ind$level == "broad") "Comparable in 1998, 2019 and 2024" else ind$era,
        if (ind$level == "broad") "-" else paste(ind$codes, collapse = ", "),
        "weight (survey weight of the person)",
        cli::col_cyan(paste0("tus estimate ", ind$name, " --by sex", if (!is.null(opt("rounds"))) paste(" --rounds", opt("rounds"))))
      )
    ), collapse = "\n"), "\n", sep = "")
    return(0L)
  }

  if (cmd == "rounds") {
    return(emit(tus_rounds()[c("round", "year", "era", "coverage", "idno")]))
  }

  if (cmd == "labels") {
    codes <- tus_person_codes(if (length(pos)) pos[1L])
    return(emit(codes[if (length(pos)) c("code", "label") else c("variable", "code", "label")]))
  }

  if (cmd == "estimate") {
    need(1L, "estimate <activity> [--by sex,state,...] [--rounds 2019,2024] [--state NAME] [--top N] [--sort desc|asc]")
    rounds <- .tus_cli_rounds(opt("rounds"), "TUS-2024")
    rule <- one_of("rule", c("all", "major"))
    value <- .TUS_CLI_MEASURES[[one_of("measure", names(.TUS_CLI_MEASURES))]]
    by <- if (!is.null(opt("by"))) trimws(strsplit(opt("by"), ",", fixed = TRUE)[[1L]])
    if (!is.null(opt("state"))) by <- unique(c("state", by))
    ind <- .tus_activity(pos[1L], rounds)
    min_age <- ctx$int("min-age", 6L)
    max_age <- ctx$int("max-age")

    con <- suppressMessages(tus_connect(.tus_cli_resolve_data_dir(opt("data-dir"))))
    on.exit(tus_disconnect(con), add = TRUE)
    res <- .tus_estimate(con, ind, by, rounds, min_age = min_age, max_age = max_age, rule = rule, se = isTRUE(opt("se")))
    if ("TUS-1998" %in% rounds) cli::cli_alert_info("The 1998 survey has six states only.")
    res <- .tus_cli_filter_rows(res, value, opt("state"), ctx$sort, ctx$top)
    if (!ctx$to_screen) {
      return(emit(res))
    }
    heading(
      paste0("Time use ", paste(sub("TUS-", "", rounds), collapse = ", "), ": ", ind$name),
      paste0(ind$label, ", age ", min_age, if (is.null(max_age)) "+" else paste0("-", max_age))
    )
    res <- res[setdiff(names(res), c("activity", "population", if (length(rounds) == 1L) "round"))]
    if (nrow(res) > 1L && !isTRUE(opt("no-bar"))) {
      res$bar <- .tus_ui_hbar(res[[value]], max_val = if (value == "participation_pct") 100)
    }
    # the full names do not fit a terminal
    short <- c(minutes_per_person = "minutes", participation_pct = "percent", minutes_per_participant = "min/doer", n_persons = "n")
    res[names(short)[1:3]] <- lapply(res[names(short)[1:3]], round, 1)
    hit <- names(res) %in% names(short)
    names(res)[hit] <- short[names(res)[hit]]
    if (any(res$n < 30)) cli::cli_alert_warning("Rows with n below 30 are not reliable.")
    cli::cli_alert_info("minutes: mean of all persons in a day. percent: persons who did it. min/doer: mean of those persons.")
    return(emit(res))
  }

  data_dir <- .tus_cli_output_dir(opt("data-dir"))
  raw_dir <- path.expand(opt("raw-dir") %||% file.path(data_dir, "raw"))
  if (cmd == "status") {
    res <- tus_status(data_dir, raw_dir)
    res$next_step <- .tus_cli_next_step(res$stage, res$round)
    if (ctx$to_screen) heading("Time Use Survey data", .tus_ui_shorten_home(data_dir))
    return(emit(res))
  }

  t0 <- Sys.time()
  rounds <- .tus_cli_rounds(opt("rounds"))
  all <- tus_rounds()
  cli::cli_h1("tus {cmd}")
  if (cmd %in% c("download", "setup")) {
    done <- tus_download(raw_dir, rounds, all_files = isTRUE(opt("all-files")))
    if (is.null(done)) cli::cli_abort("The download is not complete. Run the command again.")
    gone <- setdiff(rounds %||% all$round, all$round[.tus_has_raw(raw_dir)])
    if (length(gone)) cli::cli_abort("Not downloaded: {.val {gone}}.")
  }
  if (cmd %in% c("build", "setup")) {
    todo <- rounds %||% all$round[.tus_has_raw(raw_dir)]
    if (!length(todo)) cli::cli_abort("No raw data in {.path {raw_dir}}. Run {.code tus download} first.")
    tus_build(raw_dir, data_dir, todo)
  }
  if (cmd != "download") {
    tus_harmonize(data_dir)
    st <- tus_status(data_dir, raw_dir)
    gone <- intersect(if (cmd == "harmonize") st$round[st$stage == "stale"] else todo, st$round[st$stage != "ready"])
    if (length(gone)) cli::cli_abort("Not ready: {.val {gone}}. Refer to {.code tus status}.")
  }
  cli::cli_rule()
  cli::cli_alert_success("Finished in {format(round(Sys.time() - t0, 1))}.")
  0L
}
