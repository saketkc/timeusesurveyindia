.tus_ui_utf8 <- function() {
  isTRUE(cli::is_utf8_output())
}

.tus_ui_width <- function() {
  min_w <- 64L
  max_w <- 140L
  env_cols <- suppressWarnings(as.integer(Sys.getenv("COLUMNS", unset = "")))
  w <- if (length(env_cols) == 1L && !is.na(env_cols) && env_cols >= min_w) {
    env_cols
  } else {
    tryCatch(cli::console_width(), error = function(e) 100L)
  }
  if (!is.numeric(w) || length(w) != 1L || is.na(w) || w < min_w) {
    return(min_w)
  }
  as.integer(min(w, max_w))
}

.tus_ui_box_chars <- function() {
  if (.tus_ui_utf8()) {
    list(
      tl = intToUtf8(0x256dL), tr = intToUtf8(0x256eL),
      bl = intToUtf8(0x2570L), br = intToUtf8(0x256fL),
      h  = intToUtf8(0x2500L), v  = intToUtf8(0x2502L),
      tm = intToUtf8(0x252cL), mm = intToUtf8(0x253cL), bm = intToUtf8(0x2534L),
      ml = intToUtf8(0x251cL), mr = intToUtf8(0x2524L),
      el = intToUtf8(0x2026L),
      bf = intToUtf8(0x2588L), be = intToUtf8(0x2591L),
      ap = intToUtf8(0x2248L)
    )
  } else {
    list(
      tl = "+", tr = "+", bl = "+", br = "+",
      h = "-", v = "|", tm = "+", mm = "+", bm = "+",
      ml = "+", mr = "+", el = "...",
      bf = "#", be = ".", ap = "~"
    )
  }
}

.tus_ui_sym <- function(name) {
  s <- cli::symbol[[name]]
  if (is.character(s) && length(s) == 1L && nzchar(s)) s else "*"
}

.tus_ui_shorten_home <- function(p) {
  if (!.is_scalar_string(p)) {
    return(p)
  }
  home <- sub("/+$", "", path.expand("~"))
  if (nzchar(home) && startsWith(p, paste0(home, "/"))) {
    paste0("~", substring(p, nchar(home) + 1L))
  } else {
    p
  }
}

.tus_ui_badge <- function(text, kind = c("ok", "warn", "dim")) {
  kind <- match.arg(kind)
  switch(kind,
    ok = cli::col_green(paste0(.tus_ui_sym("tick"), " ", text)),
    warn = cli::col_yellow(paste0(.tus_ui_sym("bullet"), " ", text)),
    dim = cli::col_silver(paste0(.tus_ui_sym("bullet"), " ", text))
  )
}

.tus_ui_banner <- function(title, subtitle = NULL) {
  lines <- cli::style_bold(cli::col_yellow(title))
  if (!is.null(subtitle) && length(subtitle) > 0L) {
    lines <- c(lines, subtitle)
  }
  bx <- cli::boxx(
    lines,
    border_style = if (.tus_ui_utf8()) "round" else "classic",
    border_col = "silver",
    padding = c(0L, 2L, 0L, 2L)
  )
  paste(as.character(bx), collapse = "\n")
}

.tus_ui_rule <- function(left, right = NULL) {
  # cli::rule() drops a right label that does not fit
  room <- .tus_ui_width() - cli::ansi_nchar(left, type = "width") - 12L
  if (!is.null(right) && cli::ansi_nchar(right, type = "width") > room) {
    right <- if (room > 10L) cli::ansi_strtrim(right, room, ellipsis = .tus_ui_box_chars()$el)
  }
  as.character(cli::rule(
    left = cli::style_bold(left),
    right = if (!is.null(right)) cli::col_silver(right) else "",
    line_col = "silver",
    width = .tus_ui_width()
  ))
}

.tus_ui_kv <- function(labels, values) {
  if (length(labels) == 0L) {
    return(character(0))
  }
  pad_w <- max(nchar(labels))
  vapply(seq_along(labels), function(i) {
    lbl <- cli::col_silver(formatC(labels[i], width = pad_w, flag = "-"))
    paste0("  ", lbl, "  ", values[i])
  }, character(1))
}

.tus_ui_hbar <- function(values, max_val = NULL, width = 14L) {
  box <- .tus_ui_box_chars()
  vals <- as.numeric(values)
  if (is.null(max_val) || is.na(max_val) || max_val <= 0) {
    mx <- suppressWarnings(max(vals, na.rm = TRUE))
    max_val <- if (is.finite(mx) && mx > 0) mx else 1
  }
  vapply(vals, function(v) {
    if (is.na(v) || !is.finite(v) || v < 0) {
      return(strrep(box$be, width))
    }
    k <- max(0L, min(as.integer(width), as.integer(round(width * v / max_val))))
    paste0(strrep(box$bf, k), strrep(box$be, width - k))
  }, character(1))
}

.tus_ui_table <- function(df, max_rows = Inf) {
  if (!is.data.frame(df) || ncol(df) == 0L) {
    return(cli::col_silver("(0 rows)"))
  }
  total_rows <- nrow(df)
  if (total_rows == 0L) {
    return(cli::col_silver(paste0("(0 rows, ", ncol(df), " columns: ", paste(names(df), collapse = ", "), ")")))
  }

  truncated_rows <- is.finite(max_rows) && total_rows > max_rows
  show_df <- if (truncated_rows) df[seq_len(as.integer(max_rows)), , drop = FALSE] else df
  n_rows <- nrow(show_df)
  n_cols <- ncol(show_df)
  headers <- names(show_df)
  headers_low <- tolower(headers)

  box <- .tus_ui_box_chars()
  tick <- .tus_ui_sym("tick")
  cross <- .tus_ui_sym("cross")
  warn_s <- .tus_ui_sym("warning")

  is_num <- vapply(show_df, is.numeric, logical(1))
  aligns <- ifelse(is_num, "right", "left")
  plain_cols <- vector("list", n_cols)
  raw_na <- vector("list", n_cols)

  for (j in seq_len(n_cols)) {
    col <- show_df[[j]]
    nm <- headers_low[j]
    if (is.list(col)) {
      vals <- vapply(col, function(el) {
        if (is.null(el) || length(el) == 0L) NA_character_ else paste(unlist(el, use.names = FALSE), collapse = ";")
      }, character(1))
    } else if (is.logical(col)) {
      vals <- ifelse(is.na(col), NA_character_, ifelse(col, paste0(tick, " yes"), paste0(cross, " no")))
    } else if (is.numeric(col)) {
      vals <- rep(NA_character_, n_rows)
      ok <- !is.na(col)
      if (any(ok)) {
        if (nm %in% c("n", "rows", "cols", "n_vars", "page", "n_options", "indicator")) {
          vals[ok] <- trimws(format(round(col[ok]), big.mark = if (nm == "indicator") "" else ",", scientific = FALSE))
        } else if (nm %in% c("value", "rate", "pct", "mean", "sd", "size_mb", "similarity")) {
          if (nm == "value" && all(col[ok] == floor(col[ok]))) {
            vals[ok] <- trimws(format(round(col[ok]), scientific = FALSE))
          } else {
            vals[ok] <- trimws(format(round(col[ok], if (nm == "similarity") 3L else 2L), nsmall = if (nm == "value") 1L else 2L, scientific = FALSE))
          }
        } else {
          vals[ok] <- trimws(format(col[ok], scientific = FALSE, trim = TRUE, digits = 6L))
        }
      }
    } else {
      vals <- as.character(col)
    }
    na_mask <- is.na(vals) | !nzchar(trimws(vals))
    vals[na_mask] <- "-"
    vals[!na_mask] <- trimws(gsub("[\r\n\t]+", " ", vals[!na_mask]))
    if (nm == "status") {
      shown <- c(
        reproduces = paste0(tick, " reproduces"), close = paste0(box$ap, " close"),
        approximate = paste0(warn_s, " approx")
      )[tolower(vals)]
      vals <- unname(ifelse(is.na(shown), vals, shown))
    }
    plain_cols[[j]] <- vals
    raw_na[[j]] <- na_mask
  }

  col_w <- vapply(seq_len(n_cols), function(j) {
    cw <- nchar(plain_cols[[j]], type = "width", allowNA = TRUE)
    cw[is.na(cw)] <- nchar(plain_cols[[j]][is.na(cw)], type = "chars")
    hw <- nchar(headers[j], type = "width")
    max(c(hw, cw, 1L), na.rm = TRUE)
  }, integer(1))

  # Fit table to terminal width while NEVER truncating key identifier columns
  term_w <- .tus_ui_width()
  chrome_w <- 3L * n_cols + 1L
  avail <- max(20L, term_w - chrome_w)
  if (sum(col_w) > avail) {
    is_no_trunc <- headers_low %in% c(
      "indicator", "name", "variable", "domain", "table", "measure",
      "age_group", "residence", "value", "rate", "pct", "n", "bar", "status"
    )
    is_primary <- headers_low %in% c("state", "district", "label", "variable_label", "question_text")
    is_secondary <- headers_low %in% c("topic", "category", "description", "response_options", "note", "join_hint", "recode", "view")
    floor_w <- ifelse(is_primary, 18L, ifelse(is_secondary, 10L, 12L))
    min_w <- pmin(col_w, pmax(nchar(headers, type = "width"), floor_w))
    min_w[is_no_trunc] <- col_w[is_no_trunc]
    shrinkable <- !is_no_trunc
    while (sum(col_w) > avail && any(shrinkable)) {
      slack <- (col_w - min_w) * as.integer(shrinkable)
      if (all(slack <= 0L)) {
        cand <- which(shrinkable & col_w > 8L)
        if (length(cand) == 0L) break
        idx <- cand[which.max(col_w[cand])]
        col_w[idx] <- col_w[idx] - 1L
      } else {
        sec_slack <- slack * as.integer(is_secondary)
        idx <- if (any(sec_slack > 0L)) which.max(sec_slack) else which.max(slack)
        col_w[idx] <- col_w[idx] - 1L
      }
    }
  }

  # ansi_strtrim() also cuts the strings that fit exactly, if it gets a vector
  fit <- function(x, j) {
    over <- cli::ansi_nchar(x, type = "width") > col_w[j]
    x[over] <- as.character(cli::ansi_strtrim(x[over], col_w[j], ellipsis = box$el))
    x
  }
  styled_headers <- vapply(seq_len(n_cols), function(j) {
    cli::style_bold(cli::ansi_align(fit(headers[j], j), width = col_w[j], align = aligns[j]))
  }, character(1))

  styled_cols <- vector("list", n_cols)
  for (j in seq_len(n_cols)) {
    trunc_vals <- fit(plain_cols[[j]], j)
    nm <- headers_low[j]
    styled_vals <- trunc_vals
    for (i in seq_len(n_rows)) {
      v <- trunc_vals[i]
      if (isTRUE(raw_na[[j]][i])) {
        styled_vals[i] <- cli::col_silver(v)
      } else if (nm == "status") {
        styled_vals[i] <- if (grepl("reproduces$", v)) {
          cli::col_green(v)
        } else if (grepl("close$", v)) {
          cli::col_yellow(v)
        } else {
          cli::col_red(v)
        }
      } else if (nm %in% c("name", "variable", "domain", "table", "measure")) {
        styled_vals[i] <- cli::col_cyan(v)
      } else if (nm == "indicator") {
        styled_vals[i] <- cli::col_yellow(v)
      } else if (nm == "residence") {
        styled_vals[i] <- switch(tolower(v),
          total = cli::col_yellow(v),
          urban = cli::col_cyan(v),
          rural = cli::col_green(v),
          v
        )
      } else if (nm == "has_labels") {
        styled_vals[i] <- if (grepl("yes$", v)) cli::col_green(v) else cli::col_red(v)
      } else if (nm == "bar") {
        n_fill <- nchar(gsub(box$be, "", v, fixed = TRUE))
        n_empty <- nchar(v) - n_fill
        styled_vals[i] <- paste0(
          cli::col_green(strrep(box$bf, n_fill)),
          cli::col_silver(strrep(box$be, n_empty))
        )
      }
    }
    styled_cols[[j]] <- cli::ansi_align(styled_vals, width = col_w[j], align = aligns[j])
  }

  segs <- vapply(col_w, function(w) strrep(box$h, w + 2L), character(1))
  top_line <- cli::col_silver(paste0(box$tl, paste(segs, collapse = box$tm), box$tr))
  mid_line <- cli::col_silver(paste0(box$ml, paste(segs, collapse = box$mm), box$mr))
  bot_line <- cli::col_silver(paste0(box$bl, paste(segs, collapse = box$bm), box$br))
  sep_v <- cli::col_silver(box$v)

  hdr_line <- paste0(sep_v, " ", paste(styled_headers, collapse = paste0(" ", sep_v, " ")), " ", sep_v)
  body_lines <- vapply(seq_len(n_rows), function(i) {
    row_cells <- vapply(styled_cols, `[`, character(1), i)
    paste0(sep_v, " ", paste(row_cells, collapse = paste0(" ", sep_v, " ")), " ", sep_v)
  }, character(1))

  out_lines <- c(top_line, hdr_line, mid_line, body_lines, bot_line)
  if (truncated_rows) {
    foot <- paste0("Showing ", n_rows, " of ", total_rows, " rows (pass --limit or --out FILE for more)")
    out_lines <- c(out_lines, cli::col_silver(foot))
  }
  paste(out_lines, collapse = "\n")
}
