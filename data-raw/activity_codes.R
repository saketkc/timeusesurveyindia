# Build inst/extdata/concordance/activity_codes.csv
#
# 2019/2024: ICATUS 2016 as printed in Annexure I of
#   "Instructions_TUS_2024 (2).pdf" (pages 79-85).
# 1998: "Classification_TUS_98.pdf" (Annexure III of the 1998 report).
#
# These pages are indented lists, in which pdfexorcist finds no table, so this
# script parses pdftotext -layout output.
# Run from the package root: Rscript data-raw/activity_codes.R

raw <- path.expand("~/data/timeuse_raw")

pdf_lines <- function(path, first = NULL, last = NULL) {
  pages <- if (is.null(first)) character() else c("-f", first, "-l", last)
  system2("pdftotext", c("-layout", pages, shQuote(path), "-"), stdout = TRUE)
}

# the 1998 PDF prints some labels one line above their code
parse_codes <- function(lines, code_re, alone_re = NULL) {
  code <- character()
  label <- character()
  last_text <- NA_character_
  appended <- NA_character_
  for (ln in lines) {
    m <- regmatches(ln, regexec(code_re, ln, perl = TRUE))[[1]]
    if (length(m) == 3L) {
      code <- c(code, m[2])
      label <- c(label, trimws(m[3]))
      last_text <- NA_character_
    } else if (!is.null(alone_re) && grepl(alone_re, ln) && !is.na(last_text)) {
      if (!is.na(appended)) {
        # undo: the text was added to the label of the previous code
        prev <- label[length(label)]
        label[length(label)] <- trimws(substr(prev, 1, nchar(prev) - nchar(appended)))
      }
      code <- c(code, sub(alone_re, "\\1", ln))
      label <- c(label, last_text)
      last_text <- NA_character_
      appended <- NA_character_
    } else if (length(code) > 0L && grepl("^\\s{20,}[A-Za-z(]", ln)) {
      appended <- trimws(ln)
      label[length(label)] <- paste(label[length(label)], appended)
      last_text <- appended
    } else if (grepl("^\\s+[A-Za-z(]", ln)) {
      appended <- NA_character_
      last_text <- trimws(ln)
    }
  }
  data.frame(code = code, label = gsub("\\s+", " ", label))
}

# ---- ICATUS 2016 (2019, 2024) ----
ic <- pdf_lines(file.path(raw, "DDI-IND-NSO-TUS-2024-24", "Instructions_TUS_2024 (2).pdf"), 79, 85)
ic <- ic[!grepl("Instructions to Field Staff|Chapter Three|Annexure|ICATUS|Activity title|^division|^Major|^\\s*C-\\d+", ic)]
ic <- ic[nzchar(trimws(ic))]
icatus <- parse_codes(ic, "^\\s*([1-9]|[1-9][0-9]|[1-9][0-9]{2})\\s{2,}(\\S.*)$")
icatus$level <- c("major", "division", "group")[nchar(icatus$code)]
groups <- icatus[icatus$level == "group", ]
majors <- icatus[icatus$level == "major", ]
divisions <- icatus[icatus$level == "division", ]
icatus_out <- data.frame(
  era = "icatus2016",
  code = groups$code,
  label = groups$label,
  division = substr(groups$code, 1, 2),
  division_label = divisions$label[match(substr(groups$code, 1, 2), divisions$code)],
  major = substr(groups$code, 1, 1),
  major_label = majors$label[match(substr(groups$code, 1, 1), majors$code)]
)

# ---- TUS 1998 classification ----
t98 <- pdf_lines(file.path(raw, "IND-CSO-TUS-1998-v1.0", "Classification_TUS_98.pdf"))
c98 <- parse_codes(t98, "^\\s*(?:\\S{1,3}:\\s+)?([1-9][0-9]{2})\\s*[.:]?\\s{1,}(\\S.*)$", alone_re = "^\\s*([1-9][0-9]{2})\\s*[.:]?\\s*$")
c98 <- c98[!duplicated(c98$code), ]
major98 <- c(
  "1" = "Primary production activities",
  "2" = "Secondary activities",
  "3" = "Trade, business and services",
  "4" = "Household maintenance, management and shopping for own household",
  "5" = "Care for children, the sick, elderly and disabled for own household",
  "6" = "Community services and help to other households",
  "7" = "Learning",
  "8" = "Social and cultural activities, mass media, etc.",
  "9" = "Personal care and self-maintenance"
)
out98 <- data.frame(
  era = "tus1998",
  code = c98$code,
  label = c98$label,
  division = substr(c98$code, 1, 2),
  division_label = NA_character_,
  major = substr(c98$code, 1, 1),
  major_label = unname(major98[substr(c98$code, 1, 1)])
)

out <- rbind(icatus_out, out98)
stopifnot(!anyDuplicated(out[c("era", "code")]), all(!is.na(out$major_label)))
write.csv(out, "inst/extdata/concordance/activity_codes.csv", row.names = FALSE)
message(nrow(icatus_out), " ICATUS groups, ", nrow(out98), " TUS-1998 codes")
