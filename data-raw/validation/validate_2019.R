# Validate TUS 2019 estimates against the published report tables.
#
# Source: Statement 7.1 of the TUS 2019 report (Final_TUS_Report_28092020.rar,
# Excel_TUS_Tables_for_hyperlink/State/S7.1.xlsx): minutes in a day per person
# of age 6 and above in each ICATUS major division, all activities in a slot,
# by state x sector x sex. National rows are in Table 8 (all-India).
#
# Pass: |package - published| <= 1 minute for the published integers
# (rounding gives up to 0.5).
#
# Usage: Rscript data-raw/validation/validate_2019.R [data_dir] [report_dir]

args <- commandArgs(trailingOnly = TRUE)
data_dir <- if (length(args) >= 1) args[1] else "~/data/timeuse_parquet"
report_dir <- if (length(args) >= 2) args[2] else "~/data/timeuse_raw/report2019/Excel_TUS_Tables_for_hyperlink"

devtools::load_all(quiet = TRUE)

# ---- published: Statement 7.1 -> long table ----
s <- suppressMessages(readxl::read_excel(file.path(path.expand(report_dir), "State", "S7.1.xlsx"),
  col_names = FALSE, col_types = "text"
))
s <- as.data.frame(s)
lab <- trimws(s[[1]])
majors <- tus_activity_codes("icatus2016")
major_labels <- unique(majors[c("major", "major_label")])
rows <- list()
state <- NA_character_
sector <- NA_character_
for (i in seq_along(lab)) {
  l <- lab[i]
  if (is.na(l)) next
  if (startsWith(l, "Statement")) {
    state <- trimws(s[[1]][i + 1])
    next
  }
  if (tolower(l) %in% c("rural", "urban", "rural+urban")) {
    sector <- tolower(l)
    next
  }
  m <- match(tolower(l), tolower(major_labels$major_label))
  if (is.na(m)) next
  rows[[length(rows) + 1]] <- data.frame(
    state_name = state, sector = sector, major = major_labels$major[m],
    male = as.numeric(s[[4]][i]), female = as.numeric(s[[7]][i]), person = as.numeric(s[[10]][i])
  )
}
pub <- do.call(rbind, rows)
pub <- tidyr::pivot_longer(pub, c(male, female, person), names_to = "sex", values_to = "published")

# ---- package estimates ----
con <- tus_connect(data_dir)
cols <- c("state_name", "sector", "sex", "activity", "minutes_per_person")
one <- function(by) {
  e <- tus_time_spent(con, by = by, activity = "major", rounds = "TUS-2019")
  if (!"sex" %in% by) e$sex <- "person"
  if (!"sector" %in% by) e$sector <- "rural+urban"
  if (!"state_name" %in% by) e$state_name <- "all-India"
  e[e$sex != "transgender", cols]
}
est <- do.call(rbind, list(
  one(c("state_name", "sector", "sex")), one(c("state_name", "sector")),
  one(c("state_name", "sex")), one("state_name"),
  one(c("sector", "sex")), one("sector"), one("sex"), one(character())
))
tus_disconnect(con)

# report spellings of a few states differ from TUS_STATE_CODES
norm <- function(x) {
  x <- gsub("[^a-z]", "", tolower(x))
  x <- sub("^allindia.*", "allindia", x)
  x <- sub("^anislands$", "andamannicobarislands", x)
  sub("^(dadranagarhaveli|dnhaveli)$", "dnh", x)
}
pub$key <- paste(norm(pub$state_name), pub$sector, pub$sex, pub$major)
est$key <- paste(norm(est$state_name), est$sector, est$sex, est$activity)
cmp <- merge(pub, est[c("key", "minutes_per_person")], by = "key")
cmp$diff <- cmp$minutes_per_person - cmp$published

cat(sprintf(
  "Statement 7.1: %d published cells, %d matched to estimates\n",
  nrow(pub), nrow(cmp)
))
cat(sprintf(
  "within 1 minute: %.1f%%; max |diff| = %.2f; mean |diff| = %.3f\n",
  100 * mean(abs(cmp$diff) <= 1), max(abs(cmp$diff)), mean(abs(cmp$diff))
))
bad <- cmp[abs(cmp$diff) > 1, c("state_name", "sector", "sex", "major", "published", "minutes_per_person")]
if (nrow(bad) > 0) print(utils::head(bad[order(-abs(bad$minutes_per_person - bad$published)), ], 20))
invisible(cmp)
