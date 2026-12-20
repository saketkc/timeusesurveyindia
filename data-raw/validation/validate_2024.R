# Validate TUS 2024 (and the 2019 headline) against MoSPI's published figures.
#
# The 2024 release has no report tables. The headline figures below are from
# the MoSPI fact sheet of 25 Feb 2025:
# https://mospi.gov.in/sites/default/files/publication_reports/TUS_Factsheet_25022025.pdf
# Unpaid domestic services for household members (ICATUS major 3), persons
# of age 6 and above, all activities in a slot, all-India.
# TODO: compare state tables of the full report
# (https://mospi.gov.in/sites/default/files/publication_reports/TUS_Report_2024_28.03.2025F.pdf)
# once they are read with pdfexorcist.
#
# Usage: Rscript data-raw/validation/validate_2024.R [data_dir]

args <- commandArgs(trailingOnly = TRUE)
data_dir <- if (length(args) >= 1) args[1] else "~/data/timeuse_parquet"
devtools::load_all(quiet = TRUE)

published <- data.frame(
  round = c("TUS-2024", "TUS-2024", "TUS-2019", "TUS-2019"),
  sex = c("female", "male", "female", "male"),
  participation_pct = c(81.5, 27.1, NA, NA),
  minutes_per_participant = c(289, 88, 299, 97)
)

con <- tus_connect(data_dir)
est <- tus_time_spent(con, by = "sex", activity = "major", rounds = c("TUS-2019", "TUS-2024"))
tus_disconnect(con)
est <- est[est$activity == "3", ]

cmp <- merge(published, est[c("round", "sex", "participation", "minutes_per_participant")],
  by = c("round", "sex"), suffixes = c("_pub", "_est")
)
cmp$participation_est <- round(100 * cmp$participation, 1)
cmp$participation <- NULL
print(cmp)
ok <- abs(cmp$minutes_per_participant_est - cmp$minutes_per_participant_pub) <= 1 &
  (is.na(cmp$participation_pct) | abs(cmp$participation_est - cmp$participation_pct) <= 0.1)
cat(if (all(ok)) "PASS" else "FAIL", "\n")
