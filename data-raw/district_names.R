# Build inst/extdata/concordance/district_names.csv: district names for
# each round's (state, district) codes.
#
# - TUS-2019: State_District_List_TUS.pdf (2019 release), a two-level list in
#   which pdfexorcist finds no table, so this script parses pdftotext -layout.
# - TUS-2024: the release has no district list. The names come from the PLFS
#   calendar-2025 release (DDI-IND-NSO-PLFS-Jan2025-Dec2025,
#   Indian_Districts_CodeName.xlsx), which has every TUS 2024 district code.
#   The PLFS 2023-24 panel-4 list does not have the new districts.
# - TUS-1998: the release has no district names.
#
# Run from the package root: Rscript data-raw/district_names.R

raw <- path.expand("~/data/timeuse_raw")

# ---- 2019 ----
txt <- system2("pdftotext", c("-layout", shQuote(file.path(raw, "DDI-IND-CSO-TUS-2019-19", "State_District_List_TUS.pdf")), "-"), stdout = TRUE)
# a state code can be alone on the line below the state name (NAGALAND / 13)
txt <- txt[!grepl("State Code|Time Use Survey", txt)]
# 2+ spaces or the line end after the name reject districts such as Y.S.R. (Cuddapah)
st <- regmatches(txt, regexec("^\\s*(\\d{2})(?:\\s+[A-Z][A-Z&. ]{2,}?(?:\\s{2,}|$)|\\s*$)", txt, perl = TRUE))
state_codes <- vapply(st[lengths(st) == 2L], `[`, "", 2)
# single spaces only in the name, so a state code on the same line does not match
dr <- regmatches(txt, regexec("(\\d{2})\\s{2,}(?=.*[a-z])([A-Z]\\S*(?: \\S+)*)\\s*$", txt, perl = TRUE))
dr <- dr[lengths(dr) == 3L]
dist_code <- vapply(dr, `[`, "", 2)
state_idx <- cumsum(dist_code == "01")
# the printed state codes are irregular, so use the block number: states are in order 01-36
stopifnot(max(state_idx) == 36L, all(as.integer(state_codes) %in% 1:36))
d19 <- data.frame(
  round = "TUS-2019",
  state = state_idx,
  district = as.integer(dist_code),
  district_name = trimws(vapply(dr, `[`, "", 3))
)
stopifnot(!anyNA(d19$state), !anyDuplicated(d19[c("state", "district")]))

# ---- 2024 ----
p25 <- file.path(raw, "ref", "Indian_Districts_CodeName.xlsx")
if (!file.exists(p25)) {
  k <- Sys.getenv("MOSPI_KEY")
  id <- "DDI-IND-NSO-PLFS-Jan2025-Dec2025"
  dir.create(dirname(p25), showWarnings = FALSE)
  mospiR::download_file(id, basename(p25), dirname(p25), k, .files_cache = mospiR::list_files(id, k))
}
m <- readxl::read_excel(p25, col_types = "text")
d24 <- data.frame(
  round = "TUS-2024",
  state = as.integer(m[[1]]),
  district = as.integer(m[[3]]),
  district_name = trimws(m[[4]])
)

out <- rbind(d19, d24)
write.csv(out, "inst/extdata/concordance/district_names.csv", row.names = FALSE)
message(nrow(d19), " districts for 2019, ", nrow(d24), " for 2024")
