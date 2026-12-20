# Knit the pkgdown articles, which need the full TUS data. CI builds the site from the knitted .Rmd and PNG files.
#   Rscript vignettes/precompute.R [name ...]    # no names = every vignettes/articles/*.Rmd.orig
# The data directory is the tus.data_dir option, else ~/data/timeuse_parquet.
pkgload::load_all(".", quiet = TRUE)
knitr::opts_chunk$set(error = FALSE)
args <- commandArgs(trailingOnly = TRUE)
setwd("vignettes/articles")
src <- if (length(args)) paste0(args, ".Rmd.orig") else list.files(pattern = "[.]Rmd[.]orig$")
for (f in src) {
  out <- sub("[.]orig$", "", f)
  # a failed knit must not replace the committed .Rmd
  tmp <- tempfile(fileext = ".Rmd")
  knitr::knit(f, tmp, envir = new.env(parent = globalenv()), quiet = TRUE)
  md <- readLines(tmp)
  # test-articles.R compares this md5 with the source
  stamp <- sprintf("<!-- source md5: %s -->", unname(tools::md5sum(f)))
  writeLines(append(md, c("", stamp), after = which(md == "---")[2]), out)
}
