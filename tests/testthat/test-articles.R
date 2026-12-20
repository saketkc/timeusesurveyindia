test_that("each article was knitted after its last change", {
  dir <- test_path("..", "..", "vignettes", "articles")
  skip_if_not(dir.exists(dir), "articles are not in the package build")
  for (src in list.files(dir, "[.]Rmd[.]orig$", full.names = TRUE)) {
    stamp <- sprintf("<!-- source md5: %s -->", unname(tools::md5sum(src)))
    expect_true(stamp %in% readLines(sub("[.]orig$", "", src)), info = paste("Run vignettes/precompute.R for", basename(src)))
  }
})
