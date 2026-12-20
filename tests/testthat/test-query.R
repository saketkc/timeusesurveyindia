test_that("sample diaries add up to 1440 minutes a day", {
  con <- tus_connect(tus_example_dir())
  on.exit(tus_disconnect(con))
  tot <- DBI::dbGetQuery(con, "
    SELECT round, hhid, person_id, sum(minutes) AS m, sum(minutes_major) AS mm
    FROM activity GROUP BY ALL")
  expect_true(all(abs(tot$m - 1440) < 1e-6))
  icatus <- tot[tot$round != "TUS-1998", ]
  expect_true(all(abs(icatus$mm - 1440) < 1e-6))
})

test_that("time spent per person sums to 1440 over activity groups", {
  con <- tus_connect(tus_example_dir())
  on.exit(tus_disconnect(con))
  for (act in c("major", "broad")) {
    x <- tus_time_spent(con, by = "sex", activity = act)
    s <- stats::aggregate(minutes_per_person ~ round + sex, x, sum)
    expect_true(all(abs(s$minutes_per_person - 1440) < 1e-6))
  }
  x <- tus_time_spent(con, by = NULL, activity = "broad")
  expect_true(all(x$participation >= 0 & x$participation <= 1))
  expect_equal(
    x$minutes_per_participant * x$participation, x$minutes_per_person,
    tolerance = 1e-8
  )
})

test_that("major rule and the convenience wrappers work", {
  con <- tus_connect(tus_example_dir())
  on.exit(tus_disconnect(con))
  m <- tus_time_spent(con, by = NULL, rounds = "TUS-2024", rule = "major")
  expect_equal(sum(m$minutes_per_person), 1440, tolerance = 1e-6)
  u <- tus_unpaid_work(con, by = "sex")
  expect_setequal(unique(u$activity), c("unpaid_domestic", "unpaid_care"))
  p <- tus_participation(con, by = "sector")
  expect_named(p, c("round", "sector", "activity", "participation"))
})

test_that("lookups are complete", {
  codes <- tus_activity_codes()
  expect_equal(sum(codes$era == "icatus2016"), 165)
  expect_false(anyNA(codes$major_label))
  expect_equal(nrow(tus_districts("TUS-2024")), 771)
  expect_error(tus_build(rounds = "TUS-1999"), "Unknown round")
})

test_that("DuckDB connections are capped so the pipeline fits in 4 GB", {
  withr::local_options(tus.memory_limit = "512MB", tus.threads = 2L)
  con <- .tus_duckdb()
  on.exit(DBI::dbDisconnect(con))
  s <- DBI::dbGetQuery(con, "SELECT current_setting('memory_limit') AS m, current_setting('threads') AS t")
  expect_match(s$m, "^(488|512)")
  expect_equal(as.integer(s$t), 2L)
})

test_that("NULL grouping keys are preserved and invalid columns abort cleanly", {
  con <- tus_connect(tus_example_dir())
  on.exit(tus_disconnect(con))

  # district_name is NA in 1998
  d <- tus_time_spent(con, by = "district_name", activity = "broad", rounds = "TUS-1998")
  expect_true(any(is.na(d$district_name)))
  expect_equal(unique(d$n_persons), 150)

  expect_error(tus_time_spent(con, by = "not_a_column"), "Unknown column")
  expect_error(tus_time_spent(con, where = list(not_a_column = "1")), "Unknown column")
  expect_error(tus_time_spent(con, where = list("91")), "named list")
  expect_error(tus_time_spent(con, min_age = 20, max_age = 10), "max_age")
})

test_that("max_age, where, and codes compute exact subpopulation and composite estimates", {
  con <- tus_connect(tus_example_dir())
  on.exit(tus_disconnect(con))

  s1 <- tus_time_spent(
    con, by = "sex", activity = "broad", rounds = "TUS-2024",
    min_age = 6, max_age = 22, where = list(activity_status = "91")
  )
  s2 <- tus_time_spent(
    con, by = c("activity_status", "sex"), activity = "broad", rounds = "TUS-2024",
    min_age = 6, max_age = 22
  )
  s2 <- s2[s2$activity_status == "91", setdiff(names(s2), "activity_status")]
  expect_equal(s1, s2)

  # participation must not count a person more than once
  travel <- c("181", "182", "250", "380", "441", "442", "443", "444", "540", "640", "750", "860", "950")
  comp <- tus_time_spent(con, by = "sex", rounds = "TUS-2024", codes = travel)
  indiv <- tus_time_spent(con, by = "sex", activity = "code", rounds = "TUS-2024")
  indiv <- indiv[indiv$activity %in% travel, ]
  summed <- stats::aggregate(cbind(minutes_per_person, participation) ~ sex, indiv, sum)
  cmp <- merge(comp, summed, by = "sex", suffixes = c("_comp", "_sum"))
  expect_equal(cmp$minutes_per_person_comp, cmp$minutes_per_person_sum, tolerance = 1e-8)
  expect_true(all(cmp$participation_comp <= cmp$participation_sum + 1e-12))
  expect_equal(
    comp$minutes_per_participant * comp$participation, comp$minutes_per_person,
    tolerance = 1e-8
  )

  # groups with no participant stay in the result
  z <- tus_time_spent(con, by = "sex", rounds = "TUS-2024", codes = "999")
  expect_true(all(z$minutes_per_person == 0))
  expect_true(all(z$participation == 0))
  expect_true(all(is.na(z$minutes_per_participant)))
})

test_that("cluster-robust Taylor-linearized SE matches direct cluster formula", {
  con <- tus_connect(tus_example_dir())
  on.exit(tus_disconnect(con))

  est <- tus_time_spent(con, by = "sex", activity = "broad", rounds = "TUS-2024", se = TRUE)
  p <- DBI::dbGetQuery(con, "
    SELECT hhid, person_id, substr(hhid, 1, 5) AS fsu, weight
    FROM person WHERE round = 'TUS-2024' AND has_diary AND age >= 6 AND sex = 'female'")
  a <- DBI::dbGetQuery(con, "
    SELECT hhid, person_id, sum(minutes) AS m
    FROM activity WHERE round = 'TUS-2024' AND activity_broad = 'unpaid_domestic'
    GROUP BY 1, 2")
  d <- merge(p, a, by = c("hhid", "person_id"), all.x = TRUE)
  d$m[is.na(d$m)] <- 0
  W <- sum(d$weight)
  ybar <- sum(d$weight * d$m) / W
  zc <- tapply(d$weight * (d$m - ybar), d$fsu, sum)
  C <- length(zc)
  se_manual <- sqrt(sum(zc^2) * (C / (C - 1))) / W

  row <- est[est$sex == "female" & est$activity == "unpaid_domestic", ]
  expect_equal(row$minutes_per_person, ybar, tolerance = 1e-10)
  expect_equal(row$se, se_manual, tolerance = 1e-10)

  est_c <- tus_time_spent(con, by = "sex", rounds = "TUS-2024", codes = "640", se = TRUE)
  expect_true("se" %in% names(est_c))
  expect_true(all(is.na(est_c$se) | est_c$se >= 0))
})

test_that("tus_person_codes returns complete Schedule 10.6 codebooks", {
  all_codes <- tus_person_codes()
  expect_setequal(
    unique(all_codes$variable),
    c("activity_status", "marital_status", "education", "social_group", "religion", "day_of_week", "subround")
  )
  as_codes <- tus_person_codes("activity_status")
  expect_equal(as_codes$label[as_codes$code == "91"], "Attended educational institution")
  sg_codes <- tus_person_codes("social_group")
  expect_equal(sg_codes$label[sg_codes$code == "1"], "Scheduled Tribe")
  expect_equal(sg_codes$label[sg_codes$code == "2"], "Scheduled Caste")
  expect_error(tus_person_codes("unknown_var"), "Unknown variable")
})
