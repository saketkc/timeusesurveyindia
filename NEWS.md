# timeusesurveyindia 0.1.0

* First version: download, build and harmonize the Time Use Surveys of 1998, 2019 and 2024; weighted time-use estimates with `tus_time_spent()`, `tus_participation()` and `tus_unpaid_work()`.
* `tus_time_spent()` supports age caps (`max_age`), subpopulation filters (`where`), composite activity code groups (`codes`), cluster-robust Taylor-linearized standard errors (`se = TRUE`), and nullable grouping columns.
* `tus_person_codes()` provides official MoSPI Schedule 10.6 code labels for `activity_status`, `marital_status`, `education`, `social_group`, `religion`, `day_of_week`, and `subround`.
* New command-line tool `tus`: list and search the activities, download, build and harmonize the data, and calculate estimates from a terminal. `tus_install_cli()` puts it on your `PATH`; `tus_cli()` runs it from R.
* `tus_indicators()` lists and searches the activities: the broad groups and the codes of each classification.
* New logo.
