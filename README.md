# timeusesurveyindia <img src="man/figures/logo.png" align="right" height="139" alt="timeusesurveyindia logo" />

`timeusesurveyindia` gives access to the unit-level data of India's Time Use Surveys (TUS): the 1998 pilot (six states), 2019 and 2024. 

## Install

```r
# install.packages("pak")
pak::pak("saketlab/timeusesurveyindia")
pak::pak(c("saketlab/mospiR", "saketlab/nesstarR"))   # only to download and build the data
```

## Use

```r
library(timeusesurveyindia)

# once: needs a MOSPI_KEY from microdata.gov.in; about 90 MB
tus_download("~/data/timeuse_raw")
tus_build("~/data/timeuse_raw", "~/data/timeuse_parquet")
tus_harmonize("~/data/timeuse_parquet")

con <- tus_connect("~/data/timeuse_parquet")
tus_unpaid_work(con, by = "sex", rounds = "TUS-2024")
tus_time_spent(con, by = c("state_name", "sex"), activity = "major")
tus_disconnect(con)
```

The examples use a small bundled sample: `tus_connect(tus_example_dir())`.

`tus_indicators("meals")` searches the activities and their codes.

## Command line

Install the `tus` command one time from R. The directory must be on your `PATH`:

```r
timeusesurveyindia::tus_install_cli("~/.local/bin")
```

```sh
tus indicators                          # list the activities (no data needed)
tus indicators meals                    # search the detailed activities
export TUS_DATA_DIR=~/data/timeuse_parquet
tus setup                               # download, build and harmonize (needs MOSPI_KEY)
tus status                              # the stage of each round
tus estimate unpaid_domestic --by sex
tus estimate learning --by state,sex --rounds 2019,2024 --min-age 15 --max-age 29 --out learning.csv
tus help
```

## Data 

| table | rows | content |
|---|---|---|
| `person` | 1.1 M | one row per household member: round, state, district, sector, sex, age, household characteristics, diary day type, weight |
| `activity` | 22.7 M | one row per diary activity: slot time, minutes, ICATUS 2016 (or 1998) activity code, paid status, location |


The 1998 survey uses its own activity classification. Compare it with 2019 and 2024 only through the `activity_broad` groups.

## Article

- [How India spends its time](https://timeusesurveyindia.saketlab.org/articles/how-india-spends-its-time.html)

