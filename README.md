# roadrisk: road risk and traffic exposure features in R for auto insurance pricing

roadrisk is an R package that turns road segments into exposure features for territory rating. It computes vehicle-miles per segment from AADT (annual average daily traffic), adds night, speeding and congestion shares when you have hourly data and rolls everything up to H3 cells or ZIP codes. Crash counts become rates with Buhlmann-Straub credibility, so small territories stay stable.

```r
# install.packages("remotes")
remotes::install_github("lovedata1983-hash/roadrisk-r")
```

```r
library(roadrisk)

segments <- exposure(load_hpms("CA", 37))                        # Los Angeles County, public data
crashes <- load_fars(2020:2023, state_fips = 6, county_fips = 37)

cells <- to_h3(segments, resolution = 7)
cells <- cells[cells$vmt_per_day >= 1000, ]
rated <- crash_rates(cells, count_crashes(crashes, resolution = 7), key = "h3", years = 4)
```

The first call downloads the county's road sections (a few minutes) and about 33 MB of crash data per year into `data/raw`. Everything you get back is a data frame or an `sf` object, ready for `glm()`.

## Who is this for?

Actuaries and pricing analysts who work in R. Use it to:

- Compute traffic exposure per road segment, H3 cell or ZIP code
- Use road features in a Poisson GLM
- Get crash rates with credibility for small territories

## What you get on real data

Los Angeles County has 82,975 road sections in HPMS 2024. Traffic comes to 193.1 million vehicle-miles a day:

| Road class | Road miles | Share of vehicle-miles |
|:--|--:|--:|
| Interstate | 310 | 28.0% |
| Principal arterial | 1,962 | 26.9% |
| Freeway | 203 | 18.1% |
| Minor arterial | 2,532 | 17.0% |
| Major collector | 3,074 | 6.9% |
| Ramp | 575 | 3.1% |

With fatal crashes from 2020 to 2023 there are 1,154 H3 cells of about 2 square miles. Raw rates run up to 73.1 fatal crashes per 100 million vehicle-miles, in cells with little traffic. With credibility the highest rate is 8.2. The tables are in `results/` and `scripts/los_angeles.R` rebuilds them.

## The functions

| Function | What it does |
|:--|:--|
| `exposure()` | AADT times length: vehicle-miles a day per segment |
| `hourly_features()` | Night, over-the-limit and jam shares from 24 hourly values |
| `to_h3()`, `to_zones()` | Rolls segments up to H3 cells or your own polygons |
| `count_crashes()` | Crashes per cell or polygon |
| `crash_rates()` | Raw rate, credibility and weighted rate per territory |
| `load_hpms()` | Traffic counts per road section, Federal Highway Administration |
| `load_fars()` | Fatal crashes, National Highway Traffic Safety Administration |

Use each road once. If your table has one row per direction, each row needs the volume of its own direction. A two-way AADT on both rows counts every vehicle twice.

## How do I use the features in a Poisson GLM?

Use crashes or claims as the count and exposure as the offset:

```r
rated$exposure <- rated$vmt_per_day * 365.25 * 4 / 1e8   # 100 million vehicle-miles in four years

model <- glm(crashes ~ log(vmt_per_road_mile) + freeway_vmt_share,
             family = quasipoisson(), offset = log(exposure), data = rated)
summary(model)
```

`quasipoisson()` widens the standard errors when counts vary more than a Poisson model assumes. Crash counts usually do. For pricing, replace `crashes` with your claim counts and the offset with earned exposure.

## Night, speeding and congestion shares

AADT has no hours. If you have hourly volumes and speeds per segment, put them in list columns with 24 values each, for local hours 0 to 23:

```r
road <- data.frame(segment_id = 1, speed_limit_mph = 65)
road$volume_by_hour <- list(c(rep(200, 6), rep(1500, 14), rep(600, 4)))
road$median_mph_by_hour <- list(c(rep(66, 7), 30, 28, rep(60, 15)))
road$p85_mph_by_hour <- list(c(rep(74, 7), 38, 35, rep(67, 15)))

hourly_features(road)[c("night_share", "jam_share", "over_limit_share", "speed_coverage")]
```

Hourly data comes from telematics or a commercial source such as [TomTom Traffic Stats](https://docs.tomtom.com/traffic-stats/documentation/product-information/introduction?utm_source=github&utm_medium=referral&utm_content=roadrisk-r). TomTom's notebooks for its free samples on Databricks are in [tomtom-data-examples](https://github.com/tomtom-international/tomtom-data-examples). This repository contains no TomTom data.

An hour without a speed is unknown, not safe, so read the speed features next to `speed_coverage`. The speeding share describes hours on a road, not drivers.

## Does it give the same numbers as the Python package?

Yes. roadrisk has the core features of the Python package road-risk-features. We ran both on the same input for the whole of Los Angeles County:

| Table | Rows | Largest relative difference |
|:--|--:|--:|
| Road sections | 82,975 | 4e-9 |
| H3 cells, resolution 7 | 1,251 | 4e-13 |
| H3 cells, resolution 8 | 6,078 | 1e-12 |
| ZIP Code Tabulation Areas | 306 | 2e-13 |

Crash counts and road classes match exactly. The small difference in road sections is the length, which comes from two versions of the same map projection library. The full list is in `results/python_comparison.csv`. The public traffic file has no hourly data, so the hourly shares were compared on 509 sections with made-up hours. The package tests repeat that comparison.

The ZIP code reader and the reader for marketplace files exist only in the Python package. `to_zones()` takes any polygons you can read with `sf`.

## Limits

- HPMS leaves out most local streets, so crashes there have no matching traffic. Rates in mostly residential cells are too high. Many HPMS volumes are estimates or come from earlier years.
- Fatal crashes are not insurance claims. Test the features on your own claims before you use them in a rating plan.
- Crashes are placed where they happened, not where the driver lives. A garaging address territory needs a different join.
- Territory factors can stand in for protected traits. Check your features for that and follow the rules of each state before you file anything.

## Run the tests

```bash
git clone https://github.com/lovedata1983-hash/roadrisk-r.git && cd roadrisk-r
R CMD build .
R CMD check --no-manual roadrisk_0.1.0.tar.gz
```

`R CMD check` gives no errors, warnings or notes with R 4.5.3 on Windows.

The code is under the Apache License 2.0. The data is US government data (see [DATA_LICENSE.md](DATA_LICENSE.md)).

## Documentation and related resources

- [HPMS, federal road volumes and how they are collected](https://www.fhwa.dot.gov/policyinformation/hpms.cfm)
- [FARS, the federal record of fatal crashes](https://www.nhtsa.gov/research-data/fatality-analysis-reporting-system-fars)
- [H3 documentation](https://h3geo.org/docs/)
- [TomTom example notebooks for insurance](https://github.com/tomtom-international/tomtom-data-examples/tree/main/use-cases/insurance)
- [TomTom Traffic Stats documentation](https://docs.tomtom.com/traffic-stats/documentation/product-information/introduction?utm_source=github&utm_medium=referral&utm_content=roadrisk-r)
- [awesome-traffic-data: where to get traffic, crash and flow data](https://github.com/lovedata1983-hash/awesome-traffic-data)
- [road-risk-features: traffic exposure per road segment for auto insurance pricing](https://github.com/lovedata1983-hash/road-risk-features)
- [explainable-territory-rating: territory factors you can explain, from road traffic features](https://github.com/lovedata1983-hash/explainable-territory-rating)
