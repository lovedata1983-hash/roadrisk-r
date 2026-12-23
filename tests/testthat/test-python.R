# The expected files come from the Python package road-risk-features, run on the same input (scripts/python_reference.py).

read <- function(name) {
  out <- utils::read.csv(test_path("fixtures", name))
  if ("zcta" %in% names(out)) out$zcta <- as.character(out$zcta)
  out
}
hours <- function(text) lapply(strsplit(text, " "), function(v) suppressWarnings(as.numeric(v)))

sample_roads <- function() {
  raw <- read("segments.csv")
  for (column in c("volume_by_hour", "median_mph_by_hour", "p85_mph_by_hour")) raw[[column]] <- hours(raw[[column]])
  hourly_features(exposure(sf::st_as_sf(raw, wkt = "wkt", crs = 4326)))
}

expect_same_table <- function(actual, expected) {
  expect_setequal(names(actual), names(expected))
  for (column in names(expected)) {
    expect_equal(actual[[column]], expected[[column]], tolerance = 1e-9, info = column)
  }
}

test_that("segment features equal the Python package", {
  expect_same_table(sf::st_drop_geometry(sample_roads())[names(read("expected_segments.csv"))], read("expected_segments.csv"))
})

test_that("H3 tables and crash rates equal the Python package", {
  crashes <- sf::st_as_sf(read("crashes.csv"), coords = c("x", "y"), crs = 4326)
  for (resolution in 7:8) {
    actual <- crash_rates(to_h3(sample_roads(), resolution), count_crashes(crashes, resolution = resolution), "h3", years = 4)
    expect_same_table(actual, read(sprintf("expected_h3_%d.csv", resolution)))
  }
})

test_that("zone tables and crash rates equal the Python package", {
  crashes <- sf::st_as_sf(read("crashes.csv"), coords = c("x", "y"), crs = 4326)
  zones <- sf::st_as_sf(read("zones.csv"), wkt = "wkt", crs = 4326)
  actual <- crash_rates(to_zones(sample_roads(), zones, "zcta"), count_crashes(crashes, zones, "zcta"), "zcta", years = 4)
  expect_same_table(actual, read("expected_zcta.csv"))
})
